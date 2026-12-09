# =============================================================================
# 01_functions.R
# Core functions: the M-SVM solver, the three models, cross-validation, metrics.
# Loaded automatically by 00_setup.R.
#
# MODEL (Evgeniou & Pontil, 2004, regularised multi-task learning)
#   Task t has weight vector  w_t = w0 + v_t   and its own intercept b_t.
#   Decision function for observation i in task t:  f_i = x_i' (w0 + v_t) + b_t
#
#   Objective (labels y_i in {-1, +1}):
#     J = (1/N) * sum_i s_i * max(0, 1 - y_i f_i)^2
#         + lambda0 * ||w0||^2 + lambdav * sum_t ||v_t||^2
#
#   - squared hinge loss = the "L2-loss linear SVM" (LIBLINEAR's default).
#     It is smooth, so we can solve it quickly with L-BFGS (optim in base R).
#   - s_i are sample weights that balance the two classes WITHIN each task
#     (needed because the purchase rate differs between tasks).
#   - Intercepts b_t are not penalised.
#
#   Three models come from the same objective:
#     "msvm"   : w0 and v_t both estimated; (lambda0, lambdav) tuned on a 2-D grid
#     "pooled" : v_t = 0 (the lambdav -> Inf limit): one shared weight vector
#                (each task keeps its own intercept)
#     "indep"  : w0 = 0, and each task is fitted on its own data only
# =============================================================================

# ---- helpers ----------------------------------------------------------------

# Class-balancing weights inside each task: each class in a task gets half of
# that task's total weight, and task t's weights sum to n_t.
balance_weights <- function(y, task) {
  s <- numeric(length(y))
  for (t in unique(task)) for (cl in unique(y[task == t])) {
    idx <- task == t & y == cl
    s[idx] <- sum(task == t) / (2 * sum(idx))
  }
  s
}

# Standardise columns using training means / sds (constant columns keep sd = 1)
fit_scaler <- function(X) {
  mu <- colMeans(X)
  sdv <- apply(X, 2, sd)
  sdv[!is.finite(sdv) | sdv < 1e-12] <- 1
  list(center = mu, scale = sdv)
}
apply_scaler <- function(X, sc) sweep(sweep(X, 2, sc$center, "-"), 2, sc$scale, "/")

# ---- core solver -------------------------------------------------------------
# X: n x p numeric matrix (already standardised), y in {0,1}, task in 1..T
# use_w0 / use_v switch the shared / task-specific parts on or off.
make_objective <- function(X, y, task, lambda0, lambdav, use_w0 = TRUE, use_v = TRUE) {
  n <- nrow(X); p <- ncol(X); Tn <- max(task)
  s_all <- balance_weights(y, task)
  # split the data by task once (much faster than subsetting at every call)
  idx <- lapply(seq_len(Tn), function(t) which(task == t))
  Xt  <- lapply(idx, function(i) X[i, , drop = FALSE])
  yt  <- lapply(idx, function(i) ifelse(y[i] == 1, 1, -1))
  st  <- lapply(idx, function(i) s_all[i])
  n_w0 <- if (use_w0) p else 0
  n_v  <- if (use_v) p * Tn else 0

  unpack <- function(par) {
    w0 <- if (use_w0) par[seq_len(p)] else rep(0, p)
    V  <- if (use_v) matrix(par[n_w0 + seq_len(p * Tn)], p, Tn) else matrix(0, p, Tn)
    b  <- par[n_w0 + n_v + seq_len(Tn)]
    list(w0 = w0, V = V, b = b)
  }
  # residuals r = max(0, 1 - y f) for each task
  resid <- function(th) lapply(seq_len(Tn), function(t)
    pmax(0, 1 - yt[[t]] * (Xt[[t]] %*% (th$w0 + th$V[, t]) + th$b[t])))
  fn <- function(par) {
    th <- unpack(par); r <- resid(th)
    loss <- sum(vapply(seq_len(Tn), function(t) sum(st[[t]] * r[[t]]^2), 0))
    loss / n + lambda0 * sum(th$w0^2) + lambdav * sum(th$V^2)
  }
  gr <- function(par) {
    th <- unpack(par); r <- resid(th)
    gV <- matrix(0, p, Tn); gb <- numeric(Tn)
    for (t in seq_len(Tn)) {
      g <- -(2 / n) * st[[t]] * yt[[t]] * r[[t]]        # dJ/df_i
      gV[, t] <- crossprod(Xt[[t]], g)
      gb[t] <- sum(g)
    }
    out <- numeric(0)
    if (use_w0) out <- c(out, rowSums(gV) + 2 * lambda0 * th$w0)
    if (use_v)  out <- c(out, as.vector(gV + 2 * lambdav * th$V))
    c(out, gb)
  }
  list(fn = fn, gr = gr, unpack = unpack, n_par = n_w0 + n_v + Tn)
}

fit_core <- function(X, y, task, lambda0, lambdav, use_w0 = TRUE, use_v = TRUE,
                     init = NULL, maxit = 5000) {
  ob <- make_objective(X, y, task, lambda0, lambdav, use_w0, use_v)
  par0 <- if (!is.null(init) && length(init) == ob$n_par) init else rep(0, ob$n_par)
  opt <- optim(par0, ob$fn, ob$gr, method = "L-BFGS-B",
               control = list(maxit = maxit, factr = FACTR))
  th <- ob$unpack(opt$par)
  list(w0 = th$w0, V = th$V, b = th$b, par = opt$par,
       objective = opt$value, converged = opt$convergence == 0)
}

# ---- user-facing fit / predict ------------------------------------------------
# model: "msvm", "pooled" or "indep"
# lambda: for "msvm" c(lambda0, lambdav); for "pooled" a single value;
#         for "indep" one value per task (each task tuned separately)
fit_model <- function(X, y, task, model, lambda, init = NULL) {
  sc <- fit_scaler(X)
  Xs <- apply_scaler(X, sc)
  Tn <- max(task); p <- ncol(X)
  if (model == "msvm") {
    f <- fit_core(Xs, y, task, lambda[1], lambda[2], TRUE, TRUE, init)
    W <- f$w0 + f$V; b <- f$b
  } else if (model == "pooled") {
    f <- fit_core(Xs, y, task, lambda[1], 0, TRUE, FALSE, init)
    W <- matrix(f$w0, p, Tn); b <- f$b
  } else if (model == "indep") {
    lambda <- rep_len(lambda, Tn)
    W <- matrix(0, p, Tn); b <- numeric(Tn); f <- list(par = NULL, converged = TRUE)
    for (t in seq_len(Tn)) {
      i <- task == t
      ft <- fit_core(Xs[i, , drop = FALSE], y[i], rep(1L, sum(i)), 0, lambda[t],
                     use_w0 = FALSE, use_v = TRUE)
      W[, t] <- ft$V[, 1]; b[t] <- ft$b
      f$converged <- f$converged && ft$converged
    }
  } else stop("unknown model")
  structure(list(model = model, lambda = lambda, scaler = sc, W = W, b = b,
                 w0 = if (model == "msvm") f$w0 else NULL,
                 par = f$par, converged = f$converged), class = "mtsvm")
}

# Returns the decision value f(x); predicted class is 1 when f > 0.
predict.mtsvm <- function(object, X, task, ...) {
  Xs <- apply_scaler(X, object$scaler)
  f <- numeric(nrow(X))
  for (t in unique(task)) {
    i <- task == t
    f[i] <- Xs[i, , drop = FALSE] %*% object$W[, t] + object$b[t]
  }
  f
}

# ---- metrics ------------------------------------------------------------------
# Average precision = step-wise area under the precision-recall curve (PR-AUC)
average_precision <- function(y, score) {
  if (sum(y == 1) == 0) return(NA_real_)
  o <- order(score, decreasing = TRUE)
  yo <- y[o]
  prec_at_k <- cumsum(yo) / seq_along(yo)
  sum(prec_at_k[yo == 1]) / sum(yo == 1)
}

classification_metrics <- function(y, score) {
  pred <- as.integer(score > 0)
  tp <- sum(pred == 1 & y == 1); fp <- sum(pred == 1 & y == 0)
  fn <- sum(pred == 0 & y == 1); tn <- sum(pred == 0 & y == 0)
  recall <- if (tp + fn > 0) tp / (tp + fn) else NA
  spec   <- if (tn + fp > 0) tn / (tn + fp) else NA
  prec   <- if (tp + fp > 0) tp / (tp + fp) else NA
  f1     <- if (!is.na(prec) && !is.na(recall) && prec + recall > 0)
              2 * prec * recall / (prec + recall) else 0
  c(PR_AUC = average_precision(y, score), BalAcc = (recall + spec) / 2,
    F1 = f1, Precision = prec, Recall = recall)
}

# Metrics separately for each task. Returns a data frame (one row per task).
task_metrics <- function(y, score, task) {
  out <- lapply(sort(unique(task)), function(t) {
    i <- task == t
    data.frame(task = t, t(classification_metrics(y[i], score[i])))
  })
  do.call(rbind, out)
}

# ---- cross-validation -----------------------------------------------------------
# Folds stratified by task x class
make_folds <- function(y, task, K) {
  fold <- integer(length(y))
  for (g in unique(paste(task, y))) {
    i <- which(paste(task, y) == g)
    fold[i] <- sample(rep_len(seq_len(K), length(i)))
  }
  fold
}

# CV score = average over tasks of the task's PR-AUC, computed on the pooled
# out-of-fold decision values. For "indep" each task is scored (and tuned) alone.
cv_scores <- function(X, y, task, model, grid, K) {
  folds <- make_folds(y, task, K)
  Tn <- max(task)
  oof <- matrix(NA_real_, length(y), nrow(grid))
  for (k in seq_len(K)) {
    tr <- folds != k; te <- folds == k
    prev <- NULL
    for (g in seq_len(nrow(grid))) {
      lam <- unlist(grid[g, ])
      if (model == "indep") lam <- rep(lam[1], Tn)
      m <- fit_model(X[tr, , drop = FALSE], y[tr], task[tr], model, lam, init = prev)
      prev <- m$par                                  # warm start
      oof[te, g] <- predict(m, X[te, , drop = FALSE], task[te])
    }
  }
  # per-task PR-AUC for every grid row: matrix (grid rows) x (tasks)
  sapply(seq_len(Tn), function(t) {
    i <- task == t
    apply(oof[i, , drop = FALSE], 2, function(sc) average_precision(y[i], sc))
  }) -> ap
  matrix(ap, nrow = nrow(grid))
}

# Tune by CV, then refit on all the training data with the chosen lambda(s).
tune_and_fit <- function(X, y, task, model, lambda_grid = LAMBDA_GRID, K = N_FOLDS) {
  grid <- if (model == "msvm") expand.grid(lambda0 = lambda_grid, lambdav = lambda_grid)
          else data.frame(lambda = lambda_grid)
  ap <- cv_scores(X, y, task, model, grid, K)
  if (model == "indep") {
    best <- apply(ap, 2, which.max)                    # best lambda for each task
    lam <- grid$lambda[best]
    cv_best <- mean(ap[cbind(best, seq_along(best))])
  } else {
    best <- which.max(rowMeans(ap))
    lam <- unlist(grid[best, ])
    cv_best <- mean(ap[best, ])
  }
  m <- fit_model(X, y, task, model, lam)
  m$cv_score <- cv_best
  m
}

# Fit all three models on one training set and evaluate on one test set.
# Returns one row per model x task, plus the chosen lambdas.
compare_models <- function(Xtr, ytr, ttr, Xte, yte, tte,
                           models = c("indep", "pooled", "msvm")) {
  res <- lapply(models, function(md) {
    t0 <- proc.time()[["elapsed"]]
    m <- tune_and_fit(Xtr, ytr, ttr, md)
    secs <- proc.time()[["elapsed"]] - t0
    met <- task_metrics(yte, predict(m, Xte, tte), tte)
    lam <- m$lambda
    data.frame(model = md, met, row.names = NULL,
               lambda0 = if (md == "msvm") lam[1] else NA,
               lambdav = if (md == "msvm") lam[2] else NA,
               lambda  = if (md != "msvm") paste(signif(lam, 2), collapse = "/") else NA,
               converged = m$converged, seconds = secs)
  })
  do.call(rbind, res)
}

# Cosine similarity between two coefficient vectors
cosine <- function(a, b) sum(a * b) / sqrt(sum(a^2) * sum(b^2))
