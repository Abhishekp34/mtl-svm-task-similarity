# =============================================================================
# 04_real_analysis.R
# Experiment 2: real data (new vs returning visitors)
#
#  (a) Learning curve: the new-visitor training set is subsampled to
#      50 / 100 / 250 / all sessions (returning visitors always use all of
#      theirs); independent, pooled and multi-task SVM are compared on a fixed
#      test set. Repeated over N_SPLITS random stratified 70/30 splits.
#      Run twice: main feature set (no PageValues) and with PageValues.
#  (b) Task similarity: bootstrap cosine similarity between the coefficient
#      vectors of the two independent SVMs.
#
# Outputs: results/real_learning_curve.rds, results/real_similarity.rds
#
# RUNTIME: M-SVM tuning (121 lambda pairs x 5 folds) is the slow part, roughly
# 1 minute per fit on a laptop. Full run ~ 2 x N_SPLITS x 4 fits.
# Set QUICK <- TRUE first to check that everything runs (takes ~2 minutes).
# =============================================================================
source(file.path("code", "00_setup.R"))
prep <- readRDS(file.path("results", "prepared_data.rds"))

QUICK <- FALSE
N_SPLITS <- if (QUICK) 2 else 20
SIZES    <- if (QUICK) c("50", "all") else c("50", "100", "250", "all")
B_BOOT   <- if (QUICK) 20 else 200
if (QUICK) LAMBDA_GRID <- 10^seq(-3, 1, by = 1)
# a QUICK test writes to results/quick/ so it never overwrites the full results
OUT_DIR <- if (QUICK) file.path("results", "quick") else "results"
dir.create(OUT_DIR, showWarnings = FALSE)

y <- prep$y; task <- prep$task

# Stratified 70/30 split (by task x class), reproducible from 'rep'
split_data <- function(rep) {
  set.seed(SEED + rep)
  te <- unlist(lapply(split(seq_along(y), paste(task, y)),
                      function(i) i[sample.int(length(i), round(0.3 * length(i)))]))
  list(train = setdiff(seq_along(y), te), test = sort(te))
}

# Subsample the new-visitor (task 1) training rows, stratified by class
subsample_new <- function(tr, size, rep) {
  if (size == "all") return(tr)
  set.seed(SEED + 1000 * rep + as.integer(size))
  new <- tr[task[tr] == 1]
  pos <- new[y[new] == 1]; neg <- new[y[new] == 0]
  n_pos <- max(2, round(as.integer(size) * length(pos) / length(new)))
  keep <- c(pos[sample.int(length(pos), n_pos)],
            neg[sample.int(length(neg), as.integer(size) - n_pos)])
  c(keep, tr[task[tr] == 2])
}

run_one_split <- function(rep, Xmat) {
  sp <- split_data(rep)
  out <- lapply(SIZES, function(sz) {
    tr <- subsample_new(sp$train, sz, rep)
    set.seed(SEED + rep)                      # same CV folds for every model
    res <- compare_models(Xmat[tr, ], y[tr], task[tr],
                          Xmat[sp$test, ], y[sp$test], task[sp$test])
    cbind(split = rep, n_new_train = sz, res)
  })
  do.call(rbind, out)
}

# ---- (a) learning curves ------------------------------------------------------------
feature_sets <- list(main = prep$X_main, with_PageValues = prep$X_pv)
# Resume: feature sets already finished in an earlier run are not run again
lc_file <- file.path(OUT_DIR, "real_learning_curve.rds")
lc <- if (file.exists(lc_file) && !QUICK) readRDS(lc_file) else list()
if (is.data.frame(lc)) lc <- split(lc[, setdiff(names(lc), "task_name")], lc$features)
for (fs in names(feature_sets)) {
  if (!is.null(lc[[fs]]) && nrow(lc[[fs]]) == N_SPLITS * length(SIZES) * 3 * 2) {
    cat("Feature set:", fs, "already done - skipped\n"); next
  }
  cat("Feature set:", fs, " splits:", N_SPLITS, " cores:", N_CORES, "\n")
  t0 <- Sys.time()
  res <- mclapply(seq_len(N_SPLITS), run_one_split, Xmat = feature_sets[[fs]],
                  mc.cores = N_CORES)
  bad <- vapply(res, inherits, logical(1), "try-error")
  if (any(bad)) stop("Some splits failed: ", paste(which(bad), collapse = ", "))
  lc[[fs]] <- cbind(features = fs, do.call(rbind, res))
  cat("  done in", round(difftime(Sys.time(), t0, units = "mins"), 1), "min\n")
  saveRDS(lc, lc_file)                                          # save progress
}
lc_all <- do.call(rbind, lc)
lc_all$task_name <- prep$task_names[lc_all$task]
saveRDS(lc_all, lc_file)

# Quick summary: mean PR-AUC and balanced accuracy
print(aggregate(cbind(PR_AUC, BalAcc) ~ features + task_name + n_new_train + model,
                data = lc_all, FUN = function(v) round(mean(v), 3)))

# ---- (b) task similarity (bootstrap) --------------------------------------------------
sim <- list()
for (fs in names(feature_sets)) {
  X <- feature_sets[[fs]]
  set.seed(SEED)
  lam <- tune_and_fit(X, y, task, "indep")$lambda      # tuned once on all data
  cos_boot <- unlist(mclapply(seq_len(B_BOOT), function(b) {
    set.seed(SEED + b)
    i <- unlist(lapply(1:2, function(t) {
      it <- which(task == t); it[sample.int(length(it), replace = TRUE)] }))
    m <- fit_model(X[i, ], y[i], task[i], "indep", lam)
    cosine(m$W[, 1], m$W[, 2])
  }, mc.cores = N_CORES))
  m_full <- fit_model(X, y, task, "indep", lam)
  sim[[fs]] <- data.frame(features = fs, cosine = cosine(m_full$W[, 1], m_full$W[, 2]),
                          lower = quantile(cos_boot, 0.025), upper = quantile(cos_boot, 0.975),
                          row.names = NULL)
}
sim <- do.call(rbind, sim)
print(sim)
saveRDS(sim, file.path(OUT_DIR, "real_similarity.rds"))
