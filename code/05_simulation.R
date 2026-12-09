# =============================================================================
# 05_simulation.R
# Experiment 1: simulation study (calibrated to the real data)
#
# Two tasks (small task 1 = "new visitors", large task 2 = "returning visitors"),
# p = 17 Gaussian predictors (same as the real data). Labels follow a logistic
# model  P(y = 1 | x, task t) = logistic(alpha_t + x' beta_t).
#
# Task similarity:  beta_1 = s * (beta0 + delta * u) / ||.||
#                   beta_2 = s * (beta0 - delta * u) / ||.||
# with beta0 and u orthogonal unit vectors. Both tasks then have the same signal
# strength s, and the cosine similarity is exactly
#                   rho = (1 - delta^2) / (1 + delta^2)
# so we choose delta to give rho = 0.9 (high), 0.55 (moderate), 0 (unrelated).
#
# Factors (full factorial, 3 x 3 x 2 = 18 scenarios):
#   rho        : 0.9, 0.55, 0
#   n_small    : 50, 250, 1000   (large task always 2000)
#   imbalance  : "balanced" (50% positives in both tasks)
#                "real-like" (25% in the small task, 14% in the large task)
#
# Each replicate: new training data + a test set of 2000 per task; the three
# models are tuned by 5-fold CV and evaluated on the test set.
# Output: results/sim/scenario_XX.rds (one file per scenario; the script resumes
#         where it stopped) and results/sim_results.rds (all combined)
# =============================================================================
source(file.path("code", "00_setup.R"))

QUICK  <- FALSE
R_REPS <- if (QUICK) 2 else 100       # replicates per scenario
if (QUICK) LAMBDA_GRID <- 10^seq(-3, 1, by = 1)
# a QUICK test writes to results/quick/ so it never overwrites the full results
OUT_DIR <- if (QUICK) file.path("results", "quick") else "results"

P        <- 17       # predictors
N_LARGE  <- 2000     # training size of the large task
N_TEST   <- 2000     # test size per task
SIGNAL   <- 1.5      # ||beta_t||: between the real data without (~0.75) and
                     # with PageValues (~3), see the report

scenarios <- expand.grid(rho = c(0.9, 0.55, 0), n_small = c(50, 250, 1000),
                         imbalance = c("balanced", "real-like"),
                         stringsAsFactors = FALSE)
scenarios$id <- seq_len(nrow(scenarios))
prevalence <- list("balanced" = c(0.50, 0.50), "real-like" = c(0.25, 0.14))

# Intercept giving the required positive rate when x' beta ~ N(0, s^2)
intercept_for <- function(prev, s) {
  f <- function(a) integrate(function(z) plogis(a + s * z) * dnorm(z), -Inf, Inf)$value - prev
  uniroot(f, c(-30, 30))$root
}

make_betas <- function(rho, s, p) {
  delta <- sqrt((1 - rho) / (1 + rho))
  q <- qr.Q(qr(matrix(rnorm(p * 2), p, 2)))           # two orthonormal vectors
  b0 <- q[, 1]; u <- q[, 2]
  b1 <- b0 + delta * u; b2 <- b0 - delta * u
  cbind(s * b1 / sqrt(sum(b1^2)), s * b2 / sqrt(sum(b2^2)))
}

simulate_task_data <- function(n, beta, alpha) {
  X <- matrix(rnorm(n * length(beta)), n, length(beta))
  prob <- plogis(alpha + X %*% beta)
  list(X = X, y = rbinom(n, 1, prob), prob = as.vector(prob))
}

run_replicate <- function(sc, rep) {
  set.seed(SEED + 10000 * sc$id + rep)
  B <- make_betas(sc$rho, SIGNAL, P)
  prev <- prevalence[[sc$imbalance]]
  alpha <- vapply(1:2, function(t) intercept_for(prev[t], SIGNAL), 0)
  n_tr <- c(sc$n_small, N_LARGE)
  tr <- lapply(1:2, function(t) simulate_task_data(n_tr[t], B[, t], alpha[t]))
  te <- lapply(1:2, function(t) simulate_task_data(N_TEST, B[, t], alpha[t]))
  stack <- function(L) list(X = rbind(L[[1]]$X, L[[2]]$X), y = c(L[[1]]$y, L[[2]]$y),
                            prob = c(L[[1]]$prob, L[[2]]$prob),
                            task = rep(1:2, c(length(L[[1]]$y), length(L[[2]]$y))))
  TR <- stack(tr); TE <- stack(te)

  res <- compare_models(TR$X, TR$y, TR$task, TE$X, TE$y, TE$task)
  # Oracle = true probabilities: the best any model could do (reference line)
  # (threshold at the task's positive rate, so its balanced accuracy is fair)
  orc <- task_metrics(TE$y, qlogis(TE$prob) - qlogis(prev[TE$task]), TE$task)
  orc <- data.frame(model = "oracle", orc, lambda0 = NA, lambdav = NA, lambda = NA,
                    converged = TRUE, seconds = 0)
  cbind(scenario = sc$id, rho = sc$rho, n_small = sc$n_small,
        imbalance = sc$imbalance, rep = rep, rbind(res, orc),
        cos_true = cosine(B[, 1], B[, 2]))
}

SIM_DIR <- file.path(OUT_DIR, "sim")
dir.create(SIM_DIR, recursive = TRUE, showWarnings = FALSE)
cat("Scenarios:", nrow(scenarios), " replicates:", R_REPS, " cores:", N_CORES, "\n")
for (k in seq_len(nrow(scenarios))) {
  f <- file.path(SIM_DIR, sprintf("scenario_%02d.rds", k))
  if (file.exists(f) && !QUICK && nrow(readRDS(f)) == R_REPS * 8) next   # resume
  sc <- scenarios[k, ]
  t0 <- Sys.time()
  out <- mclapply(seq_len(R_REPS), function(r) run_replicate(sc, r), mc.cores = N_CORES)
  bad <- vapply(out, inherits, logical(1), "try-error")
  if (any(bad)) stop("Scenario ", k, ": replicates failed: ", paste(which(bad), collapse = ", "))
  saveRDS(do.call(rbind, out), f)
  cat(sprintf("Scenario %2d/%d (rho = %.2f, n_small = %4d, %s) done in %.1f min\n",
              k, nrow(scenarios), sc$rho, sc$n_small, sc$imbalance,
              as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}

sim <- do.call(rbind, lapply(seq_len(nrow(scenarios)), function(k)
  readRDS(file.path(SIM_DIR, sprintf("scenario_%02d.rds", k)))))
sim$task_name <- c("Small task", "Large task")[sim$task]
saveRDS(sim, file.path(OUT_DIR, "sim_results.rds"))
cat("Saved", file.path(OUT_DIR, "sim_results.rds"), "(", nrow(sim), "rows )\n")
