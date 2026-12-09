# =============================================================================
# check_solver.R  (optional sanity checks; run once, takes < 1 minute)
#   1. analytic gradient = numerical gradient
#   2. M-SVM with a huge lambda_task gives the pooled SVM
#   3. M-SVM with a huge lambda_shared gives task-specific (separate) fits
# =============================================================================
source(file.path("code", "00_setup.R"))
set.seed(1)
prep <- readRDS(file.path("results", "prepared_data.rds"))
i <- c(sample(which(prep$task == 1), 300), sample(which(prep$task == 2), 700))
X <- apply_scaler(prep$X_main[i, ], fit_scaler(prep$X_main[i, ]))
y <- prep$y[i]; task <- prep$task[i]

# 1. gradient check (central finite differences at a random point)
ob <- make_objective(X, y, task, 0.01, 0.05)
par <- rnorm(ob$n_par, sd = 0.3)
num_grad <- sapply(seq_len(ob$n_par), function(j) {
  e <- replace(numeric(ob$n_par), j, 1e-6)
  (ob$fn(par + e) - ob$fn(par - e)) / 2e-6
})
cat("1. max |analytic - numerical| gradient:",
    signif(max(abs(ob$gr(par) - num_grad)), 3), "(should be < 1e-6)\n")

# 2. pooled limit
m_big  <- fit_model(X, y, task, "msvm", c(0.01, 1e4))
m_pool <- fit_model(X, y, task, "pooled", 0.01)
cat("2. max |W(msvm, lambda_task huge) - W(pooled)|:",
    signif(max(abs(m_big$W - m_pool$W)), 3), "(should be ~0)\n")

# 3. separate-task limit: shared part switched off by a huge lambda_shared
m_sep <- fit_model(X, y, task, "msvm", c(1e4, 0.01))
cat("3. ||w0|| with lambda_shared huge:", signif(sqrt(sum(m_sep$w0^2)), 3),
    "(should be ~0)\n")
cat("   converged:", m_big$converged, m_pool$converged, m_sep$converged, "\n")

# export for an external cross-check against scikit-learn
write.csv(data.frame(X, y = y, task = task), file.path("results", "check_data.csv"),
          row.names = FALSE)
m_ref <- fit_model(X, y, task, "msvm", c(0.01, 0.05))
write.csv(m_ref$W, file.path("results", "check_W_R.csv"), row.names = FALSE)
cat("objective at solution:", fit_core(X, y, task, 0.01, 0.05)$objective, "\n")
