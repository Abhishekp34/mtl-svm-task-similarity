# =============================================================================
# 06_compare_models.R
# Which model works better, by how much, and is the difference reliable?
#
# For every condition (real data: feature set x training size x task;
# simulation: scenario x task) this script produces
#   1. PERFORMANCE tables : mean and standard error of every metric per model,
#                           plus the rank of each model (1 = best PR-AUC)
#   2. COMPARISON tables  : paired differences between models
#                             M-SVM  - Independent   (does sharing help?)
#                             M-SVM  - Pooled        (is task-specific part needed?)
#                             Pooled - Independent
#                           with 95% CI, p-value (Holm-adjusted), and the % of
#                           splits/replicates in which the first model wins.
#   3. Sharing chosen by CV (simulation): log10(lambda_shared / lambda_task)
#
# Paired = both models were trained and tested on exactly the same data, so we
# compare them split-by-split (replicate-by-replicate), which removes the
# split-to-split noise.
#
# Tests
#   * Simulation: replicates are independent -> ordinary paired t-test.
#   * Real data : the 20 train/test splits overlap, so an ordinary t-test is
#     overconfident. We use the corrected resampled t-test of Nadeau & Bengio
#     (2003): variance multiplied by (1/J + n_test/n_train), J = no. of splits.
#
# Outputs (results/): table_real_performance.csv, table_real_comparisons.csv,
#   table_sim_performance.csv, table_sim_comparisons.csv, table_sim_sharing.csv,
#   table_best_model.csv
# =============================================================================
source(file.path("code", "00_setup.R"))

METRICS <- c("PR_AUC", "BalAcc", "F1", "Precision", "Recall")
MODEL_LABELS <- c(indep = "Independent SVM", pooled = "Pooled SVM",
                  msvm = "Multi-task SVM", oracle = "Oracle (true model)")
PAIRS <- list(c("msvm", "indep"), c("msvm", "pooled"), c("pooled", "indep"))

se <- function(v) sd(v, na.rm = TRUE) / sqrt(sum(!is.na(v)))

# ---- performance table: mean (SE) per model ------------------------------------
performance_table <- function(df, by) {
  keys <- unique(df[, by, drop = FALSE])
  out <- lapply(seq_len(nrow(keys)), function(k) {
    sub <- merge(df, keys[k, , drop = FALSE], by = by)
    rows <- lapply(split(sub, sub$model), function(m) {
      r <- data.frame(keys[k, , drop = FALSE], model = m$model[1], n = nrow(m), row.names = NULL)
      for (mt in METRICS) {
        r[[paste0(mt, "_mean")]] <- mean(m[[mt]], na.rm = TRUE)
        r[[paste0(mt, "_se")]]   <- se(m[[mt]])
      }
      r
    })
    tab <- do.call(rbind, rows)
    real_models <- tab$model != "oracle"
    tab$rank_PR_AUC <- NA
    tab$rank_PR_AUC[real_models] <- rank(-tab$PR_AUC_mean[real_models], ties.method = "min")
    tab
  })
  out <- do.call(rbind, out)
  out$model_label <- MODEL_LABELS[out$model]
  out
}

# ---- paired comparisons ------------------------------------------------------------
# id = column identifying the split / replicate (used to pair the models)
paired_tests <- function(df, by, id, metric, corrected = FALSE, test_train_ratio = NA) {
  keys <- unique(df[, by, drop = FALSE])
  out <- list()
  for (k in seq_len(nrow(keys))) {
    sub <- merge(df, keys[k, , drop = FALSE], by = by)
    wide <- reshape(sub[, c(id, "model", metric)], idvar = id, timevar = "model",
                    direction = "wide")
    for (pr in PAIRS) {
      a <- wide[[paste0(metric, ".", pr[1])]]; b <- wide[[paste0(metric, ".", pr[2])]]
      d <- a - b; d <- d[!is.na(d)]; J <- length(d)
      v <- var(d)
      v_eff <- if (corrected) (1 / J + test_train_ratio) * v else v / J
      tcrit <- qt(0.975, J - 1)
      tstat <- if (v_eff > 0) mean(d) / sqrt(v_eff) else 0
      out[[length(out) + 1]] <- data.frame(
        keys[k, , drop = FALSE], metric = metric,
        comparison = paste(MODEL_LABELS[pr[1]], "-", MODEL_LABELS[pr[2]]),
        mean_diff = mean(d), ci_low = mean(d) - tcrit * sqrt(v_eff),
        ci_high = mean(d) + tcrit * sqrt(v_eff),
        p_value = 2 * pt(-abs(tstat), J - 1),
        pct_first_wins = 100 * mean(d > 0), n_pairs = J, row.names = NULL)
    }
  }
  res <- do.call(rbind, out)
  res$p_holm <- p.adjust(res$p_value, method = "holm")   # many comparisons
  res$conclusion <- ifelse(res$p_holm >= 0.05, "no clear difference",
                    ifelse(res$mean_diff > 0, "first model better", "second model better"))
  res
}

fmt_round <- function(df) {           # round numeric columns for the CSV files
  num <- vapply(df, is.numeric, logical(1))
  df[num] <- lapply(df[num], function(v) signif(v, 4))
  df
}

best_model_table <- function(perf, comp, by, experiment) {
  keys <- unique(perf[, by, drop = FALSE])
  do.call(rbind, lapply(seq_len(nrow(keys)), function(k) {
    p <- merge(perf, keys[k, , drop = FALSE], by = by)
    p <- p[p$model != "oracle", ]
    best <- p$model[which.max(p$PR_AUC_mean)]
    c_ <- merge(comp[comp$metric == "PR_AUC", ], keys[k, , drop = FALSE], by = by)
    # is the best model clearly better than every other model?
    involved <- grepl(MODEL_LABELS[best], c_$comparison, fixed = TRUE)
    clear <- all(c_$p_holm[involved] < 0.05 &
                 ifelse(startsWith(c_$comparison[involved], MODEL_LABELS[best]),
                        c_$mean_diff[involved] > 0, c_$mean_diff[involved] < 0))
    data.frame(experiment = experiment, keys[k, , drop = FALSE],
               best_model = MODEL_LABELS[best],
               best_PR_AUC = round(max(p$PR_AUC_mean), 3),
               clearly_best = ifelse(clear, "yes", "no (tied with another model)"),
               row.names = NULL)
  }))
}

# =============================== REAL DATA ===========================================
real_file <- file.path("results", "real_learning_curve.rds")
if (file.exists(real_file)) {
  real <- readRDS(real_file)
  if (!is.data.frame(real)) real <- do.call(rbind, real)
  real$task_name <- c("New visitors", "Returning visitors")[real$task]
  real$n_new_train <- factor(real$n_new_train, levels = c("50", "100", "250", "all"))
  by_real <- c("features", "n_new_train", "task_name")

  perf_real <- performance_table(real, by_real)
  comp_real <- do.call(rbind, lapply(c("PR_AUC", "BalAcc"), function(mt)
    paired_tests(real, by_real, "split", mt, corrected = TRUE, test_train_ratio = 0.3 / 0.7)))
  write.csv(fmt_round(perf_real), file.path("results", "table_real_performance.csv"), row.names = FALSE)
  write.csv(fmt_round(comp_real), file.path("results", "table_real_comparisons.csv"), row.names = FALSE)
  best_real <- best_model_table(perf_real, comp_real, by_real, "real data")

  cat("\n================ REAL DATA: mean PR-AUC (rank) ================\n")
  show <- perf_real[, c(by_real, "model", "PR_AUC_mean", "PR_AUC_se", "rank_PR_AUC")]
  show$PR_AUC <- sprintf("%.3f (%.3f) #%d", show$PR_AUC_mean, show$PR_AUC_se, show$rank_PR_AUC)
  print(reshape(show[, c(by_real, "model", "PR_AUC")], idvar = by_real,
                timevar = "model", direction = "wide"), row.names = FALSE)
  cat("\n---- REAL DATA: M-SVM vs Independent SVM (PR-AUC, corrected t-test) ----\n")
  print(fmt_round(comp_real[comp_real$metric == "PR_AUC" &
          comp_real$comparison == "Multi-task SVM - Independent SVM",
          c(by_real, "mean_diff", "ci_low", "ci_high", "p_holm", "pct_first_wins", "conclusion")]),
        row.names = FALSE)
} else best_real <- NULL

# =============================== SIMULATION ===========================================
sim_file <- file.path("results", "sim_results.rds")
if (file.exists(sim_file)) {
  sim <- readRDS(sim_file)
  sim$task_name <- c("Small task", "Large task")[sim$task]
  by_sim <- c("imbalance", "n_small", "rho", "task_name")

  perf_sim <- performance_table(sim, by_sim)
  sim_models <- sim[sim$model != "oracle", ]
  comp_sim <- do.call(rbind, lapply(c("PR_AUC", "BalAcc"), function(mt)
    paired_tests(sim_models, by_sim, "rep", mt)))
  write.csv(fmt_round(perf_sim), file.path("results", "table_sim_performance.csv"), row.names = FALSE)
  write.csv(fmt_round(comp_sim), file.path("results", "table_sim_comparisons.csv"), row.names = FALSE)
  best_sim <- best_model_table(perf_sim, comp_sim, by_sim, "simulation")

  # Sharing chosen by CV: log10(lambda_shared / lambda_task).
  # Large values = shared part heavily penalised = little sharing (close to
  # independent SVM); small values = strong sharing (close to pooled SVM).
  ms <- sim[sim$model == "msvm" & sim$task == 1, ]
  ms$log_ratio <- log10(ms$lambda0 / ms$lambdav)
  sharing <- aggregate(log_ratio ~ imbalance + n_small + rho, data = ms,
                       FUN = function(v) c(median = median(v), q25 = unname(quantile(v, .25)),
                                           q75 = unname(quantile(v, .75))))
  sharing <- do.call(data.frame, sharing)
  sharing <- sharing[order(sharing$imbalance, sharing$n_small, -sharing$rho), ]
  write.csv(fmt_round(sharing), file.path("results", "table_sim_sharing.csv"), row.names = FALSE)

  cat("\n================ SIMULATION: small task, M-SVM - Independent (PR-AUC) ================\n")
  print(fmt_round(comp_sim[comp_sim$metric == "PR_AUC" & comp_sim$task_name == "Small task" &
          comp_sim$comparison == "Multi-task SVM - Independent SVM",
          c("imbalance", "n_small", "rho", "mean_diff", "ci_low", "ci_high", "p_holm",
            "pct_first_wins", "conclusion")]), row.names = FALSE)
  cat("\n---- CV-chosen sharing, median log10(lambda_shared / lambda_task) ----\n")
  print(fmt_round(sharing), row.names = FALSE)
} else best_sim <- NULL

# =============================== WHO WINS ============================================
best <- rbind(
  if (!is.null(best_real)) cbind(best_real[, c("experiment", "task_name")],
    condition = paste0(best_real$features, ", n_new = ", best_real$n_new_train),
    best_real[, c("best_model", "best_PR_AUC", "clearly_best")]),
  if (!is.null(best_sim)) cbind(best_sim[, c("experiment", "task_name")],
    condition = paste0(best_sim$imbalance, ", n_small = ", best_sim$n_small, ", rho = ", best_sim$rho),
    best_sim[, c("best_model", "best_PR_AUC", "clearly_best")]))
if (!is.null(best)) {
  write.csv(best, file.path("results", "table_best_model.csv"), row.names = FALSE)
  cat("\n================ BEST MODEL PER CONDITION (by PR-AUC) ================\n")
  print(best, row.names = FALSE)
}
