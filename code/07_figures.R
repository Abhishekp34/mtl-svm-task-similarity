# =============================================================================
# 07_figures.R
# All figures for the report. Run AFTER 04, 05 and 06.
# Each figure is saved as PNG (300 dpi, for Word/Google Docs) and PDF (for LaTeX)
# in figures/. Figures whose input is missing are skipped with a message.
#
#  fig1_real_learning_curve  : PR-AUC of the 3 models vs new-visitor training size
#  fig2_real_differences     : M-SVM - Independent and Pooled - Independent (95% CI)
#  fig3_real_similarity      : estimated task similarity, compared with the
#                              simulation's similarity levels
#  fig4_sim_performance      : small-task PR-AUC of every model, by scenario
#  fig5_sim_gain             : gain from sharing (vs Independent), small task, 95% CI
#  fig6_sim_gain_large_task  : the same for the large task (is it ever hurt?)
#  fig7_sim_sharing          : how much sharing cross-validation chose
#  fig8_sim_summary_heatmap  : mean gain of M-SVM over Independent + % of wins
# =============================================================================
source(file.path("code", "00_setup.R"))
library(ggplot2)

# Same colour and shape for a model in every figure (colour-blind-safe set,
# plus shapes so colour is never the only cue)
MODEL_LABELS <- c(indep = "Independent SVM", pooled = "Pooled SVM",
                  msvm = "Multi-task SVM", oracle = "Oracle (true model)")
MODEL_COLS   <- c("Independent SVM" = "#257de0", "Pooled SVM" = "#f47230",
                  "Multi-task SVM" = "#00b894", "Oracle (true model)" = "grey55")
MODEL_SHAPES <- c("Independent SVM" = 16, "Pooled SVM" = 17,
                  "Multi-task SVM" = 15, "Oracle (true model)" = 4)
COMP_COLS    <- c("Multi-task SVM - Independent SVM" = "#00b894",
                  "Pooled SVM - Independent SVM" = "#f47230")

theme_report <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey92"),
        strip.background = element_rect(fill = "grey95", colour = "grey80"),
        legend.position = "bottom", legend.title = element_blank())

save_fig <- function(p, name, w = 7, h = 5) {
  ggsave(file.path("figures", paste0(name, ".png")), p, width = w, height = h, dpi = 300)
  ggsave(file.path("figures", paste0(name, ".pdf")), p, width = w, height = h)
  cat("saved figures/", name, ".png / .pdf\n", sep = "")
}
pd <- position_dodge(width = 0.35)
FEATURE_LABELS <- c(main = "Without PageValues (main)", with_PageValues = "With PageValues")
rho_lab <- function(r) factor(sprintf("%.2f", r), levels = c("0.00", "0.55", "0.90"))

# =============================== REAL DATA ===========================================
perf_file <- file.path("results", "table_real_performance.csv")
if (file.exists(perf_file)) {
  perf <- read.csv(perf_file)
  perf$model_label <- factor(MODEL_LABELS[perf$model], levels = MODEL_LABELS)
  perf$n_new_train <- factor(perf$n_new_train, levels = c("50", "100", "250", "all"))
  perf$features <- factor(FEATURE_LABELS[perf$features], levels = FEATURE_LABELS)
  # PR-AUC of a classifier that guesses = the purchase rate (no-skill line)
  prep <- readRDS(file.path("results", "prepared_data.rds"))
  base <- data.frame(task_name = prep$task_names, rate = as.numeric(tapply(prep$y, prep$task, mean)))

  p1 <- ggplot(perf, aes(n_new_train, PR_AUC_mean, colour = model_label,
                         shape = model_label, group = model_label)) +
    geom_hline(data = base, aes(yintercept = rate), linetype = "dashed", colour = "grey50") +
    geom_line(position = pd, linewidth = 0.6) +
    geom_point(position = pd, size = 2.2) +
    geom_errorbar(aes(ymin = PR_AUC_mean - PR_AUC_se, ymax = PR_AUC_mean + PR_AUC_se),
                  width = 0.15, position = pd) +
    facet_grid(features ~ task_name, scales = "free_y") +
    scale_colour_manual(values = MODEL_COLS) + scale_shape_manual(values = MODEL_SHAPES) +
    labs(x = "New-visitor training sessions", y = "Test-set PR-AUC (mean, bars = 1 SE)",
         caption = "Dashed line: PR-AUC of random guessing (= purchase rate).") +
    theme_report
  save_fig(p1, "fig1_real_learning_curve", h = if (nlevels(droplevels(perf$features)) > 1) 6 else 3.8)
}

comp_file <- file.path("results", "table_real_comparisons.csv")
if (file.exists(comp_file)) {
  cp <- read.csv(comp_file)
  cp <- cp[cp$metric == "PR_AUC" & cp$comparison %in% names(COMP_COLS), ]
  cp$n_new_train <- factor(cp$n_new_train, levels = c("50", "100", "250", "all"))
  cp$features <- factor(FEATURE_LABELS[cp$features], levels = FEATURE_LABELS)
  p2 <- ggplot(cp, aes(n_new_train, mean_diff, colour = comparison, shape = comparison)) +
    geom_hline(yintercept = 0, colour = "grey40") +
    geom_pointrange(aes(ymin = ci_low, ymax = ci_high), position = pd, size = 0.4) +
    facet_grid(features ~ task_name, scales = "free_y") +
    scale_colour_manual(values = COMP_COLS) + scale_shape_manual(values = c(15, 17)) +
    labs(x = "New-visitor training sessions",
         y = "Difference in PR-AUC (95% CI)",
         caption = paste("Above 0: the model beats Independent SVM. CIs from the corrected",
                         "resampled t-test (Nadeau & Bengio, 2003).")) +
    theme_report
  save_fig(p2, "fig2_real_differences", h = if (nlevels(droplevels(cp$features)) > 1) 6 else 3.8)
}

sim_file_real <- file.path("results", "real_similarity.rds")
if (file.exists(sim_file_real)) {
  rs <- readRDS(sim_file_real)
  rs$features <- factor(FEATURE_LABELS[rs$features], levels = rev(FEATURE_LABELS))
  rs$ypos <- as.numeric(rs$features)
  p3 <- ggplot(rs, aes(cosine, ypos)) +
    geom_vline(xintercept = c(0, 0.55, 0.9), linetype = "dotted", colour = "grey50") +
    annotate("text", x = c(0, 0.55, 0.9), y = 2.45, size = 3, colour = "grey35",
             label = c("unrelated", "moderate", "high"), vjust = 0) +
    geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.15, colour = "grey30",
                  orientation = "y") +
    geom_point(size = 3, colour = "grey15") +
    scale_x_continuous(limits = c(-0.1, 1), breaks = seq(0, 1, 0.25)) +
    scale_y_continuous(breaks = seq_along(levels(rs$features)), labels = levels(rs$features),
                       limits = c(0.6, 2.7)) +
    labs(x = "Cosine similarity of the two tasks' coefficients (95% bootstrap CI)",
         y = NULL, caption = "Dotted lines: similarity levels used in the simulation.") +
    coord_cartesian(clip = "off") +
    theme_report
  save_fig(p3, "fig3_real_similarity", h = 2.6)
}

# =============================== SIMULATION ===========================================
sp_file <- file.path("results", "table_sim_performance.csv")
if (file.exists(sp_file)) {
  sp <- read.csv(sp_file)
  sp$model_label <- factor(MODEL_LABELS[sp$model], levels = MODEL_LABELS)
  sp$rho_f <- rho_lab(sp$rho)
  sp$n_lab <- factor(paste("n small =", sp$n_small), levels = paste("n small =", c(50, 250, 1000)))
  sp$imb_lab <- factor(sp$imbalance, levels = c("balanced", "real-like"),
                       labels = c("Balanced classes", "Real-like imbalance"))
  small <- sp[sp$task_name == "Small task", ]
  p4 <- ggplot(small, aes(rho_f, PR_AUC_mean, colour = model_label, shape = model_label,
                          group = model_label, linetype = model == "oracle")) +
    geom_line(position = pd, linewidth = 0.6) + geom_point(position = pd, size = 2.2) +
    geom_errorbar(aes(ymin = PR_AUC_mean - 1.96 * PR_AUC_se, ymax = PR_AUC_mean + 1.96 * PR_AUC_se),
                  width = 0.15, position = pd) +
    facet_grid(imb_lab ~ n_lab, scales = "free_y") +
    scale_colour_manual(values = MODEL_COLS) + scale_shape_manual(values = MODEL_SHAPES) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    labs(x = expression("Task similarity " * rho), y = "Small-task PR-AUC (mean, 95% CI)") +
    theme_report
  save_fig(p4, "fig4_sim_performance", w = 8, h = 5.5)
}

sc_file <- file.path("results", "table_sim_comparisons.csv")
if (file.exists(sc_file)) {
  sc <- read.csv(sc_file)
  sc <- sc[sc$metric == "PR_AUC" & sc$comparison %in% names(COMP_COLS), ]
  sc$rho_f <- rho_lab(sc$rho)
  sc$n_lab <- factor(paste("n small =", sc$n_small), levels = paste("n small =", c(50, 250, 1000)))
  sc$imb_lab <- factor(sc$imbalance, levels = c("balanced", "real-like"),
                       labels = c("Balanced classes", "Real-like imbalance"))
  gain_plot <- function(dd, ylab) {
    ggplot(dd, aes(rho_f, mean_diff, colour = comparison, shape = comparison, group = comparison)) +
      geom_hline(yintercept = 0, colour = "grey40") +
      geom_line(position = pd, linewidth = 0.5) +
      geom_pointrange(aes(ymin = ci_low, ymax = ci_high), position = pd, size = 0.4) +
      facet_grid(imb_lab ~ n_lab) +
      scale_colour_manual(values = COMP_COLS) + scale_shape_manual(values = c(15, 17)) +
      labs(x = expression("Task similarity " * rho), y = ylab,
           caption = "Above 0: the model beats Independent SVM (sharing helps). Below 0: sharing hurts.") +
      theme_report
  }
  save_fig(gain_plot(sc[sc$task_name == "Small task", ], "Gain in small-task PR-AUC (95% CI)"),
           "fig5_sim_gain", w = 8, h = 5.5)
  save_fig(gain_plot(sc[sc$task_name == "Large task", ], "Gain in large-task PR-AUC (95% CI)"),
           "fig6_sim_gain_large_task", w = 8, h = 5.5)

  # Summary heatmap: mean gain of M-SVM over Independent, with % of replicates won
  hm <- read.csv(sc_file)
  hm <- hm[hm$metric == "PR_AUC" & hm$comparison == "Multi-task SVM - Independent SVM", ]
  hm$rho_f <- rho_lab(hm$rho)
  hm$n_f <- factor(hm$n_small)
  hm$imb_lab <- factor(hm$imbalance, levels = c("balanced", "real-like"),
                       labels = c("Balanced classes", "Real-like imbalance"))
  hm$task_name <- factor(hm$task_name, levels = c("Small task", "Large task"))
  md <- ifelse(abs(hm$mean_diff) < 0.0005, 0, hm$mean_diff)
  hm$label <- sprintf("%s\n%d%% wins", ifelse(md == 0, "0.000", sprintf("%+.3f", md)),
                      round(hm$pct_first_wins))
  lim <- max(abs(hm$mean_diff))
  p8 <- ggplot(hm, aes(rho_f, n_f, fill = mean_diff)) +
    geom_tile(colour = "white", linewidth = 1) +
    geom_text(aes(label = label), size = 2.8, colour = "grey10") +
    facet_grid(task_name ~ imb_lab) +
    scale_fill_gradient2(low = "#d6604d", mid = "grey97", high = "#2166ac",
                         midpoint = 0, limits = c(-lim, lim), name = "Mean gain in PR-AUC",
                         breaks = signif(c(-lim, 0, lim) * 0.9, 1)) +
    labs(x = expression("Task similarity " * rho), y = "Small-task training size",
         caption = "Gain = M-SVM minus Independent SVM. Blue: sharing helps; red: sharing hurts.") +
    theme_report + theme(legend.title = element_text(size = 9), panel.grid = element_blank(),
                         legend.key.width = unit(1.6, "cm"))
  save_fig(p8, "fig8_sim_summary_heatmap", w = 7.5, h = 5.5)
}

sh_file <- file.path("results", "sim_results.rds")
if (file.exists(sh_file)) {
  sim <- readRDS(sh_file)
  ms <- sim[sim$model == "msvm" & sim$task == 1, ]
  ms$log_ratio <- log10(ms$lambda0 / ms$lambdav)
  ms$rho_f <- rho_lab(ms$rho)
  ms$n_lab <- factor(paste("n small =", ms$n_small), levels = paste("n small =", c(50, 250, 1000)))
  ms$imb_lab <- factor(ms$imbalance, levels = c("balanced", "real-like"),
                       labels = c("Balanced classes", "Real-like imbalance"))
  p7 <- ggplot(ms, aes(rho_f, log_ratio)) +
    geom_hline(yintercept = 0, colour = "grey60", linetype = "dotted") +
    geom_boxplot(fill = "#00b894", alpha = 0.35, colour = "grey25", outlier.size = 0.8, width = 0.55) +
    facet_grid(imb_lab ~ n_lab) +
    labs(x = expression("Task similarity " * rho),
         y = expression(log[10](lambda[shared] / lambda[task])),
         caption = "Higher = shared part penalised more = less sharing (closer to Independent SVM).") +
    theme_report
  save_fig(p7, "fig7_sim_sharing", w = 8, h = 5.5)
}
