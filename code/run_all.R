# =============================================================================
# run_all.R - runs the whole project in order.
# Open the project folder in RStudio, then:  source("code/run_all.R")
#
# Long steps resume where they stopped, so if R is interrupted just run this
# file again: finished parts (real-data feature sets, simulation scenarios)
# are skipped.
#
# Approximate times on a laptop with ~8 cores:
#   02, 03, 06, 07 : seconds
#   04 real data   : ~20 min
#   05 simulation  : ~30 min (100 replicates x 18 scenarios)
# =============================================================================
.steps <- c("02_prepare_data.R", "03_descriptives.R", "04_real_analysis.R",
           "05_simulation.R", "06_compare_models.R", "07_figures.R")
for (.s in .steps) {
  cat("\n#############", .s, "#############\n")
  .t0 <- Sys.time()
  source(file.path("code", .s))      # same as running the script on its own
  cat("#############", .s, "finished in",
      round(as.numeric(difftime(Sys.time(), .t0, units = "mins")), 1), "min\n")
}
