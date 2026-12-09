# =============================================================================
# 03_descriptives.R
# Descriptive statistics by task (required by the rubric for real data).
# Output: results/table_descriptives.csv
# =============================================================================
source(file.path("code", "00_setup.R"))
prep <- readRDS(file.path("results", "prepared_data.rds"))
d <- prep$raw
d$Task <- prep$task_names[prep$task]
d$Purchase <- prep$y

vars <- c("Administrative", "Informational", "ProductRelated",
          "ProductRelated_Duration", "BounceRates", "ExitRates", "PageValues")

fmt <- function(x) sprintf("%.2f (%.2f)", mean(x), sd(x))
rows <- list(
  "Sessions"              = tapply(d$Purchase, d$Task, length),
  "Purchases"             = tapply(d$Purchase, d$Task, sum),
  "Purchase rate (%)"     = round(100 * tapply(d$Purchase, d$Task, mean), 1),
  "Weekend sessions (%)"  = round(100 * tapply(d$Weekend == "TRUE" | d$Weekend == TRUE, d$Task, mean), 1)
)
for (v in vars) rows[[paste0(v, ", mean (SD)")]] <- tapply(d[[v]], d$Task, fmt)

tab <- do.call(rbind, lapply(rows, function(r) as.character(r[prep$task_names])))
colnames(tab) <- prep$task_names
tab <- data.frame(Characteristic = rownames(tab), tab, check.names = FALSE, row.names = NULL)
print(tab, right = FALSE)
write.csv(tab, file.path("results", "table_descriptives.csv"), row.names = FALSE)

# Purchase rate by month and task (useful for the data section)
print(round(100 * tapply(d$Purchase, list(d$Month, d$Task), mean), 1))
