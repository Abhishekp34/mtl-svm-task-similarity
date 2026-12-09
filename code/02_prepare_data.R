# =============================================================================
# 02_prepare_data.R
# Reads the raw UCI file and builds the two feature sets used in the analysis:
#   * main        : WITHOUT PageValues (leakage-safe)          -> 17 predictors
#   * sensitivity : WITH PageValues                            -> 18 predictors
# Output: results/prepared_data.rds
# =============================================================================
source(file.path("code", "00_setup.R"))

raw <- read.csv(DATA_FILE, stringsAsFactors = FALSE)
stopifnot(nrow(raw) == 12330, ncol(raw) == 18)

# ---- tasks --------------------------------------------------------------------
# Task 1 = New visitors (small task), Task 2 = Returning visitors (large task).
# The 'Other' category (85 sessions) is excluded.
cat("Visitor types:\n"); print(table(raw$VisitorType))
d <- subset(raw, VisitorType != "Other")
task <- ifelse(d$VisitorType == "New_Visitor", 1L, 2L)
y <- as.integer(d$Revenue == "TRUE" | d$Revenue == TRUE)
TASK_NAMES <- c("New visitors", "Returning visitors")

cat("Duplicated rows (kept):", sum(duplicated(raw)), "\n")

# ---- predictors -------------------------------------------------------------------
# Counts / durations / rates are strongly right-skewed -> log(1 + x).
num_vars <- c("Administrative", "Administrative_Duration", "Informational",
              "Informational_Duration", "ProductRelated", "ProductRelated_Duration",
              "BounceRates", "ExitRates", "SpecialDay")

# Month: January and April are absent; February (1 new visitor) and June
# (30 new visitors) are too sparse, so merge them with the neighbouring month.
month <- d$Month
month[month == "Feb"]  <- "Mar"
month[month == "June"] <- "Jul"
month <- factor(month, levels = c("Mar", "May", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))

# OperatingSystems, Browser, Region, TrafficType are arbitrary integer codes with
# 8-20 levels each; one-hot encoding them would add ~45 columns, too many when
# the new-visitor task has only 50 training rows. They are excluded.
build_X <- function(include_pagevalues) {
  vars <- if (include_pagevalues) c(num_vars, "PageValues") else num_vars
  X <- log1p(as.matrix(d[, vars]))
  X <- cbind(X, Weekend = as.integer(d$Weekend == "TRUE" | d$Weekend == TRUE))
  M <- model.matrix(~ month)[, -1, drop = FALSE]      # 7 dummies, March = reference
  colnames(M) <- sub("^month", "Month_", colnames(M))
  cbind(X, M)
}

X_main <- build_X(FALSE)
X_pv   <- build_X(TRUE)
cat("Predictors: main =", ncol(X_main), " with PageValues =", ncol(X_pv), "\n")

prepared <- list(X_main = X_main, X_pv = X_pv, y = y, task = task,
                 task_names = TASK_NAMES, raw = d)
saveRDS(prepared, file.path("results", "prepared_data.rds"))
cat("Saved results/prepared_data.rds  (n =", nrow(X_main), ")\n")
print(table(Task = TASK_NAMES[task], Purchase = y))
