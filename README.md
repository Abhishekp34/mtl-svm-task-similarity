# Multi-task SVM project (STAT*6801)

Open this folder in RStudio (or `setwd()` to it). To run everything: `source("code/run_all.R")`.
Or run the scripts one at a time, in this order:

| Script | What it does | Output | Time |
|---|---|---|---|
| `code/00_setup.R` | Settings and lambda grid; loads the functions (every script sources it) | - | - |
| `code/01_functions.R` | M-SVM solver; independent / pooled / multi-task SVM; cross-validation; metrics | - | - |
| `code/02_prepare_data.R` | Cleans the data, builds the two feature sets | `results/prepared_data.rds` | seconds |
| `code/03_descriptives.R` | Descriptive statistics by visitor type | `results/table_descriptives.csv` | seconds |
| `code/04_real_analysis.R` | Experiment 2: learning curves (with/without PageValues) + task-similarity bootstrap | `results/real_learning_curve.rds`, `results/real_similarity.rds` | ~20 min |
| `code/05_simulation.R` | Experiment 1: 18 scenarios x 100 replicates | `results/sim_results.rds` | ~30 min |
| `code/06_compare_models.R` | Model comparison: performance tables, paired tests, best model per condition | `results/table_*.csv` | seconds |
| `code/07_figures.R` | All figures (PNG + PDF) | `figures/` | seconds |
| `code/check_solver.R` | Optional: checks the solver (gradient, limiting cases) | printed | < 1 min |

`04` and `05` save progress and resume where they stopped. Each has `QUICK <- TRUE`
at the top for a 2-minute test run.

## Result tables (results/)

| File | Contents |
|---|---|
| `table_descriptives.csv` | Sessions, purchase rate and predictor means by visitor type |
| `table_real_performance.csv`, `table_sim_performance.csv` | Mean and SE of PR-AUC, balanced accuracy, F1, precision, recall per model and condition; `rank_PR_AUC` (1 = best) |
| `table_real_comparisons.csv`, `table_sim_comparisons.csv` | Paired differences (M-SVM - Independent, M-SVM - Pooled, Pooled - Independent): mean, 95% CI, Holm-adjusted p-value, % of splits/replicates won, conclusion |
| `table_best_model.csv` | Best model per condition and whether it is clearly better than the others |
| `table_sim_sharing.csv` | How much sharing cross-validation chose in each scenario |

Real data uses the corrected resampled t-test (Nadeau & Bengio, 2003) because the
train/test splits overlap; the simulation uses ordinary paired t-tests because
replicates are independent.

## Model
w_t = w0 + v_t (Evgeniou & Pontil, 2004); squared-hinge (L2-loss) linear SVM;
classes balanced within each task; task-specific unpenalised intercepts.
Pooled SVM = v_t forced to 0; Independent SVM = each task fitted on its own.
M-SVM tunes (lambda_shared, lambda_task) on an 11 x 11 grid by 5-fold CV.
Verified against scikit-learn's LinearSVC (coefficients agree to 3e-5).
