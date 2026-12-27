# Boosting (LightGBM), tuned by random search: each setting scored by 5-fold
# cross-validation on the 80% (same folds for every setting), number of trees
# chosen by early stopping inside it. Best setting refit on the 80% and
# scored on the same 20% holdout as the random forest (same seed and split).
# First try, untuned (learning rate 0.03, 31 leaves): holdout R² 0.652.
# Needs outputs/features/learn_features.rds (scripts/04_build_features.R).
# Run from the repo root: Rscript scripts/07_xgboost.R  (about 15 min)
# Output: outputs/models/lgb_tuning.csv
#
# LightGBM handles missing values and categories itself: numeric NA are sent
# to the side of each split that reduces the error most; categorical columns
# are converted to integer codes (NA -> code 0, its own category) and split
# by grouping categories. No imputation.

suppressPackageStartupMessages({
  library(data.table)
  library(lightgbm)
})

d <- readRDS("outputs/features/learn_features.rds")
d[, c("person_id", "insee_code", "job_description", "ret_job_description",
      "club", "job_log_salary", "log_retirement_pay", "log_city_population",
      "X", "Y") := NULL]
lgl <- names(d)[sapply(d, is.logical)]
d[, (lgl) := lapply(.SD, as.integer), .SDcols = lgl]

set.seed(27)
bins <- cut(d$target, quantile(d$target, 0:10 / 10), include.lowest = TRUE)
idx <- unlist(lapply(split(seq_len(nrow(d)), bins),
                     function(i) sample(i, round(0.8 * length(i)))))
train <- d[idx]; hold <- d[-idx]

conv <- lgb.convert_with_rules(train[, !"target"])
x_hold <- lgb.convert_with_rules(hold[, !"target"], rules = conv$rules)$data
cats <- names(conv$rules)
dtrain <- lgb.Dataset(as.matrix(conv$data), label = train$target,
                      categorical_feature = cats,
                      params = list(feature_pre_filter = FALSE))

threads <- max(1, parallel::detectCores() - 1)
folds <- split(seq_len(nrow(train)), sample(rep_len(1:5, nrow(train))))
n_set <- 25
grid <- data.table(learning_rate = sample(c(0.01, 0.02, 0.05), n_set, TRUE),
                   num_leaves = sample(c(15, 31, 63, 127), n_set, TRUE),
                   min_data_in_leaf = sample(c(10, 20, 50, 100), n_set, TRUE),
                   feature_fraction = sample(c(0.5, 0.7, 0.9), n_set, TRUE),
                   lambda_l2 = sample(c(0, 1, 10), n_set, TRUE))
cv_one <- function(g) {
  params <- c(as.list(g), objective = "regression", metric = "l2",
              bagging_fraction = 0.8, bagging_freq = 1, num_threads = threads, verbose = -1, seed = 27)
  cv <- lgb.cv(params, dtrain, nrounds = 10000, folds = folds,
               early_stopping_rounds = 100, verbose = -1)
  list(trees = cv$best_iter, cv_mse = cv$best_score)
}
for (i in seq_len(n_set)) {
  grid[i, c("trees", "cv_mse") := cv_one(grid[i, 1:5])]
  cat(i, "/", n_set, "\n")
}
grid[, cv_r2 := 1 - cv_mse / var(train$target)]
setorder(grid, cv_mse)
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)
fwrite(grid, "outputs/models/lgb_tuning.csv")
print(grid, digits = 3)

best <- grid[1]
params <- c(as.list(best[, 1:5]), objective = "regression",
            bagging_fraction = 0.8, bagging_freq = 1, num_threads = threads,
            verbose = -1, seed = 27)
m <- lgb.train(params, dtrain, nrounds = best$trees, verbose = -1)
hold[, pred := predict(m, as.matrix(x_hold))]
r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)
print(rbind(hold[, .(group = "all", r2 = r2(target, pred))],
            hold[, .(r2 = r2(target, pred)), by = group]), digits = 3)
