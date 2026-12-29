# XGBoost on the feature table: tuning, holdout score (same 20% as the random
# forest), importance, and predictions on the test set.
# Needs outputs/features/{learn,test}_features.rds (scripts/04_build_features.R).
# Output: outputs/models/xgb_{tuning,metrics,importance,predictions}.csv

suppressPackageStartupMessages({
  library(data.table)
  library(xgboost)
})
out <- "outputs/models"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
threads <- max(1, parallel::detectCores() - 1, na.rm = TRUE)

raw      <- readRDS("outputs/features/learn_features.rds")
test_raw <- readRDS("outputs/features/test_features.rds")

# Same 80/20 split as 05_random_forest
set.seed(27)
bins <- cut(raw$target, quantile(raw$target, 0:10 / 10), include.lowest = TRUE)
idx <- unlist(lapply(split(seq_len(nrow(raw)), bins),
                     function(i) sample(i, round(0.8 * length(i)))))
train <- raw[idx]
hold  <- raw[-idx]

# Id, variables with hundreds of categories, and duplicates of other columns
# (same list as the random forest).
drop <- c("person_id", "insee_code", "job_description", "ret_job_description",
          "club", "job_log_salary", "log_retirement_pay",
          "log_city_population", "X", "Y")

# XGBoost needs a numeric matrix. Each category becomes a 0/1 column; the list of categories is learned on the
# training data only, and categories seen fewer than min_count times are skipped.
learn_levels <- function(d, min_count = 20) {
  x <- setdiff(names(d), c(drop, "target"))
  chr <- x[sapply(d[, ..x], function(v) is.character(v) || is.factor(v))]
  list(num = setdiff(x, chr),
       cat = lapply(setNames(chr, chr), function(v) {
         tab <- table(fifelse(is.na(d[[v]]), "unknown", as.character(d[[v]])))
         names(tab)[tab >= min_count]
       }))
}
to_matrix <- function(d, lv) {
  num <- sapply(lv$num, function(v) as.numeric(d[[v]]))
  cats <- lapply(names(lv$cat), function(v) {
    x <- as.character(d[[v]])
    x[is.na(x)] <- "unknown"
    m <- sapply(lv$cat[[v]], function(l) as.numeric(x == l))
    if (length(lv$cat[[v]])) colnames(m) <- paste0(v, "=", lv$cat[[v]])
    if (length(lv$cat[[v]])) m else NULL
  })
  do.call(cbind, c(list(num), cats))
}

lv     <- learn_levels(train)
dtrain <- xgb.DMatrix(to_matrix(train, lv), label = train$target)
dhold  <- xgb.DMatrix(to_matrix(hold, lv))

# 5-fold cross-validation inside the 80%. Early stopping picks the number of
# trees.
params <- function(depth, child) {
  list(objective = "reg:squarederror", eval_metric = "rmse",
       learning_rate = 0.05, max_depth = depth, min_child_weight = child,
       subsample = 0.8, colsample_bytree = 0.5, nthread = threads)
}
set.seed(27)
fold <- sample(rep_len(1:5, nrow(train)))
folds <- lapply(1:5, function(f) which(fold == f))

grid <- CJ(depth = c(3, 4, 6, 8), child = c(5, 20))
for (i in seq_len(nrow(grid))) {
  set.seed(27)
  cv <- xgb.cv(params = params(grid$depth[i], grid$child[i]), data = dtrain,
               nrounds = 3000, folds = folds, early_stopping_rounds = 50,
               verbose = 0)
  log <- as.data.table(cv$evaluation_log)
  best_row <- which.min(log$test_rmse_mean)
  grid[i, `:=`(trees = best_row, cv_rmse = log$test_rmse_mean[best_row])]
  cat(sprintf("depth %d, min_child_weight %d: %d trees, CV RMSE %.4f\n",
              as.integer(grid$depth[i]), as.integer(grid$child[i]),
              best_row, log$test_rmse_mean[best_row]))
}
setorder(grid, cv_rmse)
fwrite(grid, file.path(out, "xgb_tuning.csv"))
best <- grid[1]

# Getting the holdout to compare it with the base model and neural network
r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)

set.seed(27)
fit <- xgb.train(params = params(best$depth, best$child), data = dtrain,
                 nrounds = best$trees, verbose = 0)
hold[, pred := predict(fit, dhold)]

metrics <- rbind(
  hold[, .(group = "all", n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2)))],
  hold[, .(n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2))), by = group]
)
fwrite(metrics, file.path(out, "xgb_metrics.csv"))
cat("\nXGBoost, holdout:\n")
print(metrics, digits = 3)

# Random forest 
rf_file <- file.path(out, "rf_tuned_holdout.csv")
if (file.exists(rf_file)) {
  cat("\nHoldout R2, random forest vs XGBoost:\n")
  print(merge(fread(rf_file)[, .(group, rf_default = default, rf_tuned = tuned)],
              metrics[, .(group, xgboost = r2)], by = "group"), digits = 3)
}

# Gain, summed over the 0/1 columns of a same variable.
imp <- as.data.table(xgb.importance(model = fit))
imp <- imp[, .(gain = sum(Gain)), by = .(variable = sub("=.*$", "", Feature))]
setorder(imp, -gain)
fwrite(imp, file.path(out, "xgb_importance.csv"))
cat("\nMost important variables:\n")
print(head(imp, 15), digits = 3)

# Final iteration
lv_all <- learn_levels(raw)
set.seed(27)
final <- xgb.train(params = params(best$depth, best$child),
                   data = xgb.DMatrix(to_matrix(raw, lv_all), label = raw$target),
                   nrounds = best$trees, verbose = 0)
pred <- predict(final, xgb.DMatrix(to_matrix(test_raw, lv_all)))
fwrite(data.table(person_id = test_raw$person_id, target = round(pred, 2)),
       file.path(out, "xgb_predictions.csv"))
cat("\nWritten to", out, "\n")
