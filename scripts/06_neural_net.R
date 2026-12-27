# This R script runs a deep learning model to evaluate how it could perform against the random forest
# made previously

library(data.table)
library(recipes)
library(brulee)

d <- readRDS("outputs/features/learn_features.rds")
lgl <- names(d)[sapply(d, is.logical)]
d[, (lgl) := lapply(.SD, as.integer), .SDcols = lgl]

set.seed(27)
bins <- cut(d$target, quantile(d$target, 0:10 / 10), include.lowest=TRUE)
idx <- unlist(lapply(split(seq_len(nrow(d)), bins),
                     function(i) sample(i, round(0.8 * length(i)))))

train <- d[idx]; hold <- d[-idx]

rec <- recipe(target ~ ., data = train) |>
  step_rm(person_id, insee_code, job_description, ret_job_description, club, X, Y) |>
  step_indicate_na(all_numeric_predictors()) |>   # remember what was missing
  step_impute_median(all_numeric_predictors()) |>
  step_novel(all_nominal_predictors()) |>
  step_unknown(all_nominal_predictors()) |>
  step_other(all_nominal_predictors(), threshold = 0.01) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())

torch::torch_manual_seed(27)
nn <- brulee_mlp(rec, data = train,
             hidden_units = c(128, 64), activation = c("relu", "relu"),
             dropout = 0.2, penalty = 0, optimizer = "ADAMw",
             learn_rate = 0.001, batch_size = 256,
             epochs = 200, validation = 0.1, stop_iter = 15)


p <- predict(nn, hold)$.pred
cat("Holdout R2:", 1 - sum((hold$target - p)^2) /
      sum((hold$target - mean(hold$target))^2), "\n")

# ---- Tuning ------------------------------------------------------------------
# Random search: 8 settings, 3-fold cross-validation on the 80% (same folds
# for every setting). brulee_mlp() re-estimates the recipe on each training
# fold. Folds run in parallel, each worker with 2 torch threads.
# The best setting is refit on the 80% and scored on the same 20% holdout
# as the random forest (same seed and split code).
library(future.apply)
set.seed(27)
grid <- data.table(units = sample(list(c(64, 32), c(128, 64), c(256, 128)), 8, TRUE),
                   dropout = sample(c(0, 0.2, 0.4), 8, TRUE),
                   penalty = sample(c(0, 1e-4, 1e-3), 8, TRUE),
                   learn_rate = sample(c(3e-4, 1e-3, 3e-3), 8, TRUE))
train[, fold := sample(rep_len(1:3, .N))]

fit_nn <- function(g, data) {
  torch::torch_set_num_threads(2)
  torch::torch_manual_seed(27)
  brulee::brulee_mlp(rec, data = data, hidden_units = g$units[[1]],
                     activation = c("relu", "relu"), dropout = g$dropout,
                     penalty = g$penalty, optimizer = "ADAMw",
                     learn_rate = g$learn_rate, batch_size = 256,
                     epochs = 200, validation = 0.1, stop_iter = 15)
}
r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)

jobs <- CJ(i = seq_len(nrow(grid)), f = 1:3)
plan(multisession, workers = 6)
jobs[, r2 := future_mapply(function(i, f) {
  m <- fit_nn(grid[i], train[fold != f, !"fold"])
  te <- train[fold == f]
  r2(te$target, predict(m, te)$.pred)
}, i, f, future.seed = TRUE, future.packages = c("data.table", "recipes"))]
plan(sequential)

grid[, `:=`(cv_r2 = jobs[, mean(r2), by = i]$V1,
            cv_sd = jobs[, sd(r2), by = i]$V1)]
grid[, units := sapply(units, paste, collapse = "-")]
setorder(grid, -cv_r2)
print(grid, digits = 3)
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)
fwrite(grid, "outputs/models/nn_tuning.csv")

best <- copy(grid[1])
best[, units := list(list(as.numeric(strsplit(units, "-")[[1]])))]
nn_best <- fit_nn(best, train[, !"fold"])
cat("Tuned holdout R2:", r2(hold$target, predict(nn_best, hold)$.pred), "\n")
