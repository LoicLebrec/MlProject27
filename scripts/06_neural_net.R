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
