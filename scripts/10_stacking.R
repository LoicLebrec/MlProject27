# Stacking: combine XGBoost, random forest and elastic net with weights learned
# on out-of-fold predictions.
# Needs outputs/features/{learn,test}_features.rds (04_build_features.R),
#       outputs/models/rf_tuning.csv               (05_random_forest.R),
#       outputs/models/xgb_tuning.csv              (07_xgboost.R).

# Method
#   1. Same 80/20 split as the other scripts.
#   2. On the 80%: 5-fold out-of-fold predictions of each base model. Every
#      person is predicted by models that did not see them.
#   3. Regress the target on those predictions, weights >= 0 -> the stack.
#   4. Base models refit on the 80%, stack scored on the 20%.
#   5. Same steps on the whole learn set, predictions on the test set.
#
# Output: outputs/models/stack_{metrics,weights,predictions}.csv

suppressPackageStartupMessages({
  library(data.table)
  library(ranger)
  library(xgboost)
  library(glmnet)
})
out <- "outputs/models"
threads <- max(1, parallel::detectCores() - 1, na.rm = TRUE)
k <- 5

raw <- readRDS("outputs/features/learn_features.rds")
test_raw <- readRDS("outputs/features/test_features.rds")
rf_best <- fread(file.path(out, "rf_tuning.csv"))[order(-oob_r2)][1]
xgb_best <- fread(file.path(out, "xgb_tuning.csv"))[order(cv_rmse)][1]

ids  <- c("person_id", "insee_code", "job_description", "ret_job_description",
          "club", "X", "Y")
logs <- c("job_log_salary", "log_retirement_pay", "log_city_population")

is_cat <- function(v) is.character(v) || is.factor(v)
as_cat <- function(v) { v <- as.character(v); v[is.na(v)] <- "unknown"; v }

learn_prep <- function(d, drop, min_count = 20) {
  x <- setdiff(names(d), c(drop, "target"))
  cat <- x[sapply(x, function(v) is_cat(d[[v]]))]
  num <- setdiff(x, cat)
  list(num = num,
       levels = lapply(setNames(cat, cat), function(v) unique(as_cat(d[[v]]))),
       common = lapply(setNames(cat, cat), function(v) {
         tab <- table(as_cat(d[[v]])); names(tab)[tab >= min_count]
       }),
       median = sapply(num, function(v) {
         z <- as.numeric(d[[v]]); z <- z[is.finite(z)]
         if (length(z)) median(z) else 0
       }))
}
num_matrix <- function(d, p) {
  m <- matrix(unlist(lapply(p$num, function(v) as.numeric(d[[v]]))),
              nrow = nrow(d), dimnames = list(NULL, p$num))
  m[!is.finite(m)] <- NA
  m
}
dummies <- function(d, p) {
  do.call(cbind, lapply(names(p$common), function(v) {
    l <- p$common[[v]]
    if (!length(l)) return(NULL)
    m <- outer(as_cat(d[[v]]), l, "==") + 0
    colnames(m) <- paste0(v, "=", l)
    m
  }))
}

# Base models: each takes training rows and returns predictions on new

fit_xgb <- function(tr, new) {
  p <- learn_prep(tr, c(ids, logs))
  mat <- function(d) cbind(num_matrix(d, p), dummies(d, p))
  set.seed(27)
  m <- xgb.train(
    params = list(objective = "reg:squarederror", learning_rate = 0.05,
                  max_depth = xgb_best$depth, min_child_weight = xgb_best$child,
                  subsample = 0.8, colsample_bytree = 0.5, nthread = threads),
    data = xgb.DMatrix(mat(tr), label = tr$target),
    nrounds = xgb_best$trees, verbose = 0)
  predict(m, xgb.DMatrix(mat(new)))
}

fit_rf <- function(tr, new) {
  p <- learn_prep(tr, c(ids, logs))
  tab <- function(d) {
    n <- num_matrix(d, p); n[is.na(n)] <- -1
    f <- lapply(names(p$levels), function(v) {
      l <- union(p$levels[[v]], "unknown")
      z <- as_cat(d[[v]]); z[!z %in% l] <- "unknown"
      factor(z, levels = l)
    })
    names(f) <- names(p$levels)
    cbind(as.data.table(n), as.data.table(f))
  }
  x <- tab(tr)
  m <- ranger(x = x, y = tr$target, num.trees = 500,
              mtry = min(rf_best$mtry, ncol(x)), min.node.size = rf_best$min_n,
              respect.unordered.factors = "order", num.threads = threads,
              seed = 27)
  predict(m, tab(new), num.threads = threads)$predictions
}


#Linear model
fit_enet <- function(tr, new) {
  p <- learn_prep(tr, c(ids, "job_salary", "retirement_pay", "city_population"))
  mat <- function(d) {
    n <- num_matrix(d, p)
    miss <- is.na(n) + 0
    colnames(miss) <- paste0(colnames(n), "_missing")
    for (v in p$num) n[is.na(n[, v]), v] <- p$median[[v]]
    cbind(n, miss, dummies(d, p))
  }
  set.seed(27)
  m <- cv.glmnet(mat(tr), tr$target, alpha = 0.5, nfolds = 5)
  as.numeric(predict(m, mat(new), s = "lambda.min"))
}


models <- list(xgboost = fit_xgb, random_forest = fit_rf, elastic_net = fit_enet)

#STACKING 

oof_predictions <- function(d) {
  set.seed(27)
  fold <- sample(rep_len(seq_len(k), nrow(d)))
  p <- matrix(NA_real_, nrow(d), length(models),
              dimnames = list(NULL, names(models)))
  for (f in seq_len(k)) {
    cat("  fold", f, "of", k, "\n")
    for (m in names(models))
      p[fold == f, m] <- models[[m]](d[fold != f], d[fold == f])
  }
  p
}

base_predictions <- function(d, new) sapply(models, function(fit) fit(d, new))

fit_weights <- function(p, y) {
  best <- NULL
  for (s in seq_len(2^ncol(p) - 1)) {
    use <- which(bitwAnd(s, 2^(seq_len(ncol(p)) - 1)) > 0)
    m <- lm.fit(cbind(1, p[, use, drop = FALSE]), y)
    if (anyNA(m$coefficients) || any(m$coefficients[-1] < 0)) next
    rss <- sum(m$residuals^2)
    if (is.null(best) || rss < best$rss) {
      w <- setNames(numeric(ncol(p)), colnames(p))
      w[use] <- m$coefficients[-1]
      best <- list(rss = rss, w = c(intercept = m$coefficients[[1]], w))
    }
  }
  best$w
}
stack_predict <- function(w, p) as.numeric(w[1] + p %*% w[-1])

set.seed(27)
bins <- cut(raw$target, quantile(raw$target, 0:10 / 10), include.lowest = TRUE)
idx <- unlist(lapply(split(seq_len(nrow(raw)), bins),
                     function(i) sample(i, round(0.8 * length(i)))))
train <- raw[idx]
hold  <- raw[-idx]

cat("Out-of-fold predictions on the 80%\n")
w_eval <- fit_weights(oof_predictions(train), train$target)
p_hold <- base_predictions(train, hold)
p_hold <- cbind(p_hold, average = rowMeans(p_hold[, c("xgboost", "random_forest")]),
                stack = stack_predict(w_eval, p_hold))

r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)
rmse <- function(y, p) sqrt(mean((y - p)^2))
y <- hold$target

metrics <- data.table(model = colnames(p_hold),
                      r2 = apply(p_hold, 2, function(p) r2(y, p)),
                      rmse = apply(p_hold, 2, function(p) rmse(y, p)))
fwrite(metrics, file.path(out, "stack_metrics.csv"))
cat("\nHoldout scores (average = XGBoost and random forest, 50/50):\n")
print(metrics[order(-r2)], digits = 4)

#Resampling to check if these good results are legit

set.seed(27)
gain <- replicate(2000, {
  i <- sample(length(y), replace = TRUE)
  r2(y[i], p_hold[i, "stack"]) - r2(y[i], p_hold[i, "xgboost"])
})
ci <- quantile(gain, c(0.025, 0.975))
cat(sprintf("\nR2 gain of the stack over XGBoost: %+.4f (95%% interval %+.4f to %+.4f)\n",
            metrics[model == "stack", r2] - metrics[model == "xgboost", r2],
            ci[1], ci[2]))

#Final stack

cat("\nOut-of-fold predictions on the whole learn set\n")
w_final <- fit_weights(oof_predictions(raw), raw$target)
weights <- data.table(term = names(w_final), holdout_run = w_eval, final = w_final)
fwrite(weights, file.path(out, "stack_weights.csv"))
cat("\nWeights:\n")
print(weights, digits = 3)

pred <- stack_predict(w_final, base_predictions(raw, test_raw))
fwrite(data.table(person_id = test_raw$person_id, target = round(pred, 2)),
       file.path(out, "stack_predictions.csv"))
cat("\nWritten to", out, "\n")

