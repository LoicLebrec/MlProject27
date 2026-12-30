# Boosting (LightGBM), tuned by random search: each setting scored by 5-fold
# cross-validation on the 80% (same folds for every setting), number of trees
# chosen by early stopping inside it. Best setting refit on the 80% and
# scored on the same 20% holdout as the random forest (same seed and split).
# First try, untuned (learning rate 0.03, 31 leaves): holdout R² 0.652.
# Needs outputs/features/learn_features.rds (scripts/04_build_features.R).
# Run from the repo root: Rscript scripts/07_lightgbm.R  (about 20 min)
# Output: outputs/models/lgb_{tuning,group_comparison,final_cv}.csv,
#         lgb_final_oof.rds, predictions.csv, estimate.txt (final model),
#         lgb_{pred_vs_actual,residuals,shap_beeswarm,shap_waterfall_*}.png,
#         lgb_shap_importance.csv, lgb_largest_errors.csv (assessment)
#
# LightGBM handles missing values and categories itself: numeric NA are sent
# to the side of each split that reduces the error most; categorical columns
# are converted to integer codes (NA -> code 0, its own category) and split
# by grouping categories. No imputation.

suppressPackageStartupMessages({
  library(data.table)
  library(lightgbm)
  library(ggplot2)
  library(shapviz)
})

d <- readRDS("outputs/features/learn_features.rds")
ids <- d$person_id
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

# ---- One model for everyone vs one per group, final model ------------------
# 5-fold cross-validation on the whole learn set, folds stratified on
# group x target decile, best setting above (same number of trees). Global:
# one model, group as a column. Per group: one model per group, trained on
# that group only. A group gets its own model in the final model only if it
# wins in all 5 folds. Settings were chosen on the 80%, which overlaps these
# folds: the clean check is the holdout R² above.
set.seed(27)
conv_all <- lgb.convert_with_rules(d[, !"target"])
x_all <- as.matrix(conv_all$data)
grp <- as.character(d$group)
d[, dec := cut(target, quantile(target, 0:10 / 10), include.lowest = TRUE),
  by = group]
d[, fold := sample(rep_len(1:5, .N)), by = .(group, dec)]
fit_lgb <- function(rows) {
  ds <- lgb.Dataset(x_all[rows, ], label = d$target[rows],
                    categorical_feature = cats,
                    params = list(feature_pre_filter = FALSE))
  lgb.train(params, ds, nrounds = best$trees, verbose = -1)
}
d[, `:=`(pred_global = NA_real_, pred_group = NA_real_)]
for (f in 1:5) {
  tr <- which(d$fold != f); te <- which(d$fold == f)
  d[te, pred_global := predict(fit_lgb(tr), x_all[te, ])]
  for (g in unique(grp)) {
    te_g <- te[grp[te] == g]
    d[te_g, pred_group := predict(fit_lgb(tr[grp[tr] == g]), x_all[te_g, ])]
  }
  cat("Fold", f, "\n")
}
by_fold <- d[, .(global = r2(target, pred_global),
                 per_group = r2(target, pred_group)), by = .(group, fold)]
comparison <- by_fold[, .(global = mean(global), per_group = mean(per_group),
                          folds_better = sum(per_group > global)), by = group]
print(comparison, digits = 3)
fwrite(comparison, "outputs/models/lgb_group_comparison.csv")

own <- comparison[folds_better == 5, as.character(group)]
d[, pred_final := fifelse(group %in% own, pred_group, pred_global)]
cv <- rbind(d[, .(group = "all", r2 = r2(target, pred_final),
                  rmse = sqrt(mean((target - pred_final)^2)),
                  mae = mean(abs(target - pred_final))), by = fold],
            d[, .(r2 = r2(target, pred_final),
                  rmse = sqrt(mean((target - pred_final)^2)),
                  mae = mean(abs(target - pred_final))), by = .(group, fold)])
final_cv <- cv[, .(r2 = mean(r2), r2_sd = sd(r2), rmse = mean(rmse),
                   rmse_sd = sd(rmse), mae = mean(mae), mae_sd = sd(mae)),
               by = group]
cat("Groups with their own model:", if (length(own)) own else "none", "\n")
print(final_cv, digits = 3)
fwrite(final_cv, "outputs/models/lgb_final_cv.csv")
saveRDS(d[, .(group, fold, target, pred = pred_final)],
        "outputs/models/lgb_final_oof.rds")

# Final model on the whole learn set, predictions on the test set.
test_raw <- readRDS("outputs/features/test_features.rds")
te <- copy(test_raw)
te[, (lgl) := lapply(.SD, as.integer), .SDcols = lgl]
x_test <- as.matrix(lgb.convert_with_rules(te[, colnames(x_all), with = FALSE],
                                           rules = conv_all$rules)$data)
all_rows <- seq_len(nrow(d))
final <- fit_lgb(all_rows)
pred <- predict(final, x_test)
for (g in own) {
  i <- which(test_raw$group == g)
  pred[i] <- predict(fit_lgb(all_rows[grp == g]), x_test[i, ])
}
fwrite(data.table(person_id = test_raw$person_id, target = round(pred, 2)),
       "outputs/models/predictions.csv")
# estimate.txt: a single number (brief section 3.2), the 5-fold CV R².
writeLines(sprintf("%.3f", final_cv[group == "all", r2]),
           "outputs/models/estimate.txt")
cat(sprintf("Estimate: CV R2 %.3f (sd %.3f), holdout R2 %.3f\n",
            final_cv[group == "all", r2], final_cv[group == "all", r2_sd],
            r2(hold$target, hold$pred)))

# ---- Assessment of the final model ----------------------------------------
# Plots and errors use the out-of-fold predictions above: each person is
# predicted by a model that never saw them, so they behave like new data.
# SHAP values come from the final model (all learn data), for interpretation.
out <- "outputs/models"
d[, `:=`(person_id = ids, resid = target - pred_final)]

p <- ggplot(d, aes(pred_final, target)) +
  geom_point(alpha = 0.15, size = 0.6) +
  geom_abline(colour = "red") +
  scale_x_log10() + scale_y_log10() +
  labs(x = "Predicted (log scale)", y = "Actual (log scale)",
       title = "Out-of-fold predictions vs actual values")
ggsave(file.path(out, "lgb_pred_vs_actual.png"), p, width = 6, height = 6, dpi = 150)

p <- ggplot(d, aes(pred_final, resid)) +
  geom_point(alpha = 0.15, size = 0.6) +
  geom_hline(yintercept = 0, colour = "red") +
  geom_smooth(se = FALSE, colour = "blue", method = "gam") +
  scale_x_log10() +
  labs(x = "Predicted (log scale)", y = "Residual (actual - predicted)",
       title = "Residuals vs predicted values (out-of-fold)")
ggsave(file.path(out, "lgb_residuals.png"), p, width = 7, height = 5, dpi = 150)

# SHAP on 2,000 random persons for the beeswarm, plus the 3 largest errors.
set.seed(27)
worst <- order(-abs(d$resid))
rows <- unique(c(sample(nrow(d), 2000), worst[1:3]))
sv <- shapviz(final, X_pred = x_all[rows, ],
              X = d[rows, colnames(x_all), with = FALSE])
ggsave(file.path(out, "lgb_shap_beeswarm.png"),
       sv_importance(sv, kind = "beeswarm", max_display = 15),
       width = 8, height = 6, dpi = 150)
for (k in 1:3) {
  ggsave(file.path(out, sprintf("lgb_shap_waterfall_%d.png", k)),
         sv_waterfall(sv, row_id = match(worst[k], rows), max_display = 12),
         width = 8, height = 5, dpi = 150)
}
imp <- data.table(variable = colnames(x_all),
                  mean_abs_shap = colMeans(abs(get_shap_values(sv))))
setorder(imp, -mean_abs_shap)
fwrite(imp, file.path(out, "lgb_shap_importance.csv"))
print(head(imp, 15), digits = 3)

# 20 largest errors, with the main variables to read who they are.
keep <- c("person_id", "group", "target", "pred_final", "resid",
          head(imp$variable, 8))
errors <- d[worst[1:20], ..keep]
fwrite(errors, file.path(out, "lgb_largest_errors.csv"))
print(errors, digits = 3)
cat("Share of residuals > 0 among the 1% largest errors:",
    round(mean(d$resid[worst[1:round(0.01 * nrow(d))]] > 0), 2), "\n")
