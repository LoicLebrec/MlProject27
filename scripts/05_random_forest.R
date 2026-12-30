# Random forest on the feature table: holdout score, importance, association
# matrix of the top variables, and one model for everyone vs one per group.
# Needs outputs/features/learn_features.rds (scripts/04_build_features.R).
# Run from the repo root: Rscript scripts/05_random_forest.R  (a few minutes)
#
# Method
#   1. Split learn 80/20 (stratified on the target). The 20% is only used to
#      score the model.
#   2. One ranger forest, default settings, fit on the 80%.
#   3. R² on the 20%, overall and per group; out-of-bag R² as a check.
#   4. Tuning of mtry and min_n by out-of-bag R² on the
#      80%; best setting scored on the 20%.
#   5. Permutation importance, then the association matrix of the top
#      variables (plus the target), computed on the whole learn set.
#   6. 5-fold cross-validation on the whole learn set: one forest for
#      everyone vs one forest per group, on the same folds.
#   7. Hybrid (global model, own model for employees): CV performance, then
#      fit on the whole learn set and predictions on the test set.
#
# Output: outputs/models/rf_{metrics.csv,tuning.csv,tuned_holdout.csv,importance.csv,importance.png,
#         association.csv,association.png,group_cv_by_fold.csv,
#         group_comparison.csv,hybrid_cv.csv,hybrid_oof.rds},
#         outputs/models/{predictions.csv,estimate.txt}

suppressPackageStartupMessages({
  library(data.table)
  library(ranger)
  library(ggplot2)
})
out <- "outputs/models"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(27)
n_top <- 15   # variables kept in the association matrix
k <- 5        # cross-validation folds
threads <- max(1, parallel::detectCores() - 1)

# ---- Data ------------------------------------------------------------------
# Preprocessing: rf_prep(raw) returns a copy of the feature table ready for ranger:
#   - drops the id, the variables with hundreds of categories (job
#     descriptions are kept through their N1/N2 groups), log copies (trees
#     ignore monotone transforms) and Lambert X/Y (same as latitude/longitude);
#   - ranger accepts no NA: numeric NA -> -1 (outside every real range, so a
#     tree can isolate it), categorical NA -> level "unknown". job_info and
#     retired_info still tell apart "does not exist" and "unknown". A fixed
#     rule, nothing learned from the data, so it can be applied before any
#     split.

rf_drop <- c("person_id", "insee_code", "job_description",
             "ret_job_description", "club", "job_log_salary",
             "log_retirement_pay", "log_city_population", "X", "Y")

rf_prep <- function(raw) {
  d <- copy(raw)
  d[, (intersect(rf_drop, names(d))) := NULL]
  lgl <- names(d)[sapply(d, is.logical)]
  d[, (lgl) := lapply(.SD, as.integer), .SDcols = lgl]
  num <- setdiff(names(d)[sapply(d, is.numeric)], "target")
  d[, (num) := lapply(.SD, function(x) fifelse(is.na(x), -1, x)),
    .SDcols = num]
  chr <- names(d)[sapply(d, is.character)]
  d[, (chr) := lapply(.SD, function(x) factor(fifelse(is.na(x), "unknown", x))),
    .SDcols = chr]
  d
}

raw <- readRDS("outputs/features/learn_features.rds")
d <- rf_prep(raw)

# Stratified 80/20 split on target deciles.
bins <- cut(d$target, quantile(d$target, 0:10 / 10), include.lowest = TRUE)
idx <- unlist(lapply(split(seq_len(nrow(d)), bins),
                     function(i) sample(i, round(0.8 * length(i)))))
train <- d[idx]
hold  <- d[-idx]

# ---- Model -----------------------------------------------------------------
# respect.unordered.factors = "order": categories are sorted by mean target
# at each split, which works with many levels (departments, sectors).
rf <- ranger(target ~ ., data = train, num.trees = 500,
             importance = "permutation",
             respect.unordered.factors = "order",
             num.threads = threads, seed = 27)

r2 <- function(y, p) 1 - sum((y - p)^2) / sum((y - mean(y))^2)
hold[, pred := predict(rf, hold)$predictions]

metrics <- rbind(
  data.table(set = "out_of_bag", group = "all", n = nrow(train),
             r2 = rf$r.squared, rmse = sqrt(rf$prediction.error)),
  hold[, .(set = "holdout", group = "all", n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2)))],
  hold[, .(set = "holdout", n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2))), by = group]
)
fwrite(metrics, file.path(out, "rf_metrics.csv"))
print(metrics, digits = 3)

# ---- Tuning: mtry, min_n ---------------------------------------------------
# Scored by out-of-bag R² on the 80% (free cross-validation: each individual is
# predicted by the trees that did not see them). A log target was tested the
# same way: no gain (best OOB R² 0.594 both ways), so the raw target is kept.
grid <- CJ(mtry = c(10, 20, 30, 40, 50), min_n = c(5, 10, 20))
grid[, oob_r2 := mapply(function(mt, mn) {
  ranger(target ~ ., data = train, num.trees = 300, mtry = mt,
         min.node.size = mn, respect.unordered.factors = "order",
         num.threads = threads, seed = 27)$r.squared
}, mtry, min_n)]
setorder(grid, -oob_r2)
fwrite(grid, file.path(out, "rf_tuning.csv"))
print(grid, digits = 3)
best <- grid[1]

# Best setting refit on the 80% (500 trees), scored on the 20%.
rf_best <- ranger(target ~ ., data = train, num.trees = 500,
                  mtry = best$mtry, min.node.size = best$min_n,
                  respect.unordered.factors = "order",
                  num.threads = threads, seed = 27)
hold[, pred_best := predict(rf_best, hold)$predictions]
tuned <- rbind(
  hold[, .(group = "all", default = r2(target, pred), tuned = r2(target, pred_best))],
  hold[, .(default = r2(target, pred), tuned = r2(target, pred_best)), by = group]
)
fwrite(tuned, file.path(out, "rf_tuned_holdout.csv"))
print(tuned, digits = 3)

# ---- Importance ------------------------------------------------------------
imp <- data.table(variable = names(rf$variable.importance),
                  importance = rf$variable.importance)[order(-importance)]
fwrite(imp, file.path(out, "rf_importance.csv"))
print(head(imp, 20))

top20 <- head(imp, 20)
p_imp <- ggplot(top20, aes(importance, reorder(variable, importance))) +
  geom_col(fill = "#257de0", width = 0.7) +
  labs(x = "Permutation importance (increase in MSE)", y = NULL,
       title = "Random forest: 20 most important variables") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank())
ggsave(file.path(out, "rf_importance.png"), p_imp, width = 7, height = 6,
       dpi = 150, bg = "white")

# ---- Association matrix ----------------------------------------------------
# The top variables mix numeric and categorical columns, so one coefficient
# does not fit every pair:
#   numeric / numeric         -> Spearman correlation (signed, -1 to 1)
#   numeric / categorical     -> correlation ratio eta (0 to 1)
#   categorical / categorical -> Cramér's V (0 to 1)
# Computed on the raw learn table (before the -1 / "unknown" coding), on the
# persons where both variables exist, so the "none" coding of absent
# information does not create artificial links.
vars <- c("target", head(imp$variable, n_top))
a <- raw[, ..vars]
a[, names(a) := lapply(.SD, function(x) if (is.logical(x)) as.integer(x) else x)]
is_num <- sapply(a, is.numeric)

eta <- function(y, g) {
  ok <- !is.na(y) & !is.na(g) & g != "none"
  y <- y[ok]; g <- g[ok]
  if (length(unique(g)) < 2) return(NA_real_)
  m <- ave(y, g)
  sqrt(sum((m - mean(y))^2) / sum((y - mean(y))^2))
}
cramer <- function(x, y) {
  ok <- !is.na(x) & !is.na(y) & x != "none" & y != "none"
  t <- table(x[ok], y[ok])
  t <- t[rowSums(t) > 0, colSums(t) > 0, drop = FALSE]
  if (min(dim(t)) < 2) return(NA_real_)
  chi <- suppressWarnings(chisq.test(t, correct = FALSE)$statistic)
  sqrt(as.numeric(chi) / (sum(t) * (min(dim(t)) - 1)))
}
assoc <- function(i, j) {
  x <- a[[i]]; y <- a[[j]]
  if (is_num[i] && is_num[j]) {
    ok <- !is.na(x) & !is.na(y)
    if (sum(ok) < 30) return(NA_real_)
    return(cor(x[ok], y[ok], method = "spearman"))
  }
  if (is_num[i]) return(eta(x, y))
  if (is_num[j]) return(eta(y, x))
  cramer(x, y)
}

nv <- length(vars)
m <- matrix(1, nv, nv, dimnames = list(vars, vars))
for (i in seq_len(nv - 1)) for (j in (i + 1):nv) {
  m[i, j] <- m[j, i] <- assoc(vars[i], vars[j])
}
fwrite(as.data.table(m, keep.rownames = "variable"),
       file.path(out, "rf_association.csv"))

long <- as.data.table(as.table(m))
setnames(long, c("v1", "v2", "value"))
long[, `:=`(v1 = factor(v1, levels = vars), v2 = factor(v2, levels = rev(vars)))]
long[, kind := fifelse(is_num[as.character(v1)] & is_num[as.character(v2)],
                       "Spearman", "eta / V")]

p_cor <- ggplot(long, aes(v1, v2, fill = value)) +
  geom_tile(colour = "white", linewidth = 0.5) +
  geom_text(aes(label = fifelse(is.na(value), "", sprintf("%.2f", value))),
            size = 2.6, colour = "grey15") +
  scale_fill_gradient2(low = "#257de0", mid = "#efefef", high = "#d6453d",
                       midpoint = 0, limits = c(-1, 1), na.value = "grey85",
                       name = "Association") +
  labs(x = NULL, y = NULL,
       title = sprintf("Association between the target and the %d most important variables", n_top),
       subtitle = "Spearman between numeric pairs (signed); eta (numeric x categorical) and Cramér's V (categorical pairs) are 0 to 1") +
  coord_fixed() +
  theme_minimal(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid = element_blank(),
        plot.subtitle = element_text(size = 8))
ggsave(file.path(out, "rf_association.png"), p_cor, width = 10, height = 9,
       dpi = 150, bg = "white")

# ---- One model for everyone vs one per group -----------------------------
# - 5-fold cross-validation on the whole learn set, folds stratified on
#   group x target decile. Both approaches use exactly the same folds, so
#   every person gets one out-of-fold prediction from each.
# - Global: one forest on all training observations, with group as a column.
# - Per group: one forest per group, trained only on that group's
#   training person_id; columns that are constant inside the group (e.g.
#   every job column for the retired) are dropped.
# - Same ranger settings for both (500 trees, tuned mtry and min_n), so the
#   only difference is the split by group.
# - R² computed on the pooled out-of-fold predictions, per group and
#   overall, plus the spread of the per-fold R² to judge if a gap is real.

d[, row := .I]  # d is the full prepared learn set from the Data section

# Folds stratified on group x target decile.
d[, dec := cut(target, quantile(target, 0:10 / 10), include.lowest = TRUE),
  by = group]
d[, fold := sample(rep_len(seq_len(k), .N)), by = .(group, dec)]
d[, dec := NULL]

# Tuned settings from the Tuning section; mtry capped at the number of
# predictors (per-group tables have fewer columns).
fit_rf <- function(train) {
  ranger(target ~ ., data = train, num.trees = 500,
         mtry = min(best$mtry, ncol(train) - 1), min.node.size = best$min_n,
         respect.unordered.factors = "order",
         num.threads = threads, seed = 27)
}
# Everything but the bookkeeping columns (row, fold, out-of-fold predictions).
predictors <- function(x) setdiff(names(x), c("row", "fold", "pred_global",
                                              "pred_group", "pred_hybrid"))

# Model for one group: trained on that group only, without the columns
# that are constant inside it (e.g. every job column for the retired).
fit_group <- function(tr, g) {
  tg <- droplevels(tr[group == g])
  keep <- predictors(tg)
  keep <- keep[sapply(tg[, ..keep], function(x) length(unique(x)) > 1) |
                 keep == "target"]
  list(model = fit_rf(tg[, ..keep]), data = tg[, ..keep])
}
# Categories never seen in the training data would break predict(): map
# them to the most frequent training level.
align_levels <- function(new, ref) {
  new <- copy(new)
  for (v in intersect(names(ref)[sapply(ref, is.factor)], names(new))) {
    x <- as.character(new[[v]])
    x[!x %in% levels(ref[[v]])] <- names(which.max(table(ref[[v]])))
    set(new, j = v, value = factor(x, levels = levels(ref[[v]])))
  }
  new
}
predict_group <- function(gm, new) {
  predict(gm$model, align_levels(new, gm$data))$predictions
}

d[, `:=`(pred_global = NA_real_, pred_group = NA_real_)]
groups <- levels(d$group)

for (f in seq_len(k)) {
  cat("Fold", f, "\n")
  tr <- d[fold != f]; te <- d[fold == f]

  m <- fit_rf(tr[, predictors(tr), with = FALSE])
  d[te$row, pred_global := predict(m, te)$predictions]

  for (g in groups) {
    eg <- te[group == g]
    d[eg$row, pred_group := predict_group(fit_group(tr, g), eg)]
  }
}

long <- melt(d[, .(group = as.character(group), fold, target,
                   global = pred_global, per_group = pred_group)],
             measure.vars = c("global", "per_group"),
             variable.name = "approach", value.name = "pred")

by_fold <- rbind(
  long[, .(r2 = r2(target, pred)), by = .(approach, group, fold)],
  long[, .(group = "all", r2 = r2(target, pred)), by = .(approach, fold)]
)
fwrite(by_fold, file.path(out, "rf_group_cv_by_fold.csv"))

pooled <- rbind(
  long[, .(n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2))), by = .(approach, group)],
  long[, .(group = "all", n = .N, r2 = r2(target, pred),
           rmse = sqrt(mean((target - pred)^2))), by = approach]
)
spread <- by_fold[, .(r2_fold_sd = sd(r2)), by = .(approach, group)]
pooled <- merge(pooled, spread, by = c("approach", "group"))

# Per-fold difference (per group minus global): a gap is only convincing if
# it has the same sign in (almost) every fold.
diff <- dcast(by_fold, group + fold ~ approach, value.var = "r2")
diff <- diff[, .(mean_gain = mean(per_group - global),
                 folds_better = sum(per_group > global)), by = group]

comparison <- merge(dcast(pooled, group ~ approach,
                          value.var = c("n", "r2", "r2_fold_sd")),
                    diff, by = "group")
comparison[, n_per_group := NULL]
setnames(comparison, "n_global", "n")
fwrite(comparison, file.path(out, "rf_group_comparison.csv"))
print(comparison, digits = 3)

# ---- Hybrid model: global for everyone, own model for employees -----------
# Its cross-validated performance comes for free from the out-of-fold
# predictions above. This is the estimate of R² on new data (slightly
# optimistic: mtry and min_n were chosen on part of the same data).
d[, pred_hybrid := fifelse(group == "employee", pred_group, pred_global)]
hyb_fold <- rbind(
  d[, .(group = "all", r2 = r2(target, pred_hybrid),
        rmse = sqrt(mean((target - pred_hybrid)^2)),
        mae = mean(abs(target - pred_hybrid))), by = fold],
  d[, .(r2 = r2(target, pred_hybrid),
        rmse = sqrt(mean((target - pred_hybrid)^2)),
        mae = mean(abs(target - pred_hybrid))), by = .(group, fold)]
)
hybrid <- hyb_fold[, .(r2 = mean(r2), r2_sd = sd(r2), rmse = mean(rmse),
                       rmse_sd = sd(rmse), mae = mean(mae), mae_sd = sd(mae)),
                   by = group]
fwrite(hybrid, file.path(out, "rf_hybrid_cv.csv"))
saveRDS(d[, .(row, group, fold, target, pred_hybrid)],
        file.path(out, "rf_hybrid_oof.rds"))
print(hybrid, digits = 3)

# Final hybrid fit on the whole learn set, predictions on the test set.
test_raw <- readRDS("outputs/features/test_features.rds")
test <- rf_prep(test_raw)
glob <- fit_rf(d[, predictors(d), with = FALSE])
emp <- fit_group(d, "employee")
test[, target := predict(glob, align_levels(test, d))$predictions]
is_emp <- test$group == "employee"
test[is_emp, target := predict_group(emp, test[is_emp])]
fwrite(data.table(person_id = test_raw$person_id, target = round(test$target, 2)),
       file.path(out, "predictions.csv"))
writeLines(sprintf(paste("Expected R² of the final model on new data: %.3f",
                         "(5-fold cross-validation on the learn set, sd %.3f)"),
                   hybrid[group == "all", r2], hybrid[group == "all", r2_sd]),
           file.path(out, "estimate.txt"))

cat("Written to", out, "\n")
