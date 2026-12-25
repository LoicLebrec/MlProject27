# Simple random forest on the feature table, then an association matrix of
# its most important variables.
# Needs outputs/features/learn_features.rds (scripts/04_build_features.R).
# Run from the repo root: Rscript scripts/05_random_forest.R
#
# Method
#   1. Split learn 80/20 (stratified on the target). The 20% is only used to
#      score the model.
#   2. One ranger forest, default settings, fit on the 80%.
#   3. R² on the 20%, overall and per group; out-of-bag R² as a check.
#   4. Permutation importance, then the association matrix of the top
#      variables (plus the target), computed on the whole learn set.
#
# Output: outputs/models/rf_{metrics.csv,importance.csv,importance.png,
#         association.csv,association.png}

suppressPackageStartupMessages({
  library(data.table)
  library(ranger)
  library(ggplot2)
})
out <- "outputs/models"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
set.seed(27)
n_top <- 15   # variables kept in the association matrix

# ---- Data ------------------------------------------------------------------
source("scripts/05_rf_prep.R")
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
             num.threads = max(1, parallel::detectCores() - 1), seed = 27)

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

k <- length(vars)
m <- matrix(1, k, k, dimnames = list(vars, vars))
for (i in seq_len(k - 1)) for (j in (i + 1):k) {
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

cat("Written to", out, "\n")
