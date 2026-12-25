# Shared preprocessing for the random forest scripts (05_random_forest.R,
# 05b_rf_per_group.R). Sourced, not run on its own.
#
# rf_prep(raw) returns a copy of the feature table ready for ranger:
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
