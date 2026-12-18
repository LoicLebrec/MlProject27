# Descriptive statistics. Prints to console, saves 2 plots in outputs/.
# Run: Rscript scripts/01_descriptive_stats.R

source("scripts/00_load_data.R")
library(ggplot2)
dir.create("outputs", showWarnings = FALSE)

m <- learn$main
m[, activity := substr(label(activity_type, "activity_type"), 1, 45)]
m[, diploma := substr(label(highest_diploma, "highest_diploma"), 1, 45)]
m[, club := person_id %in% learn$club$person_id]

# 1. Size of each file
cat("\n== Rows per file ==\n")
print(data.table(file  = names(learn),
                 learn = sapply(learn, nrow),
                 test  = sapply(test, nrow)))

# 2. Missing values (columns with at least one NA)
cat("\n== Missing values (learn) ==\n")
for (f in names(learn)) {
  na <- colSums(is.na(learn[[f]]))
  if (any(na > 0)) {
    cat(f, ":\n")
    print(na[na > 0])
  }
}

# 3. Main variables
cat("\n== Age ==\n")
print(summary(m$age))

# 4. Target, overall and by group
cat("\n== Target ==\n")
print(summary(m$target))
for (v in c("sex", "activity", "diploma", "club")) {
  cat("\n-- Target by", v, "--\n")
  print(m[, .(n = .N, mean_target = round(mean(target), 1)), by = v][order(-n)])
}

# 5. Plots
p1 <- ggplot(m, aes(target)) +
  geom_histogram(bins = 60, fill = "#257de0") +
  theme_minimal() +
  labs(title = "Target distribution (learn)")
ggsave("outputs/target_hist.png", p1, width = 6, height = 4)

p2 <- ggplot(m, aes(reorder(activity, target, median), target)) +
  geom_boxplot(fill = "#257de0", alpha = 0.4) +
  coord_flip() +
  scale_x_discrete(labels = function(x) substr(x, 1, 40)) +
  theme_minimal() +
  labs(title = "Target by activity type (learn)", x = NULL)
ggsave("outputs/target_by_activity.png", p2, width = 8, height = 4)

cat("\nPlots saved in outputs/\n")
