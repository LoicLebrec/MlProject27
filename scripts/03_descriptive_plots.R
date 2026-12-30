# Descriptive plots of the learn set. Saves PNGs in outputs/figures/.
# Run from the repo root: Rscript scripts/03_descriptive_plots.R

source("scripts/00_load_data.R")
suppressPackageStartupMessages({
  library(ggplot2)
  library(scales)
})
out <- "outputs/figures"
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# ---- Look & feel -----------------------------------------------------------
col_1   <- "#257de0"  # blue
col_2   <- "#f47230"  # orange
ink     <- "#191919"
ink_2   <- "#666666"
seq_pal <- c("#cce3fd", "#84b9f3", "#338ced", "#2370cd", "#1757ac", "#0e3d7e")

theme_set(
  theme_minimal(base_size = 11) +
    theme(text = element_text(colour = ink),
          axis.text = element_text(colour = ink_2),
          plot.title = element_text(face = "bold", size = 13),
          plot.subtitle = element_text(colour = ink_2, margin = margin(b = 8)),
          plot.title.position = "plot",
          panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#e8e8e8", linewidth = 0.3),
          legend.position = "top",
          legend.justification = "left",
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin = margin(12, 16, 10, 12)))

save <- function(p, name, w = 8, h = 5) {
  ggsave(file.path(out, name), p, width = w, height = h, dpi = 150)
  cat("saved", name, "\n")
}

m <- learn$main

# ---- 1. Target: how many people have each value ---------------------------
cap <- quantile(m$target, 0.99)
p <- ggplot(m[target <= cap], aes(target)) +
  geom_histogram(binwidth = 2, fill = col_1, colour = "white", linewidth = 0.2) +
  geom_vline(xintercept = median(m$target), colour = ink, linewidth = 0.4) +
  annotate("text", x = median(m$target), y = Inf, vjust = 1.5, hjust = -0.08,
           label = paste("half of observed individuals below", round(median(m$target))),
           size = 3.2) +
  scale_y_continuous(labels = comma) +
  labs(title = "Target: the value we must predict",
       subtitle = sprintf("Most observations between %d and %d. A few go up to %d (top 1%% not shown).",
                          round(quantile(m$target, .1)), round(quantile(m$target, .9)),
                          round(max(m$target))),
       x = "Target", y = "Number of individuals")
save(p, "1_target.png")

# ---- 2. Age pyramid --------------------------------------------------------
pyr <- m[, .N, by = .(age_band = pmin(floor(age / 5) * 5, 90), sex)]
pyr[, N_signed := ifelse(sex == "Male", -N, N)]
pyr[, sex := factor(sex, levels = c("Male", "Female"))]
p <- ggplot(pyr, aes(N_signed, factor(age_band), fill = sex)) +
  geom_col(width = 0.85) +
  scale_fill_manual(values = c(Male = col_1, Female = col_2)) +
  scale_x_continuous(labels = function(x) comma(abs(x))) +
  scale_y_discrete(labels = function(x) ifelse(x == "90", "90+",
                                               paste0(x, "-", as.integer(x) + 4))) +
  labs(title = "Who is in the data: age by sex",
       subtitle = sprintf("%s individuals, %s%% female", comma(nrow(m)),
                          round(100 * mean(m$sex == "Female"))),
       x = "Number of individuals", y = "Age", fill = NULL)
save(p, "2_age_pyramid.png", w = 7, h = 6)

# ---- 3. Map ----------------------------------------------------------------
loc <- fread(file.path(data_dir, "city_loc.csv"), colClasses = c(insee_code = "character"))
g <- merge(m[, .(n = .N, med = median(target)), by = insee_code], loc, by = "insee_code")
g <- g[longitude > -5.5 & longitude < 10 & latitude > 41 & latitude < 51.5]  # mainland
p <- ggplot(g[order(n)], aes(longitude, latitude, colour = med, size = n)) +
  geom_point(alpha = 0.85, stroke = 0) +
  scale_colour_gradientn(colours = seq_pal, limits = quantile(g$med, c(.05, .95)),
                         oob = squish, name = "Median\ntarget") +
  scale_size_area(max_size = 6, name = "Individuals") +
  coord_quickmap() +
  labs(title = "Where people live, coloured by median target",
       subtitle = "One dot per city (mainland France). Colour clipped to 5th-95th percentile.",
       x = NULL, y = NULL) +
  theme(legend.position = "right", axis.text = element_blank(),
        panel.grid.major = element_blank())
save(p, "3_map_median_target.png", w = 7.5, h = 7)
