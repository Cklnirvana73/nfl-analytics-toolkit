################################################################################
# File: stats_posts/scripts/create_stats_post52_visuals.R
# Statistics Series, Post 52 (Adjusted R-squared)
#
# Purpose: one season of 32 teams, 0 to 10 random columns added to the team
# rule. Gold: plain R-squared climbs 0.893 to 0.930. Navy: adjusted R-squared
# stays at 0.886. Averages over 2,000 tries per season, 2021 to 2025.
# The random columns are a built test, not football data.
#
# Reads : stats_posts/output/data/stats_post52_noise.csv
#         (written by stats_posts/scripts/stats_post52_pull.R)
# Writes: stats_posts/output/plots/stats_post52_adjusted_r2.png
#         stats_posts/output/plots/stats_post52_adjusted_r2.svg
#         1200 x 800 px: drawn 4 in x 2.67 in at 300 DPI (series standard)
# Run   : from the toolkit root, after stats_post52_pull.R,
#         Rscript stats_posts/scripts/create_stats_post52_visuals.R
################################################################################

suppressPackageStartupMessages(library(ggplot2))

# ---- CONFIGURATION -----------------------------------------------------------
IN_FILE   <- here::here("stats_posts", "output", "data", "stats_post52_noise.csv")
OUT_DIR   <- here::here("stats_posts", "output", "plots")
OUT_PNG   <- file.path(OUT_DIR, "stats_post52_adjusted_r2.png")
OUT_SVG   <- file.path(OUT_DIR, "stats_post52_adjusted_r2.svg")
WIDTH_IN  <- 4
HEIGHT_IN <- 8 / 3
DPI       <- 300

NAVY <- "#0072B2"   # adjusted R-squared
GOLD <- "#E69F00"   # plain R-squared (neither value is wrong)

# Values hardcoded from the 2026-12-10 console (stats_post52_pull.R, Section 4,
# "One season, 32 teams"), 4 decimals as printed. Gated against the CSV below.
K      <- 0:10
R2_32  <- c(0.8934, 0.8971, 0.9009, 0.9045, 0.9082, 0.9118, 0.9155, 0.9192, 0.9229, 0.9266, 0.9302)
ADJ_32 <- c(0.8861, 0.8861, 0.8862, 0.8862, 0.8861, 0.8860, 0.8861, 0.8861, 0.8862, 0.8862, 0.8861)

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg)
  cat("  [PASS]", msg, "\n")
}

# ---- LOAD AND ASSERT ---------------------------------------------------------
cat("\n================ LOAD AND ASSERT ================\n")
gate(file.exists(IN_FILE), "stats_post52_noise.csv exists (run stats_post52_pull.R first)")
d <- utils::read.csv(IN_FILE, stringsAsFactors = FALSE)
gate(all(c("sample", "n", "k_noise", "mean_r2", "mean_adj") %in% names(d)),
     "CSV has sample, n, k_noise, mean_r2, mean_adj")
s32 <- d[grepl("^season", d$sample), ]
gate(length(unique(s32$sample)) == 5L && all(s32$n == 32), "five seasons, 32 teams each")
gate(all(sort(unique(s32$k_noise)) == K), "k_noise runs 0 to 10")
pooled <- stats::aggregate(cbind(mean_r2, mean_adj) ~ k_noise, data = s32, FUN = mean)
pooled <- pooled[order(pooled$k_noise), ]
gate(max(abs(pooled$mean_r2 - R2_32)) < 6e-5, "hardcoded R-squared matches CSV (4 dp)")
gate(max(abs(pooled$mean_adj - ADJ_32)) < 6e-5, "hardcoded adjusted R-squared matches CSV (4 dp)")

# Post claims, checked in code before drawing
gate(round(R2_32[1], 3) == 0.893 && round(R2_32[11], 3) == 0.930, "R-squared 0.893 to 0.930 (post)")
gate(all(round(ADJ_32, 3) == 0.886), "adjusted R-squared 0.886 at every k (post)")
gate(round(1 - R2_32[11], 3) == 0.070 && round(1 - R2_32[1], 3) == 0.107, "leftovers 0.070 and 0.107 (post)")
gate(round((1 - R2_32[11]) * 31 / 19, 3) == 0.114 && round((1 - R2_32[1]) * 31 / 29, 3) == 0.114,
     "both stretched leftovers 0.114 (post)")

plot_df <- rbind(
  data.frame(k = K, value = R2_32,  series = "R-squared"),
  data.frame(k = K, value = ADJ_32, series = "Adjusted R-squared")
)
plot_df$series <- factor(plot_df$series, levels = c("R-squared", "Adjusted R-squared"))
Y_LIM <- c(0.875, 0.940)
gate(all(plot_df$value > Y_LIM[1] & plot_df$value < Y_LIM[2]), "every point inside the y-axis limits")
gate(nrow(plot_df) == 22L, "plot data has 22 rows (11 per line)")

ends <- data.frame(
  k      = c(10.4, 10.4),
  value  = c(R2_32[11], ADJ_32[11]),
  label  = c(sprintf("R-squared\n%.3f", R2_32[11]), sprintf("Adjusted\n%.3f", ADJ_32[11])),
  colour = c(GOLD, NAVY)
)
starts <- data.frame(
  k     = c(0, 0),
  value = c(R2_32[1] + 0.0035, ADJ_32[1] - 0.0040),
  label = c(sprintf("%.3f", R2_32[1]), sprintf("%.3f", ADJ_32[1])),
  colour = c(GOLD, NAVY)
)
# Start labels sit above the gold point and below the navy point; the 0.0073 gap
# between the two lines at k = 0 is wider than either offset.
gate(starts$value[1] > R2_32[1] && starts$value[2] < ADJ_32[1], "start labels clear their own lines")

# ---- PLOT --------------------------------------------------------------------
p <- ggplot(plot_df, aes(x = k, y = value, colour = series)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 1.1) +
  geom_text(data = ends, aes(x = k, y = value, label = label), inherit.aes = FALSE,
            colour = ends$colour, hjust = 0, vjust = 0.5, size = 6 / .pt,
            lineheight = 0.9, fontface = "bold") +
  geom_text(data = starts, aes(x = k, y = value, label = label), inherit.aes = FALSE,
            colour = starts$colour, hjust = 0.5, size = 6 / .pt) +
  scale_colour_manual(values = c("R-squared" = GOLD, "Adjusted R-squared" = NAVY), guide = "none") +
  coord_cartesian(xlim = c(-0.3, 12.6), ylim = Y_LIM, clip = "off") +
  scale_x_continuous(breaks = c(0, 2, 4, 6, 8, 10)) +
  scale_y_continuous(breaks = c(0.88, 0.90, 0.92, 0.94)) +
  labs(
    title = "Random columns raised R-squared; adjusted held",
    subtitle = "One season of 32 teams, team rule plus 0 to 10 random columns",
    x = "Random columns added",
    y = "Score",
    caption = paste0("Average of 2,000 tries per season, 2021 to 2025. Random columns are a\n",
                     "built test (rnorm, seed 53), not football data.")
  ) +
  theme_minimal(base_size = 7) +
  theme(
    plot.title = element_text(face = "bold", size = 8.5, hjust = 0),
    plot.subtitle = element_text(size = 6.5, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 5.5, colour = "grey40", hjust = 0),
    axis.title = element_text(size = 6.5, colour = "grey30"),
    axis.text = element_text(size = 6, colour = "grey40"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(5.5, 8, 5.5, 5.5)
  )

# ---- WRITE -------------------------------------------------------------------
cat("\n================ WRITE ================\n")
if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)
ggsave(OUT_PNG, plot = p, width = WIDTH_IN, height = HEIGHT_IN, dpi = DPI, bg = "white")
gate(file.exists(OUT_PNG), "PNG written")

svg_ok <- tryCatch({
  grDevices::svg(OUT_SVG, width = WIDTH_IN, height = HEIGHT_IN)
  print(p)
  grDevices::dev.off()
  TRUE
}, error = function(e) {
  if (grDevices::dev.cur() > 1) grDevices::dev.off()
  cat("  SVG not written:", conditionMessage(e), "\n")
  FALSE
})
if (svg_ok) gate(file.exists(OUT_SVG), "SVG written")

cat("  Wrote:\n   ", OUT_PNG, "\n   ", if (svg_ok) OUT_SVG else "(SVG skipped)", "\n")
cat("  Size: 1200 x 800 px (4 in x 2.67 in at 300 DPI)\n")
cat("\nALL GATES PASSED\n")
