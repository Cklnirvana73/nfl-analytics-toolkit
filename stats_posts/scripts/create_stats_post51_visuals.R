################################################################################
# File: stats_posts/scripts/create_stats_post51_visuals.R
# Statistics Series, Post 51 (R-squared)
#
# Purpose: one picture of why R-squared fell. Typical miss (square root of the
# average squared miss) for the two ways of guessing, in two groups of
# team-seasons. The rule's miss (navy) stays about 2 points per game; the
# average guess's miss (gold) drops from 5.99 to 2.72 when only the middle 80
# predictions are kept, so R-squared falls from 0.89 to 0.43.
#
# Reads : stats_posts/output/data/stats_post51_subsets.csv
#         stats_posts/output/data/stats_post51_summary.csv
#         (written by stats_posts/scripts/stats_post51_pull.R)
# Writes: stats_posts/output/plots/stats_post51_r_squared_typical_miss.png
#         stats_posts/output/plots/stats_post51_r_squared_typical_miss.svg
#         1200 x 800 px: drawn 4 in x 2.67 in at 300 DPI (series standard)
# Run   : from the toolkit root, after stats_post51_pull.R,
#         Rscript stats_posts/scripts/create_stats_post51_visuals.R
################################################################################

suppressPackageStartupMessages(library(ggplot2))

# ---- CONFIGURATION -----------------------------------------------------------
IN_SUB   <- here::here("stats_posts", "output", "data", "stats_post51_subsets.csv")
IN_SUM   <- here::here("stats_posts", "output", "data", "stats_post51_summary.csv")
OUT_DIR  <- here::here("stats_posts", "output", "plots")
OUT_PNG  <- file.path(OUT_DIR, "stats_post51_r_squared_typical_miss.png")
OUT_SVG  <- file.path(OUT_DIR, "stats_post51_r_squared_typical_miss.svg")
WIDTH_IN <- 4
HEIGHT_IN <- 8 / 3
DPI      <- 300

NAVY <- "#0072B2"   # the rule's misses (real values)
GOLD <- "#E69F00"   # the average guess (a baseline, not a wrong value)

GROUP_ALL <- "All 160 team-seasons"
GROUP_MID <- "Middle 80 by prediction"
WAY_AVG   <- "Guess the group's average"
WAY_RULE  <- "The rule's prediction"

# Values from the 2026-12-07 console (stats_post51_pull.R, Sections 1 and 4).
# Hardcoded so the picture cannot drift from the post; the CSVs are only checked.
RULE_ALL <- 2.008195    # sqrt(RSS/n), all 160
AVG_ALL  <- 5.988538    # sqrt(TSS/n), all 160
R2_ALL   <- 0.8875472
RULE_MID <- 2.064964    # full 160-row line scored on the middle 80
R2_MID   <- 0.4252107
AVG_MID  <- RULE_MID / sqrt(1 - R2_MID)   # 2.7237: sqrt(TSS/n) of the middle 80

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg)
  cat("  [PASS]", msg, "\n")
}

# ---- LOAD AND ASSERT ---------------------------------------------------------
cat("\n================ LOAD AND ASSERT ================\n")
gate(file.exists(IN_SUB) && file.exists(IN_SUM), "stats_post51 CSVs exist (run stats_post51_pull.R first)")
sub <- utils::read.csv(IN_SUB, stringsAsFactors = FALSE)
smm <- utils::read.csv(IN_SUM, stringsAsFactors = FALSE)
gate(all(c("fit", "subset", "n", "fullline_r2", "fullline_rms", "x_min", "x_max") %in% names(sub)),
     "subsets CSV has the needed columns")
gate(all(c("fit", "metric", "value") %in% names(smm)), "summary CSV has fit, metric, value")

mid <- sub[sub$fit == "T" & sub$subset == "middle 50% of fitted", ]
gate(nrow(mid) == 1L && mid$n == 80L, "one middle-50% row with n = 80")
getv <- function(m) smm$value[smm$fit == "T" & smm$metric == m]

# Post claims, checked in code before drawing
gate(abs(getv("rms_line") - RULE_ALL) < 5e-6, "rule typical miss, all 160: 2.01 (post)")
gate(abs(getv("rms_mean") - AVG_ALL) < 5e-6, "average-guess typical miss, all 160: 5.99 (post)")
gate(abs(getv("r2") - R2_ALL) < 5e-7, "R-squared, all 160: 0.89 (post)")
gate(abs(mid$fullline_rms - RULE_MID) < 5e-6, "rule typical miss, middle 80: 2.06 (post)")
gate(abs(mid$fullline_r2 - R2_MID) < 5e-7, "R-squared, middle 80: 0.43 (post)")
gate(abs(AVG_MID - 2.7237) < 5e-4, "average-guess typical miss, middle 80: 2.72 (post)")
gate(abs(1 - (RULE_ALL / AVG_ALL)^2 - R2_ALL) < 1e-6, "R2 = 1 - (rule miss / average miss)^2, all 160")
gate(abs(1 - (RULE_MID / AVG_MID)^2 - R2_MID) < 1e-9, "R2 = 1 - (rule miss / average miss)^2, middle 80")
gate(round(mid$x_min, 1) == -4.0 && round(mid$x_max, 1) == 3.7, "middle 80 predicted -4.0 to +3.7 (post)")
gate(abs(getv("rss") - 645.2558) < 1e-3 && abs(getv("tss") - 5738.014) < 1e-2, "RSS 645 and TSS 5,738 (post)")

d <- data.frame(
  group = factor(rep(c(GROUP_ALL, GROUP_MID), each = 2), levels = c(GROUP_ALL, GROUP_MID)),
  way   = factor(rep(c(WAY_AVG, WAY_RULE), 2), levels = c(WAY_AVG, WAY_RULE)),
  miss  = c(AVG_ALL, RULE_ALL, AVG_MID, RULE_MID)
)
d$label <- sprintf("%.2f", d$miss)
r2_lab <- data.frame(
  group = factor(c(GROUP_ALL, GROUP_MID), levels = c(GROUP_ALL, GROUP_MID)),
  label = sprintf("R\u00b2 = %.2f", c(R2_ALL, R2_MID))
)
Y_TOP <- 8
gate(max(d$miss) + 1.6 < Y_TOP, "value labels and the R2 line fit under the y limit")
gate(nrow(d) == 4L && !anyNA(d$miss), "plot data has 4 bars, no missing values")

# ---- PLOT --------------------------------------------------------------------
dodge <- position_dodge(width = 0.75)
p <- ggplot(d, aes(x = group, y = miss, fill = way)) +
  geom_col(position = dodge, width = 0.7) +
  geom_text(aes(label = label), position = dodge, vjust = -0.4,
            size = 6.5 / .pt, colour = "grey15") +
  geom_text(data = r2_lab, aes(x = group, y = 7.4, label = label), inherit.aes = FALSE,
            fontface = "bold", size = 8 / .pt, colour = "grey10") +
  scale_fill_manual(values = c(GOLD, NAVY), breaks = c(WAY_AVG, WAY_RULE), name = NULL) +
  scale_y_continuous(breaks = c(0, 2, 4, 6), expand = expansion(mult = c(0, 0))) +
  coord_cartesian(ylim = c(0, Y_TOP)) +
  labs(
    title = "Same rule, same miss, lower R\u00b2",
    subtitle = "Typical miss, points per game (square root of the average squared miss)",
    x = NULL,
    y = "Typical miss",
    caption = paste0("NFL team-seasons 2021 to 2025, margin from offensive and defensive EPA/play.\n",
                     "R\u00b2 (R-squared) = 1 - (rule miss \u00f7 average-guess miss)\u00b2")
  ) +
  theme_minimal(base_size = 7) +
  theme(
    plot.title = element_text(face = "bold", size = 8.5, hjust = 0),
    plot.subtitle = element_text(size = 6.5, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 5.5, colour = "grey40", hjust = 0),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 6.5),
    legend.key.size = unit(7, "pt"),
    legend.margin = margin(0, 0, 0, 0),
    axis.title.y = element_text(size = 6.5, colour = "grey30"),
    axis.text.x = element_text(size = 7, colour = "grey15"),
    axis.text.y = element_text(size = 6, colour = "grey40"),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    plot.margin = margin(5.5, 5.5, 5.5, 5.5)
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
