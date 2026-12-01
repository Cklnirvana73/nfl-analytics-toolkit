################################################################################
# File: stats_posts/scripts/create_stats_post49_visuals.R
# Statistics Series, Post 49 (The Q-Q Plot)
#
# Purpose: the receiver Q-Q plot before and after the funnel adjustment, side by
# side. Left: every standardized residual on one yardstick (3 beyond +/-3).
# Right: each miss measured against its own fifth of predictions (1 beyond +/-3).
#
# Reads : stats_posts/output/data/stats_post49_qq_rows.csv
#         (written by stats_posts/scripts/stats_post49_pull.R)
# Writes: stats_posts/output/plots/stats_post49_qq_before_after.png
#         stats_posts/output/plots/stats_post49_qq_before_after.svg
#         1200 x 800 px: drawn 4 in x 2.67 in at 300 DPI (series standard)
# Run   : from the toolkit root, after stats_post49_pull.R,
#         Rscript stats_posts/scripts/create_stats_post49_visuals.R
################################################################################

suppressPackageStartupMessages(library(ggplot2))

# ---- CONFIGURATION -----------------------------------------------------------
IN_FILE  <- here::here("stats_posts", "output", "data", "stats_post49_qq_rows.csv")
OUT_DIR  <- here::here("stats_posts", "output", "plots")
OUT_PNG  <- file.path(OUT_DIR, "stats_post49_qq_before_after.png")
OUT_SVG  <- file.path(OUT_DIR, "stats_post49_qq_before_after.svg")
WIDTH_IN <- 4
HEIGHT_IN <- 8 / 3
DPI      <- 300

NAVY <- "#0072B2"   # real values
GOLD <- "#E69F00"   # misses beyond +/-3 (neither compared value is wrong)
GREY <- "grey45"

PANEL_LEFT  <- "One yardstick for all"
PANEL_RIGHT <- "Against similar predictions"

# Values from the 2026-11-30 consoles (stats_post48_pull.R, stats_post49_pull.R)
N_W          <- 133L
BEYOND3_STD  <- 3L
BEYOND3_ADJ  <- 1L
MAX_STD      <- 3.636668
MAX_ADJ      <- 3.89742
IDEAL_TOP    <- 2.672948
EXPECTED_B3  <- 0.3590729

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg)
  cat("  [PASS]", msg, "\n")
}

# ---- LOAD AND ASSERT ---------------------------------------------------------
cat("\n================ LOAD AND ASSERT ================\n")
gate(file.exists(IN_FILE), "stats_post49_qq_rows.csv exists (run stats_post49_pull.R first)")
d <- utils::read.csv(IN_FILE, stringsAsFactors = FALSE)
gate(all(c("fit", "label", "r_std", "z_adj") %in% names(d)), "CSV has fit, label, r_std, z_adj")
w <- d[d$fit == "W", ]
gate(nrow(w) == N_W && !anyNA(w$r_std) && !anyNA(w$z_adj), "W: 133 rows, no missing residuals")

# Post claims, checked in code before drawing
gate(sum(abs(w$r_std) > 3) == BEYOND3_STD, "3 standardized residuals beyond +/-3 (post)")
gate(sum(abs(w$z_adj) > 3) == BEYOND3_ADJ, "1 spread-adjusted residual beyond +/-3 (post)")
gate(abs(max(abs(w$r_std)) - MAX_STD) < 5e-6, "largest |standardized residual| 3.64 (post)")
gate(abs(max(abs(w$z_adj)) - MAX_ADJ) < 5e-5, "largest |adjusted residual| 3.897 (console)")
gate(abs(stats::qnorm(stats::ppoints(N_W))[N_W] - IDEAL_TOP) < 1e-5, "ideal top position 2.67 (post)")
gate(abs(N_W * 2 * stats::pnorm(-3) - EXPECTED_B3) < 1e-6, "bell curve expects 0.36 beyond +/-3 (post)")

qq_frame <- function(v, panel) {
  o <- sort(v)
  data.frame(panel = panel,
             ideal = stats::qnorm(stats::ppoints(length(o))),
             real  = o,
             beyond = abs(o) > 3)
}
qq <- rbind(qq_frame(w$r_std, PANEL_LEFT), qq_frame(w$z_adj, PANEL_RIGHT))
qq$panel <- factor(qq$panel, levels = c(PANEL_LEFT, PANEL_RIGHT))

Y_LIM <- c(-4.2, 4.2)
gate(all(qq$real > Y_LIM[1] & qq$real < Y_LIM[2]), "every point inside the y-axis limits")
gate(nrow(qq) == 2L * N_W, "plot data has 266 rows (133 per panel)")

counts <- data.frame(
  panel = factor(c(PANEL_LEFT, PANEL_RIGHT), levels = c(PANEL_LEFT, PANEL_RIGHT)),
  label = c(sprintf("%d beyond \u00b13\nbell curve: %.2f", BEYOND3_STD, EXPECTED_B3),
            sprintf("%d beyond \u00b13\nbell curve: %.2f", BEYOND3_ADJ, EXPECTED_B3))
)
# Annotations sit in the empty upper-left of each panel: dots there would need a
# real miss above +3 at an ideal position below -0.9, and none exists.
gate(!any(qq$ideal < -0.8 & qq$real > 2.9), "annotation area (upper left) is empty in both panels")

# ---- PLOT --------------------------------------------------------------------
p <- ggplot(qq, aes(x = ideal, y = real)) +
  geom_hline(yintercept = c(-3, 3), linetype = "dashed", colour = "grey75", linewidth = 0.3) +
  geom_abline(slope = 1, intercept = 0, colour = GREY, linewidth = 0.4) +
  geom_point(data = qq[!qq$beyond, ], colour = NAVY, size = 0.7, alpha = 0.8) +
  geom_point(data = qq[qq$beyond, ], colour = GOLD, size = 1.4) +
  geom_text(data = counts, aes(x = -2.9, y = 3.95, label = label),
            hjust = 0, vjust = 1, size = 6 / .pt, lineheight = 0.95, colour = "grey15") +
  facet_wrap(~ panel, nrow = 1) +
  coord_cartesian(xlim = c(-3, 3), ylim = Y_LIM) +
  scale_x_continuous(breaks = c(-2, 0, 2)) +
  scale_y_continuous(breaks = c(-3, 0, 3)) +
  labs(
    title = "Most of the receiver tail was the funnel",
    subtitle = "Real misses vs ideal bell-curve positions, in typical misses",
    x = "Ideal position (bell-curve quantile)",
    y = "Real miss (typical misses)",
    caption = paste0("2025 WRs with 20+ targets (n = 133). Gold: beyond \u00b13 typical misses;\n",
                     "a bell curve expects 0.36 of 133. Dashed lines: \u00b13.")
  ) +
  theme_minimal(base_size = 7) +
  theme(
    plot.title = element_text(face = "bold", size = 8.5, hjust = 0),
    plot.subtitle = element_text(size = 6.5, colour = "grey30", hjust = 0),
    plot.caption = element_text(size = 5.5, colour = "grey40", hjust = 0),
    strip.text = element_text(face = "bold", size = 7),
    axis.title = element_text(size = 6.5, colour = "grey30"),
    axis.text = element_text(size = 6, colour = "grey40"),
    panel.grid.minor = element_blank(),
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
