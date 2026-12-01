################################################################################
# File: stats_posts/scripts/create_stats_post48_visuals.R  (v2: bar key in subtitle,
#   thinner bars, darker dots)
# Statistics Series Post 48, Concept 47 part 1: Residual diagnostics.
#
# Writes:
#   stats_posts/output/plots/stats_post48_residual_funnel.png  (1200 x 800)
#   stats_posts/output/plots/stats_post48_residual_funnel.svg  (if an SVG device works)
#
# One residual-vs-predicted panel per model, each in its own units:
#   left  = receivers (misses fan out), right = teams (misses hold one width).
# Navy dots are the actual misses. Gold bars span +/- 2 residual SDs (where most
# misses fall) inside each fifth of predictions, hardcoded from the verified
# stats_post48_pull.R console so the chart cannot drift from the post.
# The residuals CSV that pull wrote supplies the dots and is gated against the
# console before anything is drawn.
#
# Run from the nfl-analytics-toolkit project root, after stats_post48_pull.R:
#   source(here::here("stats_posts", "scripts", "create_stats_post48_visuals.R"))
################################################################################

if (!requireNamespace("here", quietly = TRUE)) stop("Package 'here' is required.", call. = FALSE)
suppressPackageStartupMessages(library(ggplot2))

# ---- CONFIGURATION -----------------------------------------------------------
F_RES       <- here::here("stats_posts", "output", "data", "stats_post48_residuals.csv")
OUTPUT_DIR  <- here::here("stats_posts", "output", "plots")
FILE_STEM   <- "stats_post48_residual_funnel"
PLOT_WIDTH  <- 4          # inches; 4 x 300 DPI = 1200 px
PLOT_HEIGHT <- 8 / 3      # inches; 2.667 x 300 DPI = 800 px
PLOT_DPI    <- 300
NAVY <- "#0072B2"; GOLD <- "#E69F00"; GRAY <- "gray45"
BASE_PT <- 5.5

# Verified console values (stats_post48_pull.R, Sections 0, 2, 3, 4)
N_W <- 133L; N_T <- 160L
MAXABS_RSTD_W <- 3.636668; MAXABS_RSTD_T <- 3.076396
SD_RATIO_W    <- 2.433871; SD_RATIO_T    <- 0.998158
FIFTHS <- data.frame(
  fit   = rep(c("W", "T"), each = 5),
  fifth = rep(1:5, 2),
  n     = c(28, 25, 27, 26, 27, 32, 32, 32, 32, 32),
  lo    = c(27.94, 57.81, 80.21, 123.15, 181.01, -15.4170, -5.1023, -0.9391, 1.8147, 4.6237),
  hi    = c(55.95, 76.48, 119.41, 177.28, 335.95, -5.1792, -0.9665, 1.6012, 4.5802, 12.7854),
  sd    = c(13.55, 15.40, 16.34, 21.53, 32.98, 1.907, 2.046, 1.782, 2.450, 1.903)
)

PANEL_W <- "Receivers: misses fan out"
PANEL_T <- "Teams: misses hold one width"
TITLE    <- "Same check, two shapes"
SUBTITLE <- paste0("Each dot is one miss (actual minus predicted), plotted against the prediction.\n",
                   "Gold bars: where most misses fall, within each fifth of predictions.")
CAPTION  <- paste0("Gold bars span 2 residual SDs above and below zero. Each panel in its own units.\n",
                   "Receivers: 2025 WRs, 20+ targets, full PPR. Teams: 2021 to 2025. Data: nflfastR.")

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg, call. = FALSE)
  cat("  [PASS] ", msg, "\n", sep = "")
}

# ---- PRE-BUILD ASSERTIONS ------------------------------------------------------
cat("\nPre-build assertions\n")
gate(file.exists(F_RES), "stats_post48_residuals.csv exists (run stats_post48_pull.R first)")
res <- utils::read.csv(F_RES, stringsAsFactors = FALSE)
need <- c("fit", "label", "fitted", "resid", "r_std", "fifth")
gate(all(need %in% names(res)), "CSV has fit, label, fitted, resid, r_std, fifth")
gate(!anyNA(res[, need]), "no missing values in chart columns")
gate(sum(res$fit == "W") == N_W && sum(res$fit == "T") == N_T, "133 receiver rows and 160 team rows")
gate(abs(max(abs(res$r_std[res$fit == "W"])) - MAXABS_RSTD_W) < 5e-6, "receiver max |std resid| matches console (3.636668)")
gate(abs(max(abs(res$r_std[res$fit == "T"])) - MAXABS_RSTD_T) < 5e-6, "team max |std resid| matches console (3.076396)")

for (f in c("W", "T")) {
  d  <- res[res$fit == f, ]
  sd_now <- as.vector(tapply(d$resid, d$fifth, stats::sd))
  n_now  <- as.vector(table(factor(d$fifth, levels = 1:5)))
  ref <- FIFTHS[FIFTHS$fit == f, ]
  gate(all(n_now == ref$n), sprintf("%s fifth sizes match console", f))
  gate(all(abs(sd_now - ref$sd) / ref$sd < 5e-3), sprintf("%s fifth residual SDs match console (4 sig. fig.)", f))
  gate(all(abs(as.vector(tapply(d$fitted, d$fifth, min)) - ref$lo) < 5e-3 * pmax(1, abs(ref$lo))),
       sprintf("%s fifth lower edges match console", f))
}
gate(abs(FIFTHS$sd[5] / FIFTHS$sd[1] - SD_RATIO_W) < 2e-3, "receiver top/bottom spread ratio reads 2.4 (post hook)")
gate(abs(FIFTHS$sd[10] / FIFTHS$sd[6] - SD_RATIO_T) < 2e-3, "team top/bottom spread ratio reads 1.0 (post hook)")

# ---- PLOT DATA -------------------------------------------------------------------
res$panel <- factor(ifelse(res$fit == "W", PANEL_W, PANEL_T), levels = c(PANEL_W, PANEL_T))
bars <- FIFTHS
bars$panel <- factor(ifelse(bars$fit == "W", PANEL_W, PANEL_T), levels = c(PANEL_W, PANEL_T))
bars$x <- (bars$lo + bars$hi) / 2
bars$ymin <- -2 * bars$sd
bars$ymax <-  2 * bars$sd
xlab_df <- data.frame(panel = factor(c(PANEL_W, PANEL_T), levels = c(PANEL_W, PANEL_T)))

# ---- BUILD ---------------------------------------------------------------------
p <- ggplot(res, aes(x = fitted, y = resid)) +
  geom_hline(yintercept = 0, color = GRAY, linewidth = 0.3) +
  geom_point(color = NAVY, alpha = 0.8, size = 0.8, stroke = 0) +
  geom_errorbar(data = bars, aes(x = x, ymin = ymin, ymax = ymax), inherit.aes = FALSE,
                color = GOLD, linewidth = 0.35, width = 0) +
  facet_wrap(~ panel, scales = "free") +
  labs(title = TITLE, subtitle = SUBTITLE, caption = CAPTION,
       x = "Predicted (receivers: fantasy points; teams: points per game)",
       y = "Miss") +
  theme_minimal(base_size = BASE_PT) +
  theme(plot.title = element_text(face = "bold", size = BASE_PT + 2, hjust = 0),
        plot.subtitle = element_text(color = "gray30", hjust = 0),
        plot.caption = element_text(color = "gray45", size = BASE_PT - 1, hjust = 0),
        strip.text = element_text(face = "bold", size = BASE_PT + 0.5, hjust = 0),
        panel.grid.minor = element_blank(),
        panel.spacing.x = unit(8, "pt"),
        plot.margin = margin(6, 8, 6, 6))

stopifnot(nrow(layer_data(p, 2)) == N_W + N_T, nrow(layer_data(p, 3)) == 10L)

# ---- SAVE ------------------------------------------------------------------------
if (!dir.exists(OUTPUT_DIR)) dir.create(OUTPUT_DIR, recursive = TRUE)
f_png <- file.path(OUTPUT_DIR, paste0(FILE_STEM, ".png"))
ggsave(f_png, p, width = PLOT_WIDTH, height = PLOT_HEIGHT, dpi = PLOT_DPI, bg = "white")
gate(file.exists(f_png), "PNG written")

f_svg <- file.path(OUTPUT_DIR, paste0(FILE_STEM, ".svg"))
svg_ok <- tryCatch({
  if (requireNamespace("svglite", quietly = TRUE)) {
    ggsave(f_svg, p, width = PLOT_WIDTH, height = PLOT_HEIGHT, bg = "white")
  } else {
    ggsave(f_svg, p, width = PLOT_WIDTH, height = PLOT_HEIGHT, device = grDevices::svg, bg = "white")
  }
  file.exists(f_svg)
}, error = function(e) { cat("  SVG not written:", conditionMessage(e), "\n"); FALSE })
cat("  SVG written:", svg_ok, "\n")

# ---- CONSOLE SUMMARY ---------------------------------------------------------------
cat("\nSummary\n")
cat("  PNG:", f_png, "\n")
if (svg_ok) cat("  SVG:", f_svg, "\n")
cat(sprintf("  Receiver gold bars (+/- 2 SD): %.1f in the bottom fifth to %.1f in the top fifth\n",
            2 * FIFTHS$sd[1], 2 * FIFTHS$sd[5]))
cat(sprintf("  Team gold bars (+/- 2 SD): %.2f to %.2f across fifths\n",
            min(2 * FIFTHS$sd[6:10]), max(2 * FIFTHS$sd[6:10])))
cat("\nALL GATES PASSED\n")
