################################################################################
# File: stats_posts/scripts/create_stats_post50_visuals.R
# Statistics Series, Post 50 (Leverage and Influence)
#
# Purpose: residuals vs leverage for both fits, side by side. Each dot is one
# receiver (2025, 20+ targets, n = 133) or one team-season (2021-2025, n = 160).
# Leverage across, standardized miss up. The dashed curve in each panel joins
# every spot with the same Cook's distance as that panel's most influential
# row (gold). Points outside the curve would have more influence, points
# inside less. The team panel shows the biggest miss sitting inside the Jets'
# curve: a smaller miss with more leverage outweighed it.
#
# Reads (inputs verified in stats_post48_pull.R Section 0, run 2026-12-03):
#   stats_posts/output/data/stats_post47_receivers.csv
#   stats_posts/output/data/stats_post46v2_team_seasons.csv
# Writes:
#   stats_posts/output/plots/stats_post50_leverage_influence.png  (1200 x 800)
#   stats_posts/output/plots/stats_post50_leverage_influence.svg  (if svg works)
#
# Run from the toolkit root:
#   source(here::here("stats_posts", "scripts", "create_stats_post50_visuals.R"))
#
# Every number printed on the chart is asserted against the 2026-12-03 console
# before anything is drawn. If a gate fails, nothing is written.
################################################################################

library(dplyr)
library(ggplot2)
library(here)

# ============================== CONFIGURATION ================================
IN_W  <- here::here("stats_posts", "output", "data", "stats_post47_receivers.csv")
IN_T  <- here::here("stats_posts", "output", "data", "stats_post46v2_team_seasons.csv")
OUT_DIR <- here::here("stats_posts", "output", "plots")
OUT_PNG <- file.path(OUT_DIR, "stats_post50_leverage_influence.png")
OUT_SVG <- file.path(OUT_DIR, "stats_post50_leverage_influence.svg")

# Series visual standard: 1200 x 800 px at 300 DPI, drawn 4 in by 2.67 in
W_IN <- 4; H_IN <- 8 / 3; DPI <- 300

NAVY <- "#0072B2"   # actual values
GOLD <- "#E69F00"   # highlighted row (neither value wrong)
GREY <- "grey35"

# Verified console values, 2026-12-03 (stats_post48_pull.R, Sections 0, 1, 4, 5)
CON <- list(
  w_slope = 1.866685, w_n = 133L,
  nacua_h = 0.0575, nacua_r = 3.637, nacua_d = 0.4036,
  w_max_h = 0.07868667,
  t_n = 160L, t_off = 43.64545, t_def = -43.96254,
  nyj_h = 0.0576, nyj_r = 1.766, nyj_d = 0.0635,
  t_max_abs_r = 3.076396, t_third_d = 0.0391, t_max_h = 0.07472379
)
TOL <- 0.0006   # console prints 4 decimals for h, r, D

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("[FAIL] ", msg, call. = FALSE)
  cat("  [PASS]", msg, "\n")
}

cat("\n============ create_stats_post50_visuals.R ============\n")

# ============================== LOAD ==========================================
gate(file.exists(IN_W), "stats_post47_receivers.csv exists")
gate(file.exists(IN_T), "stats_post46v2_team_seasons.csv exists")
w_raw <- read.csv(IN_W, stringsAsFactors = FALSE)
t_raw <- read.csv(IN_T, stringsAsFactors = FALSE)
gate(all(c("player_name", "targets", "total_points") %in% names(w_raw)),
     "W has player_name, targets, total_points")
gate(all(c("team", "season", "point_diff", "off_epa", "def_epa") %in% names(t_raw)),
     "T has team, season, point_diff, off_epa, def_epa")

# ============================== REFIT BOTH ====================================
fit_w <- lm(total_points ~ targets, data = w_raw)
fit_t <- lm(point_diff ~ off_epa + def_epa, data = t_raw)

w <- w_raw %>%
  mutate(h = hatvalues(fit_w), r = rstandard(fit_w), d = cooks.distance(fit_w),
         label_id = player_name)
t <- t_raw %>%
  mutate(h = hatvalues(fit_t), r = rstandard(fit_t), d = cooks.distance(fit_t),
         label_id = paste(team, season))

# ============================== GATES =========================================
gate(nrow(w) == CON$w_n, "W has 133 rows")
gate(nrow(t) == CON$t_n, "T has 160 rows")
gate(abs(unname(coef(fit_w)["targets"]) - CON$w_slope) < 1e-5, "W slope 1.866685")
gate(abs(unname(coef(fit_t)["off_epa"]) - CON$t_off) < 1e-4, "T offense 43.64545")
gate(abs(unname(coef(fit_t)["def_epa"]) - CON$t_def) < 1e-4, "T defense -43.96254")
gate(abs(sum(w$h) - 2) < 1e-8, "W leverages sum to k = 2")
gate(abs(sum(t$h) - 3) < 1e-8, "T leverages sum to k = 3")
gate(abs(max(w$h) - CON$w_max_h) < 1e-6, "W max leverage 0.07868667")
gate(abs(max(t$h) - CON$t_max_h) < 1e-6, "T max leverage 0.07472379")

nacua <- w %>% filter(player_name == "P.Nacua")
gate(nrow(nacua) == 1, "exactly one P.Nacua row")
gate(abs(nacua$h - CON$nacua_h) < TOL, "Nacua leverage 0.0575")
gate(abs(nacua$r - CON$nacua_r) < TOL, "Nacua standardized miss +3.637")
gate(abs(nacua$d - CON$nacua_d) < TOL, "Nacua Cook's D 0.4036")
gate(nacua$d == max(w$d), "Nacua has the largest D of any receiver")

nyj <- t %>% filter(team == "NYJ", season == 2025)
gate(nrow(nyj) == 1, "exactly one NYJ 2025 row")
gate(abs(nyj$h - CON$nyj_h) < TOL, "NYJ 2025 leverage 0.0576")
gate(abs(nyj$r - CON$nyj_r) < TOL, "NYJ 2025 standardized miss +1.766")
gate(abs(nyj$d - CON$nyj_d) < TOL, "NYJ 2025 Cook's D 0.0635")
gate(nyj$d == max(t$d), "NYJ 2025 has the largest D of all 160")

big <- t %>% slice_max(abs(r), n = 1, with_ties = FALSE)
gate(abs(abs(big$r) - CON$t_max_abs_r) < 1e-5, "T biggest |miss| 3.076396")
gate(big$d < CON$t_third_d, "biggest-miss team is not in the top three for D")
gate(max(c(w$d, t$d)) < 0.5, "no row in either fit passes D = 0.5")
cat("  biggest-miss team-season:", big$label_id, "(not printed on the chart)\n")

# ============================== PLOT DATA =====================================
P_W <- "Receivers, 2025 (n = 133)"
P_T <- "Team-seasons, 2021-2025 (n = 160)"
pts <- bind_rows(
  w %>% transmute(panel = P_W, h, r, d),
  t %>% transmute(panel = P_T, h, r, d)
) %>% mutate(panel = factor(panel, levels = c(P_W, P_T)))

# Equal-influence curve: D = (r^2 / k) * h / (1 - h)  =>  r = +/- sqrt(D k (1 - h) / h)
curve_for <- function(panel, d0, k, h_lo, h_hi) {
  h <- seq(h_lo, h_hi, length.out = 200)
  r <- sqrt(d0 * k * (1 - h) / h)
  bind_rows(data.frame(panel = panel, h = h, r = r, side = "up"),
            data.frame(panel = panel, h = h, r = -r, side = "down"))
}
curves <- bind_rows(
  curve_for(P_W, nacua$d, 2, min(w$h), max(w$h) * 1.03),
  curve_for(P_T, nyj$d, 3, min(t$h), max(t$h) * 1.03)
) %>% mutate(panel = factor(panel, levels = c(P_W, P_T)))

# Keep the curve inside each panel's data range so it cannot stretch the axes
y_lim <- pts %>% group_by(panel) %>%
  summarise(lo = min(r) - 0.6, hi = max(r) + 0.9, xm = median(h), .groups = "drop")
curves <- curves %>% left_join(y_lim, by = "panel") %>%
  filter(r >= lo, r <= hi) %>% select(-lo, -hi, -xm)

gold <- bind_rows(
  data.frame(panel = P_W, h = nacua$h, r = nacua$r, lab = "Nacua, D 0.40"),
  data.frame(panel = P_T, h = nyj$h,   r = nyj$r,   lab = "Jets 2025, D 0.064")
) %>% mutate(panel = factor(panel, levels = c(P_W, P_T)))
bigm <- data.frame(panel = factor(P_T, levels = c(P_W, P_T)),
                   h = big$h, r = big$r, lab = "Biggest miss")

gate(nrow(curves) > 50, "equal-influence curves have points inside both panels")

# ============================== DRAW ==========================================
p <- ggplot(pts, aes(h, r)) +
  geom_hline(yintercept = 0, colour = "grey80", linewidth = 0.3) +
  geom_line(data = curves, aes(group = side), colour = GREY,
            linetype = "dashed", linewidth = 0.35) +
  geom_point(colour = NAVY, alpha = 0.55, size = 0.7) +
  geom_point(data = bigm, shape = 21, colour = "black", fill = NAVY,
             size = 1.4, stroke = 0.45) +
  geom_point(data = gold, colour = GOLD, size = 1.6) +
  geom_text(data = gold, aes(label = lab), hjust = 1.08, vjust = -0.7,
            size = 6 / .pt, colour = "black") +
  geom_text(data = bigm, aes(label = lab), hjust = -0.12, vjust = -0.7,
            size = 6 / .pt, colour = "black") +
  geom_blank(data = y_lim, aes(x = xm, y = lo), inherit.aes = FALSE) +
  geom_blank(data = y_lim, aes(x = xm, y = hi), inherit.aes = FALSE) +
  facet_wrap(~ panel, scales = "free") +
  labs(
    title = "Influence takes leverage and a miss together",
    subtitle = paste0(
      "Each dot is one receiver or team-season. Leverage across, miss up.\n",
      "Dashed curve: every spot with the same Cook's distance as the gold dot."),
    x = "Leverage (h)",
    y = "Miss, in typical misses (r)",
    caption = "No point passes D = 0.5, the default reference line"
  ) +
  theme_minimal(base_size = 6.5) +
  theme(
    plot.title = element_text(face = "bold", size = 8.5),
    plot.subtitle = element_text(size = 6.5, colour = "grey25"),
    plot.caption = element_text(size = 5.5, colour = "grey40"),
    strip.text = element_text(face = "bold", size = 7),
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 6.5),
    axis.text = element_text(size = 5.5)
  )

# ============================== WRITE =========================================
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
ggsave(OUT_PNG, p, width = W_IN, height = H_IN, dpi = DPI, bg = "white")
gate(file.exists(OUT_PNG), "PNG written")

svg_ok <- tryCatch({
  ggsave(OUT_SVG, p, width = W_IN, height = H_IN, device = grDevices::svg, bg = "white")
  TRUE
}, error = function(e) { cat("  SVG skipped:", conditionMessage(e), "\n"); FALSE })

# ============================== SUMMARY =======================================
cat("\n========================= SUMMARY =========================\n")
cat(sprintf("  Nacua        h %.4f  r %+.3f  D %.4f\n", nacua$h, nacua$r, nacua$d))
cat(sprintf("  NYJ 2025     h %.4f  r %+.3f  D %.4f\n", nyj$h, nyj$r, nyj$d))
cat(sprintf("  Biggest miss %s  h %.4f  r %+.3f  D %.4f\n", big$label_id, big$h, big$r, big$d))
cat("  Wrote:", OUT_PNG, "\n")
if (svg_ok) cat("  Wrote:", OUT_SVG, "\n")
cat("ALL GATES PASSED\n")
