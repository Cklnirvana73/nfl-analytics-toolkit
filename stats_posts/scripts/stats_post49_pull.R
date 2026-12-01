################################################################################
# File: stats_posts/scripts/stats_post49_pull.R
# Statistics Series, Post 49 (Concept 47 part 2: Q-Q plot and normality)
#
# Question: is the receiver fit's heavy Q-Q tail (3 standardized residuals
# beyond +/-3 where a bell shape expects 0.36) produced by the Post 48 funnel
# (unequal spread) rather than by the shape of the misses?
#
# Method: refit both models, then divide each residual by the spread of the
# OTHER residuals in its fitted-value fifth (leave-one-out, so a row's own miss
# never sets the scale it is judged on). Recount the tails and rerun the Q-Q
# correlation and Shapiro-Wilk on those spread-adjusted residuals.
#
# Reads : stats_post47_receivers.csv, stats_post46v2_team_seasons.csv
#         (searched in stats_posts/output/data/ then output/data/)
# Writes: stats_posts/output/data/stats_post49_qq_rows.csv
#         stats_posts/output/data/stats_post49_summary.csv
# Run   : from the toolkit root,
#         Rscript stats_posts/scripts/stats_post49_pull.R
#         or source("stats_posts/scripts/stats_post49_pull.R", echo = TRUE)
################################################################################

# ---- CONFIGURATION -----------------------------------------------------------
OUT_DIR <- here::here("stats_posts", "output", "data")

# Fit reproduction targets (Post 46 and Post 47 consoles): these GATE the run.
W_N     <- 133L
W_SLOPE <- 1.866685
T_N     <- 160L
T_B_OFF <- 43.64545
T_B_DEF <- -43.96254

# Post 48 console values (2026-11-30 run). Counts and Shapiro-Wilk on raw
# residuals are exact reproductions and GATE; the Q-Q correlation method in the
# Post 48 pull is not re-verified here, so it is COMPARED only.
W_B2 <- 7L; W_B3 <- 3L; W_SW_RAW <- 0.004682046; W_QQ <- 0.9822859
T_B2 <- 5L; T_B3 <- 1L; T_SW_RAW <- 0.3870665;  T_QQ <- 0.9951104

# ---- HELPERS -----------------------------------------------------------------
find_input <- function(fname) {
  cands <- c(here::here("stats_posts", "output", "data", fname),
             here::here("output", "data", fname))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0) {
    stop("Input not found: ", fname, "\nSearched:\n  ",
         paste(cands, collapse = "\n  "))
  }
  cat("  input:", hit[1], "\n")
  hit[1]
}

gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg)
  cat("  [PASS]", msg, "\n")
}

show <- function(label, value, digits = 7) {
  cat(sprintf("  %-60s %s\n", label, format(signif(value, digits))))
}

compare <- function(label, now, carried, tol) {
  tag <- if (abs(now - carried) < tol) "[MATCH]" else "[DIFFERS]"
  cat(sprintf("    vs Post 48 %-44s %s now %s, Post 48 %s\n", label, tag,
              format(signif(now, 7)), format(signif(carried, 7))))
}

sec <- function(title) cat("\n================ ", title, " ================\n", sep = "")

qq_cor <- function(x) stats::cor(sort(x), stats::qnorm(stats::ppoints(length(x))))

skew_g1 <- function(x) {
  m <- mean(x)
  mean((x - m)^3) / mean((x - m)^2)^1.5
}

P2 <- 2 * stats::pnorm(-2)   # share of a bell shape beyond +/-2
P3 <- 2 * stats::pnorm(-3)   # share of a bell shape beyond +/-3

# ---- 0. LOAD AND REPRODUCE BOTH FITS -----------------------------------------
sec("SECTION 0: LOAD AND REPRODUCE BOTH FITS")
cat("  Project root (here::here()):", here::here(), "\n")

w  <- utils::read.csv(find_input("stats_post47_receivers.csv"), stringsAsFactors = FALSE)
tt <- utils::read.csv(find_input("stats_post46v2_team_seasons.csv"), stringsAsFactors = FALSE)

gate(all(c("player_name", "targets", "total_points") %in% names(w)),
     "W has player_name, targets, total_points")
gate(all(c("team", "season", "point_diff", "off_epa", "def_epa") %in% names(tt)),
     "T has team, season, point_diff, off_epa, def_epa")
gate(nrow(w) == W_N && !anyNA(w[, c("targets", "total_points")]),
     sprintf("W: %d rows, no missing targets or points", W_N))
gate(nrow(tt) == T_N && !anyNA(tt[, c("point_diff", "off_epa", "def_epa")]),
     sprintf("T: %d rows, no missing outcome or inputs", T_N))

fit_w <- stats::lm(total_points ~ targets, data = w)
fit_t <- stats::lm(point_diff ~ off_epa + def_epa, data = tt)

gate(abs(coef(fit_w)[["targets"]] - W_SLOPE) < 5e-7, "W slope matches console (1.866685)")
gate(abs(coef(fit_t)[["off_epa"]] - T_B_OFF) < 1e-5, "T offense coefficient matches console (43.64545)")
gate(abs(coef(fit_t)[["def_epa"]] - T_B_DEF) < 1e-5, "T defense coefficient matches console (-43.96254)")

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ---- CHECKS, ONE FIT AT A TIME -----------------------------------------------
qq_checks <- function(fit, labels, tag, b2, b3, sw_raw, qq_carried) {
  e <- stats::residuals(fit)
  r <- stats::rstandard(fit)
  f <- stats::fitted(fit)
  n <- length(e)

  sec(sprintf("SECTION 1 [%s]: STANDARDIZED RESIDUALS (ONE OVERALL SPREAD)", tag))
  b2_now <- sum(abs(r) > 2)
  b3_now <- sum(abs(r) > 3)
  sw_now <- stats::shapiro.test(e)$p.value
  qq_now <- qq_cor(r)
  show("Q-Q correlation (ppoints quantiles)", qq_now)
  show("beyond +/-2", b2_now)
  show("expected beyond +/-2 under a bell shape", n * P2)
  show("beyond +/-3", b3_now)
  show("expected beyond +/-3 under a bell shape", n * P3)
  show("largest |standardized residual|", max(abs(r)))
  show("expected largest quantile, qnorm((n - 0.5) / n)", stats::qnorm((n - 0.5) / n))
  show("skewness g1", skew_g1(r))
  show("Shapiro-Wilk p, raw residuals", sw_now)
  show("Shapiro-Wilk p, standardized residuals", stats::shapiro.test(r)$p.value)
  gate(b2_now == b2, sprintf("%s: beyond +/-2 reproduces Post 48 (%d)", tag, b2))
  gate(b3_now == b3, sprintf("%s: beyond +/-3 reproduces Post 48 (%d)", tag, b3))
  # Post 48 printed 7 significant figures, so agreement is checked relative
  gate(abs(sw_now - sw_raw) / sw_raw < 2e-7,
       sprintf("%s: Shapiro-Wilk p on raw residuals reproduces Post 48", tag))
  compare("Q-Q correlation", qq_now, qq_carried, 5e-7)
  big_r <- which(abs(r) > 3)
  cat("  Rows beyond +/-3 (standardized):\n")
  for (i in big_r[order(-abs(r[big_r]))]) {
    cat(sprintf("    %-24s std resid %+.3f | fitted %8.2f | resid %+8.2f\n",
                labels[i], r[i], f[i], e[i]))
  }

  sec(sprintf("SECTION 2 [%s]: SPREAD BY FIFTH OF FITTED VALUES", tag))
  brk <- stats::quantile(f, probs = seq(0, 1, 0.2), names = FALSE)
  gate(!anyDuplicated(brk), sprintf("%s: fifth boundaries are distinct", tag))
  fifth <- as.integer(cut(f, breaks = brk, include.lowest = TRUE, labels = FALSE))
  sizes <- tabulate(fifth, 5)
  gate(!anyNA(fifth) && all(sizes >= 10), sprintf("%s: every fifth has 10+ rows", tag))
  sd_fifth <- vapply(1:5, function(k) stats::sd(e[fifth == k]), numeric(1))
  print(data.frame(fifth = 1:5, n = sizes,
                   fitted_lo = round(vapply(1:5, function(k) min(f[fifth == k]), numeric(1)), 2),
                   fitted_hi = round(vapply(1:5, function(k) max(f[fifth == k]), numeric(1)), 2),
                   sd_resid = round(sd_fifth, 2)),
        row.names = FALSE)
  show("residual SD, top fifth / bottom fifth", sd_fifth[5] / sd_fifth[1])

  sec(sprintf("SECTION 3 [%s]: SPREAD-ADJUSTED RESIDUALS (LEAVE-ONE-OUT FIFTH SPREAD)", tag))
  idx <- seq_len(n)
  z <- vapply(idx, function(i) {
    others <- e[fifth == fifth[i] & idx != i]
    s <- stats::sd(others)
    if (!is.finite(s) || s <= 0) NA_real_ else e[i] / s
  }, numeric(1))
  gate(!anyNA(z), sprintf("%s: every spread-adjusted residual is finite", tag))
  z2 <- sum(abs(z) > 2)
  z3 <- sum(abs(z) > 3)
  show("Q-Q correlation (ppoints quantiles)", qq_cor(z))
  show("beyond +/-2", z2)
  show("expected beyond +/-2 under a bell shape", n * P2)
  show("beyond +/-3", z3)
  show("expected beyond +/-3 under a bell shape", n * P3)
  show("largest |spread-adjusted residual|", max(abs(z)))
  show("skewness g1", skew_g1(z))
  show("Shapiro-Wilk p, spread-adjusted residuals", stats::shapiro.test(z)$p.value)
  big_z <- which(abs(z) > 3)
  cat("  Rows beyond +/-3 (spread-adjusted):\n")
  if (length(big_z) == 0) cat("    none\n")
  for (i in big_z[order(-abs(z[big_z]))]) {
    cat(sprintf("    %-24s adjusted %+.3f | fifth %d | resid %+8.2f\n",
                labels[i], z[i], fifth[i], e[i]))
  }

  rows <- data.frame(fit = tag, label = labels, fitted = f, resid = e,
                     r_std = r, fifth = fifth, z_adj = z)
  summary <- data.frame(
    fit = tag,
    metric = c("qq_cor_std", "n_beyond_2_std", "n_beyond_3_std", "max_abs_std",
               "skew_std", "sw_p_raw", "sw_p_std",
               "sd_ratio_top_bottom",
               "qq_cor_adj", "n_beyond_2_adj", "n_beyond_3_adj", "max_abs_adj",
               "skew_adj", "sw_p_adj",
               "expected_beyond_2", "expected_beyond_3"),
    value = c(qq_now, b2_now, b3_now, max(abs(r)), skew_g1(r), sw_now,
              stats::shapiro.test(r)$p.value, sd_fifth[5] / sd_fifth[1],
              qq_cor(z), z2, z3, max(abs(z)), skew_g1(z),
              stats::shapiro.test(z)$p.value, n * P2, n * P3)
  )
  list(rows = rows, summary = summary)
}

res_w <- qq_checks(fit_w, w$player_name, "W", W_B2, W_B3, W_SW_RAW, W_QQ)
res_t <- qq_checks(fit_t, paste(tt$team, tt$season), "T", T_B2, T_B3, T_SW_RAW, T_QQ)

# ---- 4. SIDE BY SIDE -----------------------------------------------------------
sec("SECTION 4: SIDE BY SIDE (each number belongs to its own fit)")
summ <- rbind(res_w$summary, res_t$summary)
side <- data.frame(
  metric = unique(summ$metric),
  W = vapply(unique(summ$metric), function(m) summ$value[summ$fit == "W" & summ$metric == m], numeric(1)),
  T = vapply(unique(summ$metric), function(m) summ$value[summ$fit == "T" & summ$metric == m], numeric(1))
)
side$W <- signif(side$W, 4)
side$T <- signif(side$T, 4)
print(side, row.names = FALSE)

# ---- 5. WRITE -----------------------------------------------------------------
sec("SECTION 5: WRITE")
f_rows <- file.path(OUT_DIR, "stats_post49_qq_rows.csv")
f_summ <- file.path(OUT_DIR, "stats_post49_summary.csv")
utils::write.csv(rbind(res_w$rows, res_t$rows), f_rows, row.names = FALSE)
utils::write.csv(summ, f_summ, row.names = FALSE)
gate(nrow(utils::read.csv(f_rows)) == W_N + T_N, sprintf("rows CSV has %d rows", W_N + T_N))
gate(nrow(utils::read.csv(f_summ)) == nrow(summ), "summary CSV row count matches")
cat("  Wrote to", OUT_DIR, ":\n   ", basename(f_rows), "\n   ", basename(f_summ), "\n")

cat("\nALL GATES PASSED\n")
