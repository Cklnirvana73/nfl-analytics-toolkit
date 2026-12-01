################################################################################
# File: stats_posts/scripts/stats_post48_pull.R
# Statistics Series Post 48, Concept 47: Residual diagnostics.
#
# Runs the SAME residual checks on two fits already built in this series:
#   Fit W  2025 regular season, WRs with 20+ targets (n = 133),
#          season full-PPR points ~ targets (Posts 44, 45, 47).
#          Reads stats_post47_receivers.csv (searched for; see CONFIGURATION).
#   Fit T  2021 to 2025 regular seasons, team-seasons (n = 160),
#          point differential per game ~ offensive EPA/play + defensive EPA/play
#          allowed (Post 46). Reads stats_post46v2_team_seasons.csv (searched for).
#
# Unit treated as independent: one receiver (W); one team-season (T).
# Rows repeat by team in both fits (teammates in W; the same team across five
# seasons in T), so each fit gets a within-team residual correlation with a
# shuffle null. T also gets a within-season check, because point differentials
# sum to zero inside every season.
#
# Sections (statistics-expert C47 order: residual vs fitted, Q-Q,
# scale-location, residuals vs leverage, then what the plots cannot show):
#   0 load and reproduce both fits     1 by-construction facts
#   2 linearity (residual vs fitted)   3 equal spread (scale-location)
#   4 normality (Q-Q)                  5 influence (leverage, Cook's D)
#   6 independence (within-group)      7 standard errors
#   8 side by side                     9 write CSVs
#
# Diagnostics give evidence against a condition; they never prove it holds.
# Normality tests are reported, never used as a gate.
#
# Writes, under stats_posts/output/data/ only:
#   stats_post48_residuals.csv  one row per observation per fit (chart data)
#   stats_post48_fifths.csv     per fit, per fifth of fitted values
#   stats_post48_summary.csv    one row per fit per diagnostic
#
# Run from the nfl-analytics-toolkit project root:
#   source(here::here("stats_posts", "scripts", "stats_post48_pull.R"))
# Base R plus here. sandwich and lmtest are used only as optional cross-checks
# if installed. Reads the two CSVs above; edits no toolkit file.
################################################################################

if (!requireNamespace("here", quietly = TRUE)) {
  stop("Package 'here' is required: install.packages(\"here\")", call. = FALSE)
}

# ---- CONFIGURATION -----------------------------------------------------------
# Input CSVs were written by earlier pulls, before and after the 2026-11-19
# stats_posts/ layout change, so each one is searched for in both places and
# then anywhere under the project root. The location used is printed.
cat("\nProject root (here::here()):", here::here(), "\n")
cat("Working directory           :", getwd(), "\n")
find_input <- function(fname, required = TRUE) {
  cands <- c(here::here("output", "data", fname),
             here::here("stats_posts", "output", "data", fname))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    found <- list.files(here::here(), pattern = paste0("^", gsub(".", "\\.", fname, fixed = TRUE), "$"),
                        recursive = TRUE, full.names = TRUE)
    hit <- found
  }
  if (length(hit) == 0L) {
    if (required) stop("INPUT NOT FOUND: ", fname, " (searched output/data, ",
                       "stats_posts/output/data, and everything under ", here::here(), ")",
                       call. = FALSE)
    cat("  optional input not found:", fname, "\n")
    return(NA_character_)
  }
  if (length(hit) > 1L) cat("  ", fname, "found in", length(hit), "places; using the first:\n")
  cat("  input:", hit[1], "\n")
  hit[1]
}
F_W     <- find_input("stats_post47_receivers.csv")
F_W_SUM <- find_input("stats_post47_summary.csv", required = FALSE)
F_T     <- find_input("stats_post46v2_team_seasons.csv")
OUT_DIR <- here::here("stats_posts", "output", "data")
SEED    <- 48L
N_PERM  <- 5000L

# Fit reproduction targets: these GATE the run (printed precision from the
# Post 46 and Post 47 consoles).
W_N     <- 133L
W_SLOPE <- 1.866685
W_INT   <- -9.388933
W_SIGMA <- 21.10717
T_N     <- 160L
T_B_OFF <- 43.64545     # 10 x 4.364545 (per 0.10 EPA/play)
T_B_DEF <- -43.96254    # 10 x -4.396254

# Diagnostic values carried in the handoff: these are COMPARED, never gated,
# because the earlier computation method is not re-verified here.
# Each entry: c(value as printed, significant figures printed); NA = exact count.
CARRIED <- list(
  W = list(bp_stat_regressors = c(22.26, 4), bp_p_regressors = c(2.4e-6, 2),
           sw_p_raw = c(0.0047, 2), skew_g1 = c(0.28, 2), n_beyond_2 = c(7, NA),
           qq_cor = c(0.982, 3), curve_p_fitted_sq = c(0.063, 2),
           cook_max = c(0.40, 2), refit_wo_top_coef_1 = c(1.83, 3),
           r_within_team = c(0.18, 2), se_hc3_1 = c(0.072, 2),
           se_classical_1 = c(0.048, 2)),
  T = list(bp_p_regressors = c(0.64, 2), sw_p_raw = c(0.39, 2), cook_max = c(0.064, 2))
)

# ---- HELPERS -----------------------------------------------------------------
gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg, call. = FALSE)
  cat("  [PASS] ", msg, "\n", sep = "")
}
show <- function(label, value, digits = 7) {
  cat(sprintf("  %-60s %s\n", label, format(signif(value, digits))))
}
compare <- function(label, now, carried) {
  if (is.null(carried)) return(invisible(NULL))
  val <- carried[1]; sig <- carried[2]
  now_r <- if (is.na(sig)) now else signif(now, sig)
  ok <- isTRUE(abs(now_r - val) <= 1e-9 * max(1, abs(val)))
  cat(sprintf("    vs handoff %-45s %s now %s, handoff %s\n", label,
              if (ok) "[MATCH]" else "[DIFFERS, check method]",
              format(signif(now, 6)), format(val)))
}
pick_col <- function(df, cands) cands[cands %in% names(df)][1]
sec <- function(title) cat("\n================ ", title, " ================\n", sep = "")

# Ordered teammate pairs (both directions) for a grouping vector
pair_index <- function(grp) {
  i_all <- integer(0); j_all <- integer(0)
  for (g in unique(grp)) {
    idx <- which(grp == g)
    if (length(idx) < 2L) next
    pr <- expand.grid(i = idx, j = idx)
    pr <- pr[pr$i != pr$j, ]
    i_all <- c(i_all, pr$i); j_all <- c(j_all, pr$j)
  }
  list(i = i_all, j = j_all, n_pairs = length(i_all) / 2)
}

# Koenker (studentized) Breusch-Pagan: n x R^2 of squared residuals on Z
bp_koenker <- function(e, Z) {
  Z <- as.matrix(Z)
  aux <- stats::lm(e^2 ~ Z)
  stat <- length(e) * summary(aux)$r.squared
  list(stat = stat, df = ncol(Z), p = stats::pchisq(stat, ncol(Z), lower.tail = FALSE))
}

# Sandwich standard errors by hand (HC0, HC1, HC3, cluster CR0 and CR1)
robust_se <- function(X, e, h, cluster = NULL) {
  n <- nrow(X); k <- ncol(X)
  XtXi <- solve(crossprod(X))
  sand <- function(w) XtXi %*% crossprod(X, X * w) %*% XtXi
  out <- list(hc0 = sqrt(diag(sand(e^2))),
              hc1 = sqrt(diag(sand(e^2) * n / (n - k))),
              hc3 = sqrt(diag(sand(e^2 / (1 - h)^2))))
  if (!is.null(cluster)) {
    G <- length(unique(cluster))
    U <- rowsum(X * e, cluster)
    cr0 <- XtXi %*% crossprod(U) %*% XtXi
    out$cr0 <- sqrt(diag(cr0))
    out$cr1 <- sqrt(diag(cr0 * (G / (G - 1)) * ((n - 1) / (n - k))))
    out$n_clusters <- G
  }
  out
}

# ---- 0. LOAD AND REPRODUCE BOTH FITS -----------------------------------------
sec("SECTION 0: LOAD AND REPRODUCE BOTH FITS")
gate(file.exists(F_W), "stats_post47_receivers.csv exists (run stats_post47_pull.R first)")
gate(file.exists(F_T), "stats_post46v2_team_seasons.csv exists (run stats_post46_pull_v2.R first)")
w  <- utils::read.csv(F_W, stringsAsFactors = FALSE)
tt <- utils::read.csv(F_T, stringsAsFactors = FALSE)
cat("  Fit W columns:", paste(names(w), collapse = ", "), "\n")
cat("  Fit T columns:", paste(names(tt), collapse = ", "), "\n")

gate(all(c("player_name", "targets", "total_points") %in% names(w)),
     "W has player_name, targets, total_points")
gate(all(c("point_diff", "off_epa", "def_epa") %in% names(tt)),
     "T has point_diff, off_epa, def_epa")
gate(nrow(w) == W_N && !anyNA(w[, c("targets", "total_points")]),
     sprintf("W: %d rows, no missing targets or points", W_N))
gate(nrow(tt) == T_N && !anyNA(tt[, c("point_diff", "off_epa", "def_epa")]),
     sprintf("T: %d rows, no missing outcome or inputs", T_N))
gate(min(w$targets) >= 20, "W: every receiver has 20+ targets")

w_team <- pick_col(w, c("team", "recent_team", "posteam"))
t_team <- pick_col(tt, c("team", "posteam", "team_abbr"))
t_seas <- pick_col(tt, c("season"))
gate(!is.na(w_team) && !anyNA(w[[w_team]]), "W: team column present and complete")
cat("  T team column:", if (is.na(t_team)) "NOT FOUND" else t_team,
    "| T season column:", if (is.na(t_seas)) "NOT FOUND" else t_seas, "\n")
if (!is.na(t_team) && !is.na(t_seas)) {
  gate(!anyDuplicated(paste(tt[[t_team]], tt[[t_seas]])), "T: no duplicated team-season")
  show("T teams", length(unique(tt[[t_team]])))
  cat("  T rows per season:", paste(names(table(tt[[t_seas]])), as.vector(table(tt[[t_seas]])),
                                     sep = "=", collapse = ", "), "\n")
}

fit_w <- stats::lm(total_points ~ targets, data = w)
fit_t <- stats::lm(point_diff ~ off_epa + def_epa, data = tt)

show("W slope (points per target)", coef(fit_w)[["targets"]])
show("W intercept", coef(fit_w)[["(Intercept)"]])
show("W residual SD", stats::sigma(fit_w))
show("W R-squared", summary(fit_w)$r.squared)
gate(abs(coef(fit_w)[["targets"]] - W_SLOPE) < 5e-7, "W slope matches console (1.866685)")
gate(abs(coef(fit_w)[["(Intercept)"]] - W_INT) < 5e-7, "W intercept matches console (-9.388933)")
gate(abs(stats::sigma(fit_w) - W_SIGMA) < 5e-6, "W residual SD matches console (21.10717)")

show("T intercept", coef(fit_t)[["(Intercept)"]])
show("T coefficient, offensive EPA/play", coef(fit_t)[["off_epa"]])
show("T coefficient, defensive EPA/play allowed", coef(fit_t)[["def_epa"]])
show("T residual SD (points per game)", stats::sigma(fit_t))
show("T R-squared", summary(fit_t)$r.squared)
gate(abs(coef(fit_t)[["off_epa"]] - T_B_OFF) < 1e-5, "T offense coefficient matches console (43.64545)")
gate(abs(coef(fit_t)[["def_epa"]] - T_B_DEF) < 1e-5, "T defense coefficient matches console (-43.96254)")

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)

# ---- THE CHECKS, ONE FIT AT A TIME ------------------------------------------
run_checks <- function(fit, tag, labels, team, season = NULL, carried = list(),
                       fifth_ref = NULL) {
  X <- stats::model.matrix(fit)
  n <- nrow(X); k <- ncol(X)
  e <- unname(stats::residuals(fit)); yhat <- unname(stats::fitted(fit)); y <- yhat + e
  r2 <- summary(fit)$r.squared
  h  <- unname(stats::hatvalues(fit))
  rs <- unname(stats::rstandard(fit))
  cd <- unname(stats::cooks.distance(fit))
  sm <- list()
  add <- function(metric, value) sm[[length(sm) + 1L]] <<-
    data.frame(fit = tag, metric = metric, value = value, stringsAsFactors = FALSE)

  # 1. By construction ---------------------------------------------------------
  sec(paste0("SECTION 1 [", tag, "]: FACTS TRUE FOR EVERY LEAST-SQUARES FIT"))
  show("corr(residual, fitted)", stats::cor(e, yhat))
  show("corr(residual, actual y)", stats::cor(e, y))
  show("sqrt(1 - R-squared)", sqrt(1 - r2))
  gate(abs(stats::cor(e, yhat)) < 1e-8, "residuals uncorrelated with fitted values (by construction)")
  gate(abs(stats::cor(e, y) - sqrt(1 - r2)) < 1e-8,
       "corr(residual, actual y) equals sqrt(1 - R-squared): why plots use fitted, not actual")
  gate(abs(sum(h) - k) < 1e-8, sprintf("leverages sum to %d coefficients", k))
  add("corr_resid_actual", stats::cor(e, y))

  # Fifths of fitted values (same rule for both fits)
  brk <- stats::quantile(yhat, probs = seq(0, 1, length.out = 6), names = FALSE)
  gate(!anyDuplicated(brk), "fifth boundaries of fitted values are distinct")
  fifth <- cut(yhat, breaks = brk, include.lowest = TRUE, labels = FALSE)
  if (!is.null(fifth_ref)) {
    show("fifths agreeing with the Post 47 fifth column", sum(fifth == fifth_ref))
  }

  # 2. Linearity: residual vs fitted ------------------------------------------
  sec(paste0("SECTION 2 [", tag, "]: LINEARITY (RESIDUAL VS FITTED)"))
  f_n    <- as.vector(table(factor(fifth, levels = 1:5)))
  f_lo   <- as.vector(tapply(yhat, fifth, min))
  f_hi   <- as.vector(tapply(yhat, fifth, max))
  f_mean <- as.vector(tapply(e, fifth, mean))
  f_sd   <- as.vector(tapply(e, fifth, stats::sd))
  f_sl   <- as.vector(tapply(sqrt(abs(rs)), fifth, mean))
  fifths <- data.frame(fit = tag, fifth = 1:5, n = f_n, fitted_lo = f_lo, fitted_hi = f_hi,
                       mean_resid = f_mean, sd_resid = f_sd, mean_sqrt_abs_rstd = f_sl)
  print(format(fifths[, -1], digits = 4), row.names = FALSE)
  show("largest |mean residual| in any fifth", max(abs(f_mean)))
  show("residual SD (whole fit)", stats::sigma(fit))
  add("max_abs_mean_resid_fifth", max(abs(f_mean)))

  # Curvature: add fitted^2 (one check, same form for both fits)
  Zc <- cbind(X[, -1, drop = FALSE], fitted_sq = yhat^2)
  aug <- stats::lm(y ~ Zc)
  cs <- summary(aug)$coefficients
  curve_p <- cs[nrow(cs), 4]
  gap <- unname(stats::fitted(aug)) - yhat
  show("curvature check: p-value of fitted^2 term", curve_p)
  show("curved fit minus line, at the largest fitted value", gap[which.max(yhat)])
  show("curved fit minus line, largest absolute gap", max(abs(gap)))
  compare("curve_p_fitted_sq", curve_p, carried$curve_p_fitted_sq)
  add("curve_p_fitted_sq", curve_p)
  add("curve_gap_at_max_fitted", gap[which.max(yhat)])
  # Per-input squares (for multi-input fits these differ from the fitted^2 check)
  for (j in colnames(X)[-1]) {
    Zj <- cbind(X[, -1, drop = FALSE], sq = X[, j]^2)
    csj <- summary(stats::lm(y ~ Zj))$coefficients
    show(paste0("square of ", j, ": p-value"), csj[nrow(csj), 4])
    add(paste0("curve_p_sq_", j), csj[nrow(csj), 4])
  }

  # 3. Equal spread: scale-location -------------------------------------------
  sec(paste0("SECTION 3 [", tag, "]: EQUAL SPREAD (SCALE-LOCATION)"))
  bp_x <- bp_koenker(e, X[, -1, drop = FALSE])
  bp_f <- bp_koenker(e, yhat)
  show("Breusch-Pagan (studentized) on the inputs: statistic", bp_x$stat)
  show("Breusch-Pagan (studentized) on the inputs: df", bp_x$df)
  show("Breusch-Pagan (studentized) on the inputs: p-value", bp_x$p)
  show("Breusch-Pagan (studentized) on fitted values: statistic", bp_f$stat)
  show("Breusch-Pagan (studentized) on fitted values: p-value", bp_f$p)
  if (requireNamespace("lmtest", quietly = TRUE)) {
    lt <- lmtest::bptest(fit)
    show("cross-check lmtest::bptest p-value (default studentized)", lt$p.value)
    gate(abs(lt$p.value - bp_x$p) < 1e-10 * max(1, bp_x$p) + 1e-14,
         "hand-coded Breusch-Pagan matches lmtest")
  } else {
    cat("  lmtest not installed: hand-coded Breusch-Pagan not cross-checked\n")
  }
  compare("bp_stat_regressors", bp_x$stat, carried$bp_stat_regressors)
  compare("bp_p_regressors", bp_x$p, carried$bp_p_regressors)
  sd_ratio <- f_sd[5] / f_sd[1]
  show("residual SD, top fifth / bottom fifth of fitted", sd_ratio)
  show("corr(sqrt|standardized residual|, fitted)", stats::cor(sqrt(abs(rs)), yhat))
  add("bp_stat_regressors", bp_x$stat); add("bp_df_regressors", bp_x$df)
  add("bp_p_regressors", bp_x$p); add("bp_stat_fitted", bp_f$stat); add("bp_p_fitted", bp_f$p)
  add("sd_ratio_top_bottom_fifth", sd_ratio)
  add("cor_sqrtabs_rstd_fitted", stats::cor(sqrt(abs(rs)), yhat))

  # 4. Normality: Q-Q ----------------------------------------------------------
  sec(paste0("SECTION 4 [", tag, "]: NORMALITY (Q-Q), REPORTED NOT GATED"))
  theo <- stats::qnorm(stats::ppoints(n))
  qq_cor <- stats::cor(sort(rs), theo)
  ec <- e - mean(e)
  g1 <- mean(ec^3) / mean(ec^2)^1.5
  G1 <- g1 * sqrt(n * (n - 1)) / (n - 2)
  sw_raw <- stats::shapiro.test(e)$p.value
  sw_std <- stats::shapiro.test(rs)$p.value
  n_b2 <- sum(abs(rs) > 2); n_b3 <- sum(abs(rs) > 3)
  exp_b2 <- n * 2 * stats::pnorm(-2)
  show("Q-Q correlation (sorted standardized residuals vs normal)", qq_cor)
  show("standardized residuals beyond +/-2", n_b2)
  show("expected beyond +/-2 under a bell shape", exp_b2)
  show("standardized residuals beyond +/-3", n_b3)
  show("largest |standardized residual|", max(abs(rs)))
  show("residual skewness g1 (moment)", g1)
  show("residual skewness G1 (adjusted)", G1)
  show("Shapiro-Wilk p-value, raw residuals", sw_raw)
  show("Shapiro-Wilk p-value, standardized residuals", sw_std)
  compare("qq_cor", qq_cor, carried$qq_cor)
  compare("n_beyond_2", n_b2, carried$n_beyond_2)
  compare("skew_g1", g1, carried$skew_g1)
  compare("sw_p_raw", sw_raw, carried$sw_p_raw)
  add("qq_cor", qq_cor); add("n_beyond_2", n_b2); add("expected_beyond_2", exp_b2)
  add("n_beyond_3", n_b3); add("max_abs_rstd", max(abs(rs)))
  add("skew_g1", g1); add("skew_G1", G1); add("sw_p_raw", sw_raw); add("sw_p_std", sw_std)

  # 5. Influence: residuals vs leverage ----------------------------------------
  sec(paste0("SECTION 5 [", tag, "]: INFLUENCE (LEVERAGE, COOK'S DISTANCE)"))
  top <- order(cd, decreasing = TRUE)[1:3]
  cat("  Top 3 by Cook's distance:\n")
  for (i in top) {
    cat(sprintf("    %-28s Cook's D %.4f | leverage %.4f | std resid %+.3f | fitted %.2f | actual %.2f\n",
                labels[i], cd[i], h[i], rs[i], yhat[i], y[i]))
  }
  show("rows with Cook's D above 0.5 (plot.lm contour, a plotting default)", sum(cd > 0.5))
  show("rows with leverage above 2k/n (rule of thumb)", sum(h > 2 * k / n))
  show("largest leverage", max(h))
  i1 <- top[1]
  refit <- stats::lm(y[-i1] ~ X[-i1, -1, drop = FALSE])
  b_all <- unname(coef(fit)); b_wo <- unname(coef(refit))
  for (j in 2:k) {
    show(paste0("coefficient ", colnames(X)[j], ": all rows"), b_all[j])
    show(paste0("coefficient ", colnames(X)[j], ": without ", labels[i1]), b_wo[j])
  }
  compare("cook_max", cd[i1], carried$cook_max)
  compare("refit_wo_top_coef_1", b_wo[2], carried$refit_wo_top_coef_1)
  add("cook_max", cd[i1]); add("n_cook_gt_0.5", sum(cd > 0.5)); add("max_leverage", max(h))
  for (j in 2:k) add(paste0("refit_wo_top_", colnames(X)[j]), b_wo[j])

  # 6. Independence: what the four plots cannot show ---------------------------
  sec(paste0("SECTION 6 [", tag, "]: INDEPENDENCE (WITHIN-GROUP RESIDUAL CORRELATION)"))
  cat("  Shuffle null: residuals permuted across rows with group sizes fixed,",
      "equivalent to shuffling group labels.\n")
  groups <- list(team = team)
  if (!is.null(season)) groups$season <- season
  for (gname in names(groups)) {
    g <- groups[[gname]]
    if (is.null(g)) next
    px <- pair_index(g)
    if (px$n_pairs < 1) { cat("  no pairs for", gname, "\n"); next }
    r_obs <- stats::cor(e[px$i], e[px$j])
    set.seed(SEED)
    perm_r <- vapply(seq_len(N_PERM), function(b) {
      ep <- sample(e); stats::cor(ep[px$i], ep[px$j])
    }, numeric(1))
    p_perm <- (1 + sum(abs(perm_r) >= abs(r_obs))) / (1 + N_PERM)
    q <- stats::quantile(perm_r, c(0.025, 0.975), names = FALSE)
    show(paste0("same-", gname, " pairs"), px$n_pairs)
    show(paste0("same-", gname, " residual correlation"), r_obs)
    show(paste0("shuffle 2.5th to 97.5th percentile, low (", gname, ")"), q[1])
    show(paste0("shuffle 2.5th to 97.5th percentile, high (", gname, ")"), q[2])
    show(paste0("shuffle p-value, two-sided (", gname, ")"), p_perm)
    if (gname == "team") compare("r_within_team", r_obs, carried$r_within_team)
    add(paste0("r_within_", gname), r_obs); add(paste0("pairs_within_", gname), px$n_pairs)
    add(paste0("shuffle_lo_", gname), q[1]); add(paste0("shuffle_hi_", gname), q[2])
    add(paste0("shuffle_p_", gname), p_perm)
  }

  # 7. Standard errors: what a failed check changes ----------------------------
  sec(paste0("SECTION 7 [", tag, "]: STANDARD ERRORS"))
  se_cl <- unname(sqrt(diag(stats::vcov(fit))))
  rob <- robust_se(X, e, h, cluster = team)
  for (j in 2:k) {
    nm <- colnames(X)[j]
    show(paste0(nm, ": classical SE"), se_cl[j])
    show(paste0(nm, ": HC0 SE"), rob$hc0[j])
    show(paste0(nm, ": HC1 SE"), rob$hc1[j])
    show(paste0(nm, ": HC3 SE"), rob$hc3[j])
    if (!is.null(rob$cr0)) {
      show(paste0(nm, ": team-clustered SE, CR0"), rob$cr0[j])
      show(paste0(nm, ": team-clustered SE, CR1"), rob$cr1[j])
      add(paste0("se_cr1_", nm), rob$cr1[j])
    }
    show(paste0(nm, ": HC3 / classical"), rob$hc3[j] / se_cl[j])
    tq <- stats::qt(0.975, df = n - k)
    show(paste0(nm, ": 95% interval, classical, low"), b_all[j] - tq * se_cl[j])
    show(paste0(nm, ": 95% interval, classical, high"), b_all[j] + tq * se_cl[j])
    show(paste0(nm, ": 95% interval, HC3, low"), b_all[j] - tq * rob$hc3[j])
    show(paste0(nm, ": 95% interval, HC3, high"), b_all[j] + tq * rob$hc3[j])
    add(paste0("se_classical_", nm), se_cl[j]); add(paste0("se_hc3_", nm), rob$hc3[j])
    add(paste0("hc3_over_classical_", nm), rob$hc3[j] / se_cl[j])
  }
  if (!is.null(rob$n_clusters)) show("clusters (teams)", rob$n_clusters)
  compare("se_classical_1", se_cl[2], carried$se_classical_1)
  compare("se_hc3_1", rob$hc3[2], carried$se_hc3_1)
  if (requireNamespace("sandwich", quietly = TRUE)) {
    v3 <- sqrt(diag(sandwich::vcovHC(fit, type = "HC3")))
    gate(max(abs(unname(v3) - rob$hc3)) < 1e-8, "hand-coded HC3 matches sandwich::vcovHC")
    if (!is.null(team)) {
      vc <- sqrt(diag(sandwich::vcovCL(fit, cluster = team, type = "HC1")))
      show("sandwich::vcovCL (HC1) vs hand CR1, largest difference", max(abs(unname(vc) - rob$cr1)))
    }
  } else {
    cat("  sandwich not installed: hand-coded SEs not cross-checked\n")
  }

  rows <- data.frame(fit = tag, label = labels,
                     team = if (is.null(team)) NA_character_ else team,
                     fitted = yhat, actual = y,
                     resid = e, r_std = rs, sqrt_abs_r_std = sqrt(abs(rs)), leverage = h,
                     cooks_d = cd, fifth = fifth,
                     qq_theoretical = theo[rank(rs, ties.method = "first")],
                     stringsAsFactors = FALSE)
  list(rows = rows, fifths = fifths, summary = do.call(rbind, sm))
}

# ---- RUN BOTH FITS -----------------------------------------------------------
res_w <- run_checks(fit_w, "W", labels = w$player_name, team = w[[w_team]],
                    carried = CARRIED$W,
                    fifth_ref = if ("fifth" %in% names(w)) w$fifth else NULL)
res_t <- run_checks(fit_t, "T",
                    labels = if (!is.na(t_team) && !is.na(t_seas))
                      paste(tt[[t_team]], tt[[t_seas]]) else paste0("row", seq_len(nrow(tt))),
                    team = if (!is.na(t_team)) tt[[t_team]] else NULL,
                    season = if (!is.na(t_seas)) tt[[t_seas]] else NULL,
                    carried = CARRIED$T)

# Reproduce Post 47's stored summary at full precision, if present
if (!is.na(F_W_SUM) && file.exists(F_W_SUM)) {
  sec("POST 47 SUMMARY CSV, FULL-PRECISION REPRODUCTION (W)")
  s47 <- utils::read.csv(F_W_SUM, stringsAsFactors = FALSE)
  sw  <- res_w$summary
  getw <- function(m) sw$value[sw$metric == m][1]
  pairs <- list(c("bp_stat", "bp_stat_regressors"), c("bp_p", "bp_p_regressors"),
                c("quad_p", "curve_p_fitted_sq"), c("teammate_resid_cor", "r_within_team"),
                c("se_classical", "se_classical_targets"), c("se_hc3", "se_hc3_targets"),
                c("se_cluster", "se_cr1_targets"), c("sw_p", "sw_p_raw"),
                c("resid_skew", "skew_g1"), c("max_cook", "cook_max"))
  for (pr in pairs) {
    if (!(pr[1] %in% names(s47))) next
    old <- s47[[pr[1]]][1]; now <- getw(pr[2])
    ok <- isTRUE(abs(old - now) <= 1e-6 * max(1e-12, abs(old)))
    cat(sprintf("  %-20s Post 47 %-14s now %-14s %s\n", pr[1], format(signif(old, 7)),
                format(signif(now, 7)), if (ok) "[MATCH]" else "[DIFFERS, check method]"))
  }
}

# ---- 8. SIDE BY SIDE ----------------------------------------------------------
sec("SECTION 8: SIDE BY SIDE (each number belongs to its own fit)")
summ <- rbind(res_w$summary, res_t$summary)
keys <- c("curve_p_fitted_sq", "max_abs_mean_resid_fifth", "bp_p_regressors", "bp_p_fitted",
          "sd_ratio_top_bottom_fifth", "cor_sqrtabs_rstd_fitted", "qq_cor", "n_beyond_2",
          "expected_beyond_2", "sw_p_raw", "cook_max", "n_cook_gt_0.5", "max_leverage",
          "r_within_team", "shuffle_lo_team", "shuffle_hi_team", "shuffle_p_team",
          "r_within_season", "shuffle_p_season")
side <- data.frame(metric = keys,
                   W = vapply(keys, function(m) { v <- summ$value[summ$fit == "W" & summ$metric == m]
                                                  if (length(v)) v[1] else NA_real_ }, numeric(1)),
                   T = vapply(keys, function(m) { v <- summ$value[summ$fit == "T" & summ$metric == m]
                                                  if (length(v)) v[1] else NA_real_ }, numeric(1)),
                   row.names = NULL)
side$W <- signif(side$W, 4); side$T <- signif(side$T, 4)
print(side, row.names = FALSE)
cat("  n: W =", nrow(res_w$rows), "| T =", nrow(res_t$rows),
    "| fitted-value units differ (season points vs points per game); standardized residuals are unitless.\n")

# ---- 9. WRITE -----------------------------------------------------------------
sec("SECTION 9: WRITE")
rows_all   <- rbind(res_w$rows, res_t$rows)
fifths_all <- rbind(res_w$fifths, res_t$fifths)
summ$seed <- SEED; summ$n_perm <- N_PERM
f_rows <- file.path(OUT_DIR, "stats_post48_residuals.csv")
f_fift <- file.path(OUT_DIR, "stats_post48_fifths.csv")
f_summ <- file.path(OUT_DIR, "stats_post48_summary.csv")
utils::write.csv(rows_all, f_rows, row.names = FALSE)
utils::write.csv(fifths_all, f_fift, row.names = FALSE)
utils::write.csv(summ, f_summ, row.names = FALSE)
gate(nrow(utils::read.csv(f_rows)) == W_N + T_N, sprintf("residuals CSV has %d rows", W_N + T_N))
gate(nrow(utils::read.csv(f_fift)) == 10L, "fifths CSV has 10 rows")
gate(nrow(utils::read.csv(f_summ)) == nrow(summ), "summary CSV row count matches")
cat("  Wrote to", OUT_DIR, ":\n   ", basename(f_rows), "\n   ", basename(f_fift),
    "\n   ", basename(f_summ), "\n")
cat("\nALL GATES PASSED\n")
