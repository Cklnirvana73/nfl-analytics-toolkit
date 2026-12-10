################################################################################
# File: stats_posts/scripts/stats_post51_pull.R
# Statistics Series Post 51, Concept 48: R-squared.
#
# Uses the SAME two fits taught in Posts 44 to 50:
#   Fit W  2025 regular season, WRs with 20+ targets (n = 133),
#          season full-PPR points ~ targets.
#          Reads stats_post47_receivers.csv (searched for; see CONFIGURATION).
#   Fit T  2021 to 2025 regular seasons, team-seasons (n = 160),
#          point differential per game ~ offensive EPA/play + defensive EPA/play
#          allowed. Reads stats_post46v2_team_seasons.csv (searched for).
#
# Source check done before writing this script (toolkit HEAD 1b71f2e):
#   R/06 run_regression_analysis() returns summary(lm)$r.squared (line 428):
#     in-sample R-squared, the same quantity computed here.
#   R/11 evaluate_model() reports yardstick::rsq on the holdout (line 1394):
#     that is the SQUARED CORRELATION of truth and prediction, not
#     1 - RSS/TSS (yardstick docs: rsq vs rsq_trad). Section 6 shows the two
#     formulas agree only for least-squares fitted values with an intercept.
#
# Sections (statistics-expert C48 order: definition, what it is not):
#   0 load and reproduce both fits        1 definition, four ways
#   2 symmetry (x on y gives the same R2) 3 range of x, receivers
#   4 range of x, team-seasons            5 one model, five seasons
#   6 two formulas, one condition         7 R2 next to the Post 48 funnel
#   8 write CSVs
#
# Writes, under stats_posts/output/data/ only:
#   stats_post51_summary.csv   one row per fit per metric
#   stats_post51_subsets.csv   one row per subset (Sections 3, 4, 5)
#
# Run from the nfl-analytics-toolkit project root:
#   source(here::here("stats_posts", "scripts", "stats_post51_pull.R"))
# Base R plus here. No randomness, so no seed. Edits no toolkit file.
################################################################################

if (!requireNamespace("here", quietly = TRUE)) {
  stop("Package 'here' is required: install.packages(\"here\")", call. = FALSE)
}

# ---- CONFIGURATION -----------------------------------------------------------
cat("\nProject root (here::here()):", here::here(), "\n")
cat("Working directory           :", getwd(), "\n")
find_input <- function(fname) {
  cands <- c(here::here("output", "data", fname),
             here::here("stats_posts", "output", "data", fname))
  hit <- cands[file.exists(cands)]
  if (length(hit) == 0L) {
    hit <- list.files(here::here(),
                      pattern = paste0("^", gsub(".", "\\.", fname, fixed = TRUE), "$"),
                      recursive = TRUE, full.names = TRUE)
  }
  if (length(hit) == 0L) {
    stop("INPUT NOT FOUND: ", fname, " (searched output/data, stats_posts/output/data, ",
         "and everything under ", here::here(), ")", call. = FALSE)
  }
  if (length(hit) > 1L) cat("  ", fname, "found in", length(hit), "places; using the first\n")
  cat("  input:", hit[1], "\n")
  hit[1]
}
F_W     <- find_input("stats_post47_receivers.csv")
F_T     <- find_input("stats_post46v2_team_seasons.csv")
OUT_DIR <- here::here("stats_posts", "output", "data")

# Fit reproduction targets: these GATE the run (Post 46 to 48 consoles).
W_N     <- 133L
W_SLOPE <- 1.866685
W_INT   <- -9.388933
W_SIGMA <- 21.10717
T_N     <- 160L
T_B_OFF <- 43.64545
T_B_DEF <- -43.96254

# R-squared as printed by stats_post48_pull.R Section 0 on 2026-12-03.
# COMPARED, not gated: the handoff is a claim; this run is the evidence.
W_R2_HANDOFF <- 0.920473
T_R2_HANDOFF <- 0.8875472

# Receiver target cutoffs (inclusive) for Section 3; step 10 so every
# cutoff has its one-step-wider neighbour printed beside it.
W_CUTS   <- seq(20L, 120L, by = 10L)
MIN_ROWS <- 10L   # no subset fit below this many rows

# ---- HELPERS -----------------------------------------------------------------
gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg, call. = FALSE)
  cat("  [PASS] ", msg, "\n", sep = "")
}
show <- function(label, value, digits = 7) {
  cat(sprintf("  %-62s %s\n", label, format(signif(value, digits))))
}
compare <- function(label, now, handoff) {
  ok <- isTRUE(abs(signif(now, 7) - handoff) <= 1e-9)
  cat(sprintf("    vs handoff %-40s %s now %s, handoff %s\n", label,
              if (ok) "[MATCH]" else "[DIFFERS]", format(signif(now, 7)), format(handoff)))
}
sec <- function(title) cat("\n================ ", title, " ================\n", sep = "")
pick_col <- function(df, cands) cands[cands %in% names(df)][1]

# Sums of squares for any truth/prediction pair. Guards a zero TSS.
ss_parts <- function(y, yhat) {
  tss <- sum((y - mean(y))^2)
  rss <- sum((y - yhat)^2)
  list(tss = tss, rss = rss,
       r2_trad = if (tss > 0) 1 - rss / tss else NA_real_,
       r2_cor  = if (stats::sd(y) > 0 && stats::sd(yhat) > 0) stats::cor(y, yhat)^2 else NA_real_,
       rms_mean = sqrt(tss / length(y)),          # typical miss guessing the average
       rms_line = sqrt(rss / length(y)))          # typical miss using the prediction
}

# One subset: refit the same formula, and also score the FULL-SAMPLE line on it.
subset_row <- function(fit_full, data, keep, label, fit_tag, x_for_sd) {
  n_keep <- sum(keep)
  if (n_keep < MIN_ROWS) {
    cat(sprintf("  skip %-28s n = %d (< %d)\n", label, n_keep, MIN_ROWS))
    return(NULL)
  }
  d   <- data[keep, , drop = FALSE]
  ref <- stats::lm(stats::formula(fit_full), data = d)
  y   <- stats::model.response(stats::model.frame(ref))
  fl  <- ss_parts(y, unname(stats::predict(fit_full, newdata = d)))
  data.frame(
    fit = fit_tag, subset = label, n = n_keep,
    x_min = min(x_for_sd[keep]), x_max = max(x_for_sd[keep]),
    sd_x = stats::sd(x_for_sd[keep]),
    sd_y = stats::sd(y),
    refit_r2 = summary(ref)$r.squared,
    refit_sigma = stats::sigma(ref),
    refit_coef_1 = unname(stats::coef(ref)[2]),
    refit_coef_2 = if (length(stats::coef(ref)) > 2) unname(stats::coef(ref)[3]) else NA_real_,
    fullline_r2 = fl$r2_trad,
    fullline_rms = fl$rms_line,
    stringsAsFactors = FALSE)
}
print_subsets <- function(tab) {
  if (is.null(tab) || nrow(tab) == 0L) return(invisible(NULL))
  out <- tab[, setdiff(names(tab), "fit")]
  num <- vapply(out, is.numeric, logical(1))
  out[num] <- lapply(out[num], function(v) signif(v, 4))
  print(out, row.names = FALSE)
}

# ---- 0. LOAD AND REPRODUCE BOTH FITS -----------------------------------------
sec("SECTION 0: LOAD AND REPRODUCE BOTH FITS")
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
t_seas <- pick_col(tt, c("season"))
gate(!is.na(t_seas) && length(unique(tt[[t_seas]])) == 5L, "T: season column present, 5 seasons")

fit_w <- stats::lm(total_points ~ targets, data = w)
fit_t <- stats::lm(point_diff ~ off_epa + def_epa, data = tt)

show("W slope (points per target)", coef(fit_w)[["targets"]])
show("W intercept", coef(fit_w)[["(Intercept)"]])
show("W residual SD", stats::sigma(fit_w))
gate(abs(coef(fit_w)[["targets"]] - W_SLOPE) < 5e-7, "W slope matches console (1.866685)")
gate(abs(coef(fit_w)[["(Intercept)"]] - W_INT) < 5e-7, "W intercept matches console (-9.388933)")
gate(abs(stats::sigma(fit_w) - W_SIGMA) < 5e-6, "W residual SD matches console (21.10717)")

show("T coefficient, offensive EPA/play", coef(fit_t)[["off_epa"]])
show("T coefficient, defensive EPA/play allowed", coef(fit_t)[["def_epa"]])
show("T residual SD (points per game)", stats::sigma(fit_t))
gate(abs(coef(fit_t)[["off_epa"]] - T_B_OFF) < 1e-5, "T offense coefficient matches console (43.64545)")
gate(abs(coef(fit_t)[["def_epa"]] - T_B_DEF) < 1e-5, "T defense coefficient matches console (-43.96254)")

r2_w <- summary(fit_w)$r.squared
r2_t <- summary(fit_t)$r.squared
show("W R-squared (summary.lm)", r2_w)
compare("W R-squared", r2_w, W_R2_HANDOFF)
show("T R-squared (summary.lm)", r2_t)
compare("T R-squared", r2_t, T_R2_HANDOFF)

if (!dir.exists(OUT_DIR)) dir.create(OUT_DIR, recursive = TRUE)
summ <- list()
add <- function(fit, metric, value) summ[[length(summ) + 1L]] <<-
  data.frame(fit = fit, metric = metric, value = value, stringsAsFactors = FALSE)

# ---- 1. DEFINITION, FOUR WAYS ------------------------------------------------
sec("SECTION 1: R-SQUARED = 1 - RSS/TSS, FOUR WAYS")
for (tag in c("W", "T")) {
  fit <- if (tag == "W") fit_w else fit_t
  y   <- stats::model.response(stats::model.frame(fit))
  yh  <- unname(stats::fitted(fit))
  p   <- ss_parts(y, yh)
  cat("\n  [", tag, "] n =", length(y), "\n")
  show("mean of y", mean(y))
  show("TSS: sum of squared misses guessing the mean", p$tss)
  show("RSS: sum of squared misses using the fitted line", p$rss)
  show("RSS / TSS", p$rss / p$tss)
  show("(a) 1 - RSS/TSS", p$r2_trad)
  show("(b) summary(lm)$r.squared", summary(fit)$r.squared)
  show("(c) corr(y, fitted)^2", p$r2_cor)
  show("typical miss guessing the mean, sqrt(TSS/n)", p$rms_mean)
  show("typical miss using the line, sqrt(RSS/n)", p$rms_line)
  show("ratio of typical misses, sqrt(RSS/TSS)", p$rms_line / p$rms_mean)
  show("residual SD, sigma (RSS / (n - k), as in Posts 47 to 50)", stats::sigma(fit))
  show("SD of y (n - 1 divisor)", stats::sd(y))
  gate(abs(p$r2_trad - summary(fit)$r.squared) < 1e-10, paste(tag, ": 1 - RSS/TSS equals summary.lm"))
  gate(abs(p$r2_cor - summary(fit)$r.squared) < 1e-10, paste(tag, ": corr(y, fitted)^2 equals R-squared (OLS with intercept)"))
  gate(abs((p$rms_line / p$rms_mean) - sqrt(1 - p$r2_trad)) < 1e-10,
       paste(tag, ": ratio of typical misses equals sqrt(1 - R-squared)"))
  add(tag, "n", length(y)); add(tag, "tss", p$tss); add(tag, "rss", p$rss)
  add(tag, "r2", p$r2_trad); add(tag, "rms_mean", p$rms_mean); add(tag, "rms_line", p$rms_line)
  add(tag, "sigma", stats::sigma(fit)); add(tag, "sd_y", stats::sd(y))
}
# (d) simple-regression identities, W only
r_xy <- stats::cor(w$targets, w$total_points)
show("\n  [W] (d) r(targets, points)", r_xy)
show("[W] (d) r^2", r_xy^2)
show("[W] (d) slope^2 x var(targets) / var(points)",
     coef(fit_w)[["targets"]]^2 * stats::var(w$targets) / stats::var(w$total_points))
gate(abs(r_xy^2 - r2_w) < 1e-10, "W: r^2 equals R-squared in simple regression")
gate(abs(coef(fit_w)[["targets"]]^2 * stats::var(w$targets) / stats::var(w$total_points) - r2_w) < 1e-10,
     "W: slope^2 x var(x) / var(y) equals R-squared")

# ---- 2. SYMMETRY -------------------------------------------------------------
sec("SECTION 2: SYMMETRY (TARGETS ON POINTS GIVES THE SAME R-SQUARED)")
fit_rev <- stats::lm(targets ~ total_points, data = w)
show("R-squared, points ~ targets", r2_w)
show("R-squared, targets ~ points", summary(fit_rev)$r.squared)
show("product of the two slopes (equals r^2)", coef(fit_w)[["targets"]] * coef(fit_rev)[["total_points"]])
gate(abs(summary(fit_rev)$r.squared - r2_w) < 1e-10, "W: reversing the regression leaves R-squared unchanged")
add("W", "r2_reverse", summary(fit_rev)$r.squared)

# ---- 3. RANGE OF X, RECEIVERS ------------------------------------------------
sec("SECTION 3: SAME MODEL, NARROWER RANGE OF TARGETS (RECEIVERS)")
cat("  refit_* = line refit on the subset; fullline_* = the 133-receiver line scored on the subset.\n")
cat("  sd_x = SD of targets in the subset. fullline_rms = typical miss of the full line there.\n\n")
sub_w <- list()
for (cut in W_CUTS) {
  sub_w[[length(sub_w) + 1L]] <- subset_row(fit_w, w, w$targets >= cut,
                                            sprintf("targets >= %d", cut), "W", w$targets)
}
med_t <- stats::median(w$targets)
show("median targets", med_t)
sub_w[[length(sub_w) + 1L]] <- subset_row(fit_w, w, w$targets <  med_t, "below median (<)",  "W", w$targets)
sub_w[[length(sub_w) + 1L]] <- subset_row(fit_w, w, w$targets <= med_t, "below median (<=)", "W", w$targets)
sub_w[[length(sub_w) + 1L]] <- subset_row(fit_w, w, w$targets >= med_t, "above median (>=)", "W", w$targets)
sub_w[[length(sub_w) + 1L]] <- subset_row(fit_w, w, w$targets >  med_t, "above median (>)",  "W", w$targets)
tab_w <- do.call(rbind, sub_w)
print_subsets(tab_w)
gate(abs(tab_w$refit_r2[tab_w$subset == "targets >= 20"] - r2_w) < 1e-10,
     "W: the targets >= 20 row reproduces the full fit")
gate(all(tab_w$n[tab_w$subset == "below median (<)"] + tab_w$n[tab_w$subset == "above median (>=)"] == W_N),
     "W: the two halves (<, >=) partition all 133 receivers")

# ---- 4. RANGE OF X, TEAM-SEASONS ---------------------------------------------
sec("SECTION 4: SAME MODEL, NARROWER RANGE OF PREDICTIONS (TEAM-SEASONS)")
cat("  Subsets cut on the FITTED value (a function of the two EPA inputs only, never of the\n")
cat("  outcome), so selecting on them does not select on the misses.\n")
cat("  sd_x here = SD of fitted point differential in the subset.\n\n")
yh_t <- unname(stats::fitted(fit_t))
sub_t <- list(subset_row(fit_t, tt, rep(TRUE, nrow(tt)), "all 160", "T", yh_t))
for (mid in c(0.4, 0.5, 0.6)) {
  lo <- (1 - mid) / 2; hi <- 1 - lo
  q  <- stats::quantile(yh_t, c(lo, hi), names = FALSE)
  keep <- yh_t >= q[1] & yh_t <= q[2]
  sub_t[[length(sub_t) + 1L]] <- subset_row(fit_t, tt, keep,
                                            sprintf("middle %d%% of fitted", round(100 * mid)), "T", yh_t)
  sub_t[[length(sub_t) + 1L]] <- subset_row(fit_t, tt, !keep,
                                            sprintf("outer %d%% of fitted", round(100 * (1 - mid))), "T", yh_t)
}
tab_t <- do.call(rbind, sub_t)
print_subsets(tab_t)
gate(abs(tab_t$refit_r2[tab_t$subset == "all 160"] - r2_t) < 1e-10,
     "T: the all-160 row reproduces the full fit")
mid50 <- tab_t[tab_t$subset == "middle 50% of fitted", ]
show("\n  [T] middle 50%: refit R-squared", mid50$refit_r2)
show("[T] middle 50%: refit residual SD", mid50$refit_sigma)
show("[T] middle 50%: full-line R-squared", mid50$fullline_r2)
show("[T] middle 50%: full-line typical miss", mid50$fullline_rms)
show("[T] middle 50%: lowest fitted differential", mid50$x_min)
show("[T] middle 50%: highest fitted differential", mid50$x_max)
show("[T] all 160: lowest fitted differential", min(yh_t))
show("[T] all 160: highest fitted differential", max(yh_t))

# ---- 5. ONE MODEL, FIVE SEASONS ----------------------------------------------
sec("SECTION 5: SAME MODEL FIT SEPARATELY IN EACH SEASON (32 TEAMS EACH)")
sub_s <- list()
for (s in sort(unique(tt[[t_seas]]))) {
  sub_s[[length(sub_s) + 1L]] <- subset_row(fit_t, tt, tt[[t_seas]] == s,
                                            paste("season", s), "T", yh_t)
}
tab_s <- do.call(rbind, sub_s)
print_subsets(tab_s)
gate(all(tab_s$n == 32L), "T: 32 team-seasons in every season")

# ---- 6. TWO FORMULAS, ONE CONDITION ------------------------------------------
sec("SECTION 6: 1 - RSS/TSS vs SQUARED CORRELATION")
cat("  They are equal for least-squares fitted values with an intercept (Section 1).\n")
cat("  Shift every prediction by a constant and they separate: the squared\n")
cat("  correlation (yardstick::rsq, used by R/11 on its holdout) cannot see a\n")
cat("  prediction that is wrong by the same amount for every row.\n\n")
for (tag in c("W", "T")) {
  fit <- if (tag == "W") fit_w else fit_t
  y   <- stats::model.response(stats::model.frame(fit))
  yh  <- unname(stats::fitted(fit))
  shift <- stats::sigma(fit)                      # one typical miss, in units of y
  p0 <- ss_parts(y, yh); p1 <- ss_parts(y, yh + shift)
  cat("  [", tag, "] shift = +1 residual SD =", format(signif(shift, 5)), "\n")
  show("    1 - RSS/TSS, fitted", p0$r2_trad)
  show("    1 - RSS/TSS, fitted + shift", p1$r2_trad)
  show("    corr(y, prediction)^2, fitted", p0$r2_cor)
  show("    corr(y, prediction)^2, fitted + shift", p1$r2_cor)
  gate(abs(p1$r2_cor - p0$r2_cor) < 1e-12, paste(tag, ": squared correlation unchanged by the shift"))
  gate(p1$r2_trad < p0$r2_trad, paste(tag, ": 1 - RSS/TSS falls under the shift"))
  add(tag, "r2_trad_shifted", p1$r2_trad); add(tag, "r2_cor_shifted", p1$r2_cor)
}

# ---- 7. R-SQUARED NEXT TO THE POST 48 FUNNEL ---------------------------------
sec("SECTION 7: A HIGH R-SQUARED NEXT TO A FAILED CONDITION (RECEIVERS)")
yh_w <- unname(stats::fitted(fit_w)); e_w <- unname(stats::residuals(fit_w))
brk  <- stats::quantile(yh_w, probs = seq(0, 1, length.out = 6), names = FALSE)
gate(!anyDuplicated(brk), "W: fifth boundaries of fitted values are distinct")
fifth <- cut(yh_w, breaks = brk, include.lowest = TRUE, labels = FALSE)
f_sd  <- as.vector(tapply(e_w, fifth, stats::sd))
f_n   <- as.vector(table(factor(fifth, levels = 1:5)))
print(data.frame(fifth = 1:5, n = f_n, resid_sd = signif(f_sd, 4)), row.names = FALSE)
gate(f_sd[1] > 0, "W: bottom-fifth residual SD is positive")
spread_ratio <- f_sd[5] / f_sd[1]
aux  <- stats::lm(I(e_w^2) ~ w$targets)
bp   <- length(e_w) * summary(aux)$r.squared
bp_p <- stats::pchisq(bp, 1, lower.tail = FALSE)
show("R-squared", r2_w)
show("residual SD, top fifth / bottom fifth", spread_ratio)
show("Breusch-Pagan (Koenker) statistic, df = 1", bp)
show("Breusch-Pagan p-value", bp_p)
add("W", "spread_ratio_top_bottom", spread_ratio); add("W", "bp_p", bp_p)

# ---- 8. WRITE CSVs -----------------------------------------------------------
sec("SECTION 8: WRITE CSVs")
summ_df <- do.call(rbind, summ)
subs_df <- rbind(tab_w, tab_t, tab_s)
gate(nrow(summ_df) > 0 && nrow(subs_df) > 0, "summary and subset tables are non-empty")
f_sum <- file.path(OUT_DIR, "stats_post51_summary.csv")
f_sub <- file.path(OUT_DIR, "stats_post51_subsets.csv")
utils::write.csv(summ_df, f_sum, row.names = FALSE)
utils::write.csv(subs_df, f_sub, row.names = FALSE)
gate(file.exists(f_sum) && file.exists(f_sub), "both CSVs written")
cat("  ", f_sum, "(", nrow(summ_df), "rows )\n")
cat("  ", f_sub, "(", nrow(subs_df), "rows )\n")
cat("\nDone. Paste everything from 'Project root' down.\n")
