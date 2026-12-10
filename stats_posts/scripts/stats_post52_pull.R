################################################################################
# File: stats_posts/scripts/stats_post52_pull.R
# Statistics Series Post 52, Concept 49: Adjusted R-squared.
#
# One fit, the team rule from Posts 46 and 51:
#   Fit T  2021 to 2025 regular seasons, team-seasons (n = 160),
#          point differential per game ~ offensive EPA/play + defensive EPA/play
#          allowed. Reads stats_post46v2_team_seasons.csv (searched for).
#
# Toolkit anchor: R/06 run_regression_analysis() returns adj_r_squared
# (summary(lm)$adj.r.squared). Its roxygen example compares two nested models
# by the plain R-squared delta. This script runs that comparison with both
# numbers side by side.
#
# Sections:
#   0 load and reproduce the team fit
#   1 the formula three ways (two hand forms, summary.lm, R/06)
#   2 nested ladder on all 160: R-squared delta vs adjusted delta, |t| > 1 rule
#   3 one pure-noise column added to the team rule, many seeded draws
#   4 ten pure-noise columns: all 160 vs one season (32 teams)
#   5 negative adjusted R-squared: where it happens
#   6 write CSVs
#
# Noise columns are rnorm() draws with a fixed seed. They are a built
# demonstration, not football data, and are labeled that way in every line.
#
# Writes, under stats_posts/output/data/ only:
#   stats_post52_ladder.csv    one row per nested model (Section 2)
#   stats_post52_noise.csv     one row per fit size and sample (Sections 3 and 4)
#   stats_post52_summary.csv   one row per headline value
#
# Run from the nfl-analytics-toolkit project root:
#   source(here::here("stats_posts", "scripts", "stats_post52_pull.R"))
# Base R plus here; dplyr, glue, purrr and tibble only to source R/06.
# Reads the CSV above; edits no toolkit file.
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
  if (length(hit) == 0L) stop("INPUT NOT FOUND: ", fname, call. = FALSE)
  if (length(hit) > 1L) cat("  ", fname, "found in", length(hit), "places; using the first\n")
  cat("  input:", hit[1], "\n")
  hit[1]
}
F_T     <- find_input("stats_post46v2_team_seasons.csv")
R06     <- here::here("R", "06_predictive_validation.R")
OUT_DIR <- here::here("stats_posts", "output", "data")
SEED    <- 52L
B_ONE   <- 5000L   # draws for one added noise column (Section 3)
B_SMALL <- 2000L   # draws per season for the 32-team runs (Section 4)
K_MAX   <- 10L     # most noise columns added (Section 4)

# Fit reproduction targets: these GATE the run (Post 46 and Post 48 consoles).
T_N     <- 160L
T_B_OFF <- 43.64545
T_B_DEF <- -43.96254

# ---- HELPERS -----------------------------------------------------------------
gate <- function(ok, msg) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", msg, call. = FALSE)
  cat("  [PASS] ", msg, "\n", sep = "")
}
show <- function(label, value, digits = 7) {
  cat(sprintf("  %-62s %s\n", label, format(signif(value, digits))))
}
sec <- function(title) cat("\n================ ", title, " ================\n", sep = "")

# R-squared, adjusted R-squared and residual SD from y and a predictor matrix
# (intercept added here). p counts predictors, not the intercept.
fit_stats <- function(y, X) {
  X  <- cbind(1, as.matrix(X))
  qx <- qr(X)
  if (qx$rank < ncol(X)) stop("design matrix is rank deficient", call. = FALSE)
  e   <- as.vector(qr.resid(qx, y))
  n   <- length(y); p <- ncol(X) - 1L
  rss <- sum(e^2); tss <- sum((y - mean(y))^2)
  if (tss <= 0 || n - p - 1L <= 0) return(c(r2 = NA, adj = NA, s = NA, rss = rss, tss = tss, n = n, p = p))
  r2  <- 1 - rss / tss
  adj <- 1 - (1 - r2) * (n - 1) / (n - p - 1)
  c(r2 = r2, adj = adj, s = sqrt(rss / (n - p - 1)), rss = rss, tss = tss, n = n, p = p)
}

# ---- 0. LOAD AND REPRODUCE ---------------------------------------------------
sec("SECTION 0: LOAD AND REPRODUCE THE TEAM FIT")
tt <- utils::read.csv(F_T, stringsAsFactors = FALSE)
cat("  columns:", paste(names(tt), collapse = ", "), "\n")
need <- c("team", "season", "point_diff", "off_epa", "def_epa", "off_plays", "def_plays", "games")
gate(all(need %in% names(tt)), paste("T has", paste(need, collapse = ", ")))
gate(nrow(tt) == T_N, "T has 160 team-seasons")
gate(!anyNA(tt[, need]), "no missing values in the columns used")
gate(!anyDuplicated(tt[, c("team", "season")]), "one row per team-season")
show("seasons", length(unique(tt$season)))
show("rows per season (min)", min(table(tt$season)))
show("rows per season (max)", max(table(tt$season)))
show("distinct values of games (constant columns cannot enter a fit)", length(unique(tt$games)))

fit_t <- stats::lm(point_diff ~ off_epa + def_epa, data = tt)
s_t   <- summary(fit_t)
show("T coefficient, offensive EPA/play", coef(fit_t)[["off_epa"]])
show("T coefficient, defensive EPA/play allowed", coef(fit_t)[["def_epa"]])
gate(abs(coef(fit_t)[["off_epa"]] - T_B_OFF) < 1e-5, "T offense coefficient matches console (43.64545)")
gate(abs(coef(fit_t)[["def_epa"]] - T_B_DEF) < 1e-5, "T defense coefficient matches console (-43.96254)")
show("T R-squared (summary.lm)", s_t$r.squared)
show("T adjusted R-squared (summary.lm)", s_t$adj.r.squared)
show("T residual SD (summary.lm sigma)", s_t$sigma)

# ---- 1. THE FORMULA THREE WAYS -----------------------------------------------
sec("SECTION 1: THE FORMULA THREE WAYS")
n  <- nrow(tt); p <- 2L
y  <- tt$point_diff
rss <- sum(residuals(fit_t)^2); tss <- sum((y - mean(y))^2)
r2  <- 1 - rss / tss
adj_a <- 1 - (1 - r2) * (n - 1) / (n - p - 1)
adj_b <- 1 - (rss / (n - p - 1)) / (tss / (n - 1))
show("n", n); show("p (predictors, not counting the intercept)", p)
show("RSS (squared misses, the rule)", rss)
show("TSS (squared misses, the average guess)", tss)
show("n - 1 (pieces of information left after the average)", n - 1)
show("n - p - 1 (pieces left after the rule)", n - p - 1)
show("RSS / (n - p - 1)  (average squared miss per leftover piece, rule)", rss / (n - p - 1))
show("TSS / (n - 1)      (average squared miss per leftover piece, average)", tss / (n - 1))
show("ratio of those two", (rss / (n - p - 1)) / (tss / (n - 1)))
show("R-squared, 1 - RSS/TSS", r2)
show("adjusted, 1 - (1 - R2)(n - 1)/(n - p - 1)", adj_a)
show("adjusted, 1 - [RSS/(n-p-1)] / [TSS/(n-1)]", adj_b)
show("fee: R-squared minus adjusted", r2 - adj_a)
show("stretch factor (n - 1)/(n - p - 1)", (n - 1) / (n - p - 1))
gate(abs(adj_a - s_t$adj.r.squared) < 1e-12 && abs(adj_b - s_t$adj.r.squared) < 1e-12,
     "both hand forms equal summary.lm adj.r.squared")

if (file.exists(R06) && all(vapply(c("dplyr", "glue", "purrr", "tibble"), requireNamespace,
                                   logical(1), quietly = TRUE))) {
  suppressPackageStartupMessages({ library(dplyr); library(glue); library(purrr); library(tibble) })
  ok_src <- tryCatch({ source(R06); TRUE },
                     error = function(err) { cat("  source(R06) failed:", conditionMessage(err), "\n"); FALSE })
  gate(ok_src && exists("run_regression_analysis"), "R/06 sourced, run_regression_analysis() found")
  tr <- data.frame(player_id = tt$team, season = tt$season, off_epa = tt$off_epa, def_epa = tt$def_epa)
  te <- data.frame(player_id = tt$team, season = tt$season, point_diff = tt$point_diff)
  tk <- run_regression_analysis(train_stats = tr, test_stats = te,
                                predictors = c("off_epa", "def_epa"), outcome = "point_diff")
  show("R/06 summary$r_squared", tk$summary$r_squared)
  show("R/06 summary$adj_r_squared", tk$summary$adj_r_squared)
  show("R/06 sample_size", tk$sample_size)
  gate(tk$sample_size == n, "R/06 used all 160 team-seasons")
  gate(abs(tk$summary$adj_r_squared - s_t$adj.r.squared) < 1e-12,
       "R/06 adj_r_squared equals summary.lm adj.r.squared")
} else {
  stop("R/06 or dplyr/glue/purrr/tibble not available; the toolkit anchor cannot be checked", call. = FALSE)
}

# ---- 2. NESTED LADDER --------------------------------------------------------
sec("SECTION 2: NESTED LADDER, ALL 160 TEAM-SEASONS")
cat("  Each step adds one column already in the file. off_plays and def_plays are\n")
cat("  season totals of offensive plays run and defensive plays faced.\n")
ladder_def <- list(
  M0 = "off_epa",
  M1 = c("off_epa", "def_epa"),
  M2 = c("off_epa", "def_epa", "off_plays"),
  M3 = c("off_epa", "def_epa", "off_plays", "def_plays")
)
ladder <- data.frame()
prev <- NULL
for (nm in names(ladder_def)) {
  cols <- ladder_def[[nm]]
  f    <- stats::reformulate(cols, response = "point_diff")
  m    <- stats::lm(f, data = tt); sm <- summary(m)
  added <- if (is.null(prev)) NA_character_ else setdiff(cols, ladder_def[[prev]])
  t_add <- if (is.na(added)) NA_real_ else sm$coefficients[added, "t value"]
  row <- data.frame(model = nm, predictors = paste(cols, collapse = " + "), p = length(cols),
                    n = nrow(tt), r2 = sm$r.squared, adj = sm$adj.r.squared,
                    resid_sd = sm$sigma, added = added, t_added = t_add)
  ladder <- rbind(ladder, row)
  prev <- nm
}
ladder$d_r2  <- c(NA, diff(ladder$r2))
ladder$d_adj <- c(NA, diff(ladder$adj))
for (i in seq_len(nrow(ladder))) {
  cat(sprintf("  %s  p=%d  R2 %.6f  adj %.6f  resid SD %.4f", ladder$model[i], ladder$p[i],
              ladder$r2[i], ladder$adj[i], ladder$resid_sd[i]))
  if (!is.na(ladder$added[i])) {
    cat(sprintf("  | added %-9s t %+.4f  R2 delta %+.6f  adj delta %+.6f",
                ladder$added[i], ladder$t_added[i], ladder$d_r2[i], ladder$d_adj[i]))
  }
  cat("\n")
}
steps <- !is.na(ladder$added)
gate(all(ladder$d_r2[steps] >= -1e-12), "R-squared never fell when a column was added")
clear <- steps & abs(abs(ladder$t_added) - 1) > 1e-8
gate(all((ladder$d_adj[clear] > 0) == (abs(ladder$t_added[clear]) > 1)),
     "adjusted R-squared rose exactly at the steps where |t| of the added column > 1")
m3 <- summary(stats::lm(point_diff ~ off_epa + def_epa + off_plays + def_plays, data = tt))
show("M3 t, off_plays", m3$coefficients["off_plays", "t value"])
show("M3 t, def_plays", m3$coefficients["def_plays", "t value"])
show("corr(def_plays, point_diff)", stats::cor(tt$def_plays, tt$point_diff))
show("corr(off_plays, point_diff)", stats::cor(tt$off_plays, tt$point_diff))

# ---- 3. ONE NOISE COLUMN, MANY DRAWS -----------------------------------------
sec("SECTION 3: ONE PURE-NOISE COLUMN ADDED TO THE TEAM RULE (BUILT DEMO)")
set.seed(SEED)
base_x <- as.matrix(tt[, c("off_epa", "def_epa")])
base   <- fit_stats(y, base_x)
one <- t(vapply(seq_len(B_ONE), function(b) {
  z  <- stats::rnorm(n)
  fs <- fit_stats(y, cbind(base_x, z))
  tz <- summary(stats::lm(y ~ base_x + z))$coefficients["z", "t value"]
  c(fs[c("r2", "adj")], t = tz)
}, numeric(3)))
d_r2  <- one[, "r2"] - base[["r2"]]
d_adj <- one[, "adj"] - base[["adj"]]
show("draws", B_ONE)
show("share of draws where R-squared rose", mean(d_r2 > 0))
show("share of draws where adjusted R-squared rose", mean(d_adj > 0))
show("share of draws with |t| > 1", mean(abs(one[, "t"]) > 1))
show("theory: P(|t| > 1), t with n - p - 2 = 156 df", 2 * stats::pt(-1, df = n - p - 2))
show("average R-squared gain from one noise column", mean(d_r2))
show("theory: (1 - R2_base) / (n - p - 1)", (1 - base[["r2"]]) / (n - p - 1))
show("average adjusted R-squared change", mean(d_adj))
show("largest R-squared gain in any draw", max(d_r2))
show("first draw: R-squared", one[1, "r2"])
show("first draw: adjusted R-squared", one[1, "adj"])
show("first draw: t of the noise column", one[1, "t"])
gate(all(d_r2 > 0), "R-squared rose in every draw")
cl <- abs(abs(one[, "t"]) - 1) > 1e-8
gate(all((d_adj[cl] > 0) == (abs(one[cl, "t"]) > 1)), "adjusted rose exactly when |t| > 1, every draw")

# ---- 4. TEN NOISE COLUMNS: 160 ROWS VS 32 ROWS -------------------------------
sec("SECTION 4: UP TO TEN PURE-NOISE COLUMNS, ALL 160 VS ONE SEASON (BUILT DEMO)")
noise_rows <- data.frame()
run_k <- function(yv, Xb, B, sample_lab) {
  nn <- length(yv)
  res <- array(NA_real_, dim = c(B, K_MAX + 1L, 2L))
  for (b in seq_len(B)) {
    Z <- matrix(stats::rnorm(nn * K_MAX), nn, K_MAX)
    for (k in 0:K_MAX) {
      X  <- if (k == 0L) Xb else cbind(Xb, Z[, seq_len(k), drop = FALSE])
      fs <- fit_stats(yv, X)
      res[b, k + 1L, ] <- fs[c("r2", "adj")]
    }
  }
  data.frame(sample = sample_lab, n = nn, k_noise = 0:K_MAX, p = ncol(Xb) + 0:K_MAX,
             mean_r2 = colMeans(res[, , 1]), mean_adj = colMeans(res[, , 2]),
             share_adj_below_base = colMeans(res[, , 2] < res[, 1, 2]))
}
set.seed(SEED + 1L)
all160 <- run_k(y, base_x, 500L, "all 160")
noise_rows <- rbind(noise_rows, all160)
for (s in sort(unique(tt$season))) {
  ts <- tt[tt$season == s, ]
  rs <- run_k(ts$point_diff, as.matrix(ts[, c("off_epa", "def_epa")]), B_SMALL, paste("season", s))
  noise_rows <- rbind(noise_rows, rs)
}
pooled32 <- stats::aggregate(cbind(mean_r2, mean_adj, share_adj_below_base) ~ k_noise,
                             data = noise_rows[grepl("^season", noise_rows$sample), ], FUN = mean)
cat("\n  All 160 (500 draws each). Columns: k noise, mean R2, mean adjusted\n")
for (i in seq_len(nrow(all160))) {
  cat(sprintf("   k=%2d  R2 %.4f  adj %.4f\n", all160$k_noise[i], all160$mean_r2[i], all160$mean_adj[i]))
}
cat("\n  One season, 32 teams (average of the five seasons, 2000 draws each)\n")
for (i in seq_len(nrow(pooled32))) {
  cat(sprintf("   k=%2d  R2 %.4f  adj %.4f  share of draws with adj below k=0: %.3f\n",
              pooled32$k_noise[i], pooled32$mean_r2[i], pooled32$mean_adj[i],
              pooled32$share_adj_below_base[i]))
}
cat("\n  Per season at k = 0 and k = 10\n")
for (s in sort(unique(tt$season))) {
  r <- noise_rows[noise_rows$sample == paste("season", s), ]
  cat(sprintf("   %d  k=0: R2 %.4f adj %.4f | k=10: R2 %.4f adj %.4f\n", s,
              r$mean_r2[1], r$mean_adj[1], r$mean_r2[K_MAX + 1], r$mean_adj[K_MAX + 1]))
}
show("32 teams: R-squared gain from 10 noise columns", pooled32$mean_r2[K_MAX + 1] - pooled32$mean_r2[1])
show("32 teams: adjusted change from 10 noise columns", pooled32$mean_adj[K_MAX + 1] - pooled32$mean_adj[1])
show("160 rows: R-squared gain from 10 noise columns", all160$mean_r2[K_MAX + 1] - all160$mean_r2[1])
show("160 rows: adjusted change from 10 noise columns", all160$mean_adj[K_MAX + 1] - all160$mean_adj[1])
show("32 teams, p = 12: stretch factor (n - 1)/(n - p - 1)", 31 / (32 - 12 - 1))
show("160 rows, p = 12: stretch factor (n - 1)/(n - p - 1)", 159 / (160 - 12 - 1))

# ---- 5. NEGATIVE ADJUSTED R-SQUARED ------------------------------------------
sec("SECTION 5: WHERE ADJUSTED R-SQUARED GOES NEGATIVE")
cat("  Negative exactly when R2 < p/(n - 1).\n")
neg <- data.frame()
for (s in sort(unique(tt$season))) {
  ts <- tt[tt$season == s, ]
  for (cols in list("off_plays", "def_plays", c("off_plays", "def_plays"))) {
    fs <- fit_stats(ts$point_diff, as.matrix(ts[, cols, drop = FALSE]))
    neg <- rbind(neg, data.frame(sample = paste("season", s), predictors = paste(cols, collapse = " + "),
                                 n = fs[["n"]], p = fs[["p"]], r2 = fs[["r2"]], adj = fs[["adj"]],
                                 threshold = fs[["p"]] / (fs[["n"]] - 1)))
  }
}
for (i in seq_len(nrow(neg))) {
  cat(sprintf("   %s  %-21s R2 %.4f  adj %+.4f  p/(n-1) %.4f%s\n", neg$sample[i], neg$predictors[i],
              neg$r2[i], neg$adj[i], neg$threshold[i], if (neg$adj[i] < 0) "  NEGATIVE" else ""))
}
gate(all((neg$adj < 0) == (neg$r2 < neg$threshold)), "negative exactly when R2 < p/(n - 1)")
set.seed(SEED + 2L)
pure <- t(vapply(seq_len(B_SMALL), function(b) {
  fs <- fit_stats(stats::rnorm(32), matrix(stats::rnorm(32 * 5), 32, 5)); fs[c("r2", "adj")]
}, numeric(2)))
show("pure noise, n = 32, p = 5: average R-squared", mean(pure[, 1]))
show("theory p/(n - 1) = 5/31", 5 / 31)
show("pure noise, n = 32, p = 5: average adjusted", mean(pure[, 2]))
show("pure noise, n = 32, p = 5: share with adjusted below 0", mean(pure[, 2] < 0))

# ---- 6. WRITE CSVs -----------------------------------------------------------
sec("SECTION 6: WRITE CSVs")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)
summary_rows <- data.frame(
  item = c("n", "p", "rss", "tss", "r2", "adj", "resid_sd", "fee",
           "share_r2_rose_one_noise", "share_adj_rose_one_noise", "theory_p_abs_t_gt_1",
           "mean_r2_gain_one_noise", "r2_gain_10_noise_32", "adj_change_10_noise_32",
           "r2_gain_10_noise_160", "adj_change_10_noise_160",
           "pure_noise_32_mean_r2", "pure_noise_32_mean_adj", "pure_noise_32_share_neg"),
  value = c(n, p, rss, tss, r2, adj_a, s_t$sigma, r2 - adj_a,
            mean(d_r2 > 0), mean(d_adj > 0), 2 * stats::pt(-1, df = n - p - 2),
            mean(d_r2), pooled32$mean_r2[K_MAX + 1] - pooled32$mean_r2[1],
            pooled32$mean_adj[K_MAX + 1] - pooled32$mean_adj[1],
            all160$mean_r2[K_MAX + 1] - all160$mean_r2[1],
            all160$mean_adj[K_MAX + 1] - all160$mean_adj[1],
            mean(pure[, 1]), mean(pure[, 2]), mean(pure[, 2] < 0)))
f1 <- file.path(OUT_DIR, "stats_post52_ladder.csv")
f2 <- file.path(OUT_DIR, "stats_post52_noise.csv")
f3 <- file.path(OUT_DIR, "stats_post52_summary.csv")
utils::write.csv(ladder, f1, row.names = FALSE)
utils::write.csv(noise_rows, f2, row.names = FALSE)
utils::write.csv(summary_rows, f3, row.names = FALSE)
gate(nrow(utils::read.csv(f1)) == nrow(ladder), paste("wrote", basename(f1), "rows:", nrow(ladder)))
gate(nrow(utils::read.csv(f2)) == nrow(noise_rows), paste("wrote", basename(f2), "rows:", nrow(noise_rows)))
gate(nrow(utils::read.csv(f3)) == nrow(summary_rows), paste("wrote", basename(f3), "rows:", nrow(summary_rows)))

cat("\nDONE. Every gate passed. Paste this whole console into chat.\n")
