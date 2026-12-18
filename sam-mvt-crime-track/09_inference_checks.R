# =============================================================================
# STA 9750 — MVT track | 09: inference checks + "is Step 8 worth keeping?" tests
#
# Run AFTER 01_prepare.R and 02_panel.R in the SAME R session (needs `mvt`,
# `panel`).  06 is NOT required: the quasi-Poisson model is refit here so the
# script stands alone.  Nothing is downloaded; nothing in results/ or figs/ is
# touched.  Outputs go to extensions/results/09_*.csv and are printed.
#
#   Section 1  Clock / daylight consistency  (timezone + DST)        -> 09_1_*
#   Section 2  What the 519 "Spec C" records actually are            -> 09_2_*
#   Section 3  Night/day ratio WITH a model-based CI (month-adjusted)-> 09_3_*
#   Section 4  Cluster-robust (by date) CIs for every contrast       -> 09_4_*
#   Section 5  08A: does timestamp heaping matter for the SQ?        -> 09_5_*
#   Section 6  08C: is the day/night split heterogeneous by place?   -> 09_6_*
#   Section 7  08B: file check only (presentation utility, no stats) -> message
#   Section 8  One-table summary to support the keep/drop decision   -> 09_8_*
#
# Run: source(file.path(TRACK_PATH, "09_inference_checks.R"))
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readr); library(stringr); library(lubridate)
})

stopifnot("09 needs `mvt` and `panel` in memory (run 01 then 02 first)" =
            exists("mvt") && exists("panel"))
stopifnot(nrow(panel) == 8760L,
          all(c("hour_local", "day_night", "n_start", "n_B", "precip_any",
                "month_num", "sunrise", "sunset") %in% names(panel)),
          all(c("start", "hour_local") %in% names(mvt)))

find_track_09 <- function() {
  cands <- c(if (exists("TRACK_PATH")) TRACK_PATH else character(),
             getwd(), file.path(getwd(), "sam-mvt-crime-track"),
             file.path(dirname(getwd()), "sam-mvt-crime-track"))
  cands <- unique(cands[nzchar(cands)])
  ok <- cands[file.exists(file.path(cands, "02_panel.R"))]
  if (!length(ok)) stop("09: cannot find sam-mvt-crime-track; set TRACK_PATH.")
  normalizePath(ok[[1]], mustWork = TRUE)
}
TRACK_09 <- find_track_09()
OUT_09   <- file.path(TRACK_09, "extensions", "results")
dir.create(OUT_09, recursive = TRUE, showWarnings = FALSE)
save_09 <- function(df, name) {
  p <- file.path(OUT_09, paste0("09_", name, ".csv"))
  write_csv(df, p); message("saved: ", basename(p), "  (", nrow(df), " rows)")
  invisible(df)
}
hdr <- function(x) message("\n", strrep("-", 72), "\n", x, "\n", strrep("-", 72))

NIGHT_H <- sum(panel$day_night == "Nighttime")   # 4,312 in the 11-28 run
DAY_H   <- sum(panel$day_night == "Daytime")     # 4,448

# -----------------------------------------------------------------------------
# 1. Clock / daylight consistency.  If every series is local wall-clock time
#    (even when tagged UTC), noon hours must be 100% Daytime and midnight hours
#    0%.  Partial shares are expected ONLY near sunrise/sunset hours.
# -----------------------------------------------------------------------------
hdr("1. Daylight share by clock hour (expect 1 at 10-14h, 0 at 22-03h)")
day_share_by_hour <- panel |>
  mutate(clock_hour = hour(hour_local)) |>
  summarize(hours = n(), day_share = mean(day_night == "Daytime"),
            complaints_A = sum(n_start), .by = clock_hour) |>
  arrange(clock_hour)
print(day_share_by_hour, n = 24)
save_09(day_share_by_hour, "1_day_share_by_clock_hour")

tz_verdict <- with(day_share_by_hour,
                   all(day_share[clock_hour %in% 10:14] == 1) &&
                   all(day_share[clock_hour %in% c(22, 23, 0:3)] == 0))
message("Noon/midnight test passed: ", tz_verdict,
        if (!tz_verdict) "  <-- sun table and panel are NOT on the same clock; stop and fix." else "")

# DST: true local-time series has one 23-hour day (March) and one 25-hour day
# (November).  A fixed-offset series shows 24 rows every day.
rows_per_day <- panel |> count(d = as_date(hour_local), name = "rows") |> filter(rows != 24)
message("Days with != 24 panel rows (DST signature if 2 rows; none = fixed offset): ",
        nrow(rows_per_day))
print(rows_per_day)

sun_range <- panel |>
  summarize(sunrise_min = min(hour(sunrise) + minute(sunrise) / 60),
            sunrise_max = max(hour(sunrise) + minute(sunrise) / 60),
            sunset_min  = min(hour(sunset)  + minute(sunset)  / 60),
            sunset_max  = max(hour(sunset)  + minute(sunset)  / 60))
print(sun_range)   # NYC local: sunrise ~5.4-7.3, sunset ~16.5-20.5 (decimal hours)

# -----------------------------------------------------------------------------
# 2. Composition of the 519 records that have no usable window (Spec C).
#    01's diagnostic: 325 to_time_only + 191 zero-length + 3 unparsed = 519.
#    Column names differ by version, so each piece is computed only if present.
# -----------------------------------------------------------------------------
hdr("2. What are the 519 'Spec C' records?")
no_window <- if ("has_window" %in% names(mvt)) !mvt$has_window else is.na(mvt$window_hours)
c_composition <- tibble(
  piece = c("no usable window (Spec C total)",
            "  zero-length window (truly exact)",
            "  end time present, end date missing (to_time_only)",
            "  end date present, end time missing (to_date_only)",
            "  neither end field",
            "  window failed to parse"),
  n = c(
    sum(no_window),
    if ("window_hours" %in% names(mvt)) sum(no_window & !is.na(mvt$window_hours) & mvt$window_hours == 0) else NA,
    if (all(c("cmplnt_to_dt", "cmplnt_to_tm") %in% names(mvt)))
      sum(no_window & is.na(mvt$cmplnt_to_dt) & !is.na(mvt$cmplnt_to_tm)) else NA,
    if (all(c("cmplnt_to_dt", "cmplnt_to_tm") %in% names(mvt)))
      sum(no_window & !is.na(mvt$cmplnt_to_dt) & is.na(mvt$cmplnt_to_tm)) else NA,
    if (all(c("cmplnt_to_dt", "cmplnt_to_tm") %in% names(mvt)))
      sum(no_window & is.na(mvt$cmplnt_to_dt) & is.na(mvt$cmplnt_to_tm)) else NA,
    if ("window_unparsed" %in% names(mvt)) sum(no_window & mvt$window_unparsed) else NA)
)
print(c_composition)
save_09(c_composition, "2_spec_c_composition")
message("If the zero-length row is far below the total, label Spec C ",
        "'no usable window', not 'exact-time only'.")

# -----------------------------------------------------------------------------
# 3. Night/day ratio with a CI.  Same model as 06 (quasi-Poisson, Spec A integer
#    counts, month fixed effects).  `periodNighttime` is already in that model,
#    so the headline ratio gets the same inferential footing as the weather RRs.
# -----------------------------------------------------------------------------
hdr("3. Month-adjusted night/day and rain/dry rate ratios (model-based CIs)")
model_df <- panel |>
  mutate(period = factor(day_night, levels = c("Daytime", "Nighttime")),
         wet    = factor(if_else(precip_any, "Rain", "Dry"), levels = c("Dry", "Rain")),
         month  = factor(month_num),
         date   = as_date(hour_local))

fit_full  <- glm(n_start ~ period * wet + month, data = model_df, family = quasipoisson(link = "log"))
fit_plain <- glm(n_start ~ period + month,       data = model_df, family = quasipoisson(link = "log"))

contrast_rr <- function(fit, label, terms, V = vcov(fit)) {
  b <- coef(fit); w <- setNames(rep(0, length(b)), names(b))
  stopifnot(all(terms %in% names(w))); w[terms] <- 1
  est <- sum(w * b); se <- sqrt(as.numeric(t(w) %*% V %*% w))
  tibble(comparison = label, rate_ratio = exp(est),
         lower_95 = exp(est - 1.96 * se), upper_95 = exp(est + 1.96 * se),
         std_error = se, ci_includes_1 = lower_95 <= 1 & upper_95 >= 1)
}
CONTRASTS <- list(
  list("Night/day, month-adjusted (no weather terms)",     "periodNighttime",                                  "plain"),
  list("Night/day at dry hours, month-adjusted",           "periodNighttime",                                  "full"),
  list("Night/day at rain hours, month-adjusted",          c("periodNighttime", "periodNighttime:wetRain"),    "full"),
  list("Daytime rain/dry",                                  "wetRain",                                          "full"),
  list("Nighttime rain/dry",                                c("wetRain", "periodNighttime:wetRain"),            "full"),
  list("Interaction: nighttime effect / daytime effect",   "periodNighttime:wetRain",                          "full")
)
run_contrasts <- function(V_full = vcov(fit_full), V_plain = vcov(fit_plain), tag = "model") {
  bind_rows(lapply(CONTRASTS, function(k) {
    f <- if (k[[3]] == "full") fit_full else fit_plain
    V <- if (k[[3]] == "full") V_full else V_plain
    contrast_rr(f, k[[1]], k[[2]], V)
  })) |> mutate(variance = tag, .before = 1)
}
ratios_model <- run_contrasts()
print(ratios_model, width = Inf)
save_09(ratios_model, "3_rate_ratios_model_se")
message("Raw Spec A night/day for reference: ",
        round((sum(panel$n_start[panel$day_night == "Nighttime"]) / NIGHT_H) /
              (sum(panel$n_start[panel$day_night == "Daytime"])   / DAY_H), 3))
message("Dispersion (quasi-Poisson phi), full model: ",
        round(summary(fit_full)$dispersion, 3))

# -----------------------------------------------------------------------------
# 4. Serial dependence.  Adjacent hours are not independent; cluster the
#    variance by calendar date and recompute every contrast.  Point estimates
#    are unchanged by construction; only the intervals move.
# -----------------------------------------------------------------------------
hdr("4. Cluster-robust (by date) intervals")
if (requireNamespace("sandwich", quietly = TRUE)) {
  V_full_cl  <- sandwich::vcovCL(fit_full,  cluster = model_df$date)
  V_plain_cl <- sandwich::vcovCL(fit_plain, cluster = model_df$date)
  ratios_cluster <- run_contrasts(V_full_cl, V_plain_cl, tag = "cluster_by_date")
  ci_compare <- bind_rows(ratios_model, ratios_cluster) |>
    select(variance, comparison, rate_ratio, lower_95, upper_95, ci_includes_1) |>
    arrange(comparison, variance)
  print(ci_compare, width = Inf)
  save_09(ci_compare, "4_rate_ratios_model_vs_cluster")
} else {
  message("Package 'sandwich' not installed: install.packages('sandwich') and re-source to run Section 4.")
  ratios_cluster <- NULL
}

# -----------------------------------------------------------------------------
# 5. 08A — does timestamp heaping matter for the SQ?
#    (a) is the day/night difference in rounding real?  (b) does the night/day
#    ratio survive when only NON-rounded (more precise) starts are used?
# -----------------------------------------------------------------------------
hdr("5. 08A follow-up: heaping vs the night/day finding")
stamps <- mvt |>
  filter(!is.na(start), !is.na(hour_local)) |>
  mutate(clock = format(start, "%H:%M"),
         five  = str_detect(clock, ":[0-5][05]$"),
         sharp = str_detect(clock, ":(00|30)$")) |>
  left_join(panel |> select(hour_local, day_night), by = "hour_local")
stopifnot(!anyNA(stamps$day_night))

# (a) two-proportion test, day vs night, share on 5-minute marks
tab5 <- stamps |> summarize(n = n(), five = sum(five), .by = day_night) |> arrange(day_night)
pt <- prop.test(x = tab5$five, n = tab5$n, correct = FALSE)
heaping_test <- tibble(
  measure = "share of starts on 5-minute marks",
  daytime = tab5$five[tab5$day_night == "Daytime"] / tab5$n[tab5$day_night == "Daytime"],
  nighttime = tab5$five[tab5$day_night == "Nighttime"] / tab5$n[tab5$day_night == "Nighttime"],
  diff_day_minus_night = daytime - nighttime,
  diff_lower_95 = unname(pt$conf.int[1]), diff_upper_95 = unname(pt$conf.int[2]),
  p_value = pt$p.value)
print(heaping_test, width = Inf)
save_09(heaping_test, "5a_heaping_day_vs_night_test")

# (b) night/day hourly ratio by timestamp precision class (same hour denominators)
ratio_by_precision <- stamps |>
  mutate(precision = case_when(sharp ~ "on :00 or :30",
                               five  ~ "other 5-minute mark",
                               TRUE  ~ "not a 5-minute mark (most precise)")) |>
  summarize(complaints = n(),
            night = sum(day_night == "Nighttime"),
            day   = sum(day_night == "Daytime"), .by = precision) |>
  mutate(night_rate = night / NIGHT_H, day_rate = day / DAY_H,
         night_day_ratio = night_rate / day_rate,
         share_of_all = complaints / sum(complaints)) |>
  arrange(desc(complaints))
print(ratio_by_precision, width = Inf)
save_09(ratio_by_precision, "5b_night_day_ratio_by_timestamp_precision")
message("Keep-test for 08A: if the ratio in the 'most precise' class is also > 1 ",
        "and close to 1.7, heaping does not drive the headline.")

# (c) does rounding cluster at particular clock hours? (context only)
heaping_by_hour <- stamps |>
  mutate(clock_hour = hour(start)) |>
  summarize(n = n(), pct_five = mean(five), pct_sharp = mean(sharp), .by = clock_hour) |>
  arrange(clock_hour)
save_09(heaping_by_hour, "5c_heaping_by_clock_hour")

# -----------------------------------------------------------------------------
# 6. 08C — is the day/night split heterogeneous across precincts / boroughs?
#    Uses the complaint's own precinct field.  Borough by standard precinct
#    number ranges (no boundary file).  Hours are citywide, so a borough
#    night/day RATE ratio = (night/day counts) x (DAY_H / NIGHT_H).
# -----------------------------------------------------------------------------
hdr("6. 08C follow-up: heterogeneity of the night share by place")
pct_col <- intersect(c("addr_pct_cd", "precinct", "precinct_id", "pct_cd"), tolower(names(mvt)))
if (!length(pct_col)) {
  message("No precinct field in `mvt`; Section 6 skipped.")
} else {
  pct_col <- names(mvt)[match(pct_col[[1]], tolower(names(mvt)))]
  boro_of <- function(p) case_when(p <= 34 ~ "Manhattan", p <= 52 ~ "Bronx", p <= 94 ~ "Brooklyn",
                                   p <= 115 ~ "Queens", TRUE ~ "Staten Island")
  by_pct <- mvt |>
    transmute(hour_local, precinct = suppressWarnings(as.integer(as.character(.data[[pct_col]])))) |>
    left_join(panel |> select(hour_local, day_night), by = "hour_local") |>
    filter(!is.na(precinct)) |>
    summarize(complaints = n(), night = sum(day_night == "Nighttime"),
              day = sum(day_night == "Daytime"), .by = precinct) |>
    mutate(night_share = night / complaints,
           night_day_rate_ratio = (night / NIGHT_H) / (day / DAY_H),
           borough = boro_of(precinct)) |>
    arrange(desc(complaints))

  by_boro <- by_pct |>
    summarize(precincts = n(), complaints = sum(complaints), night = sum(night), day = sum(day),
              .by = borough) |>
    mutate(share_of_city = complaints / sum(complaints),
           night_share = night / complaints,
           night_day_rate_ratio = (night / NIGHT_H) / (day / DAY_H)) |>
    arrange(desc(complaints))
  print(by_boro, width = Inf)
  save_09(by_boro, "6a_borough_day_night")

  # Chi-square: is night share constant across precincts with >= 30 complaints?
  big <- by_pct |> filter(complaints >= 30)
  chi <- suppressWarnings(chisq.test(as.matrix(big[, c("night", "day")])))
  # Spearman: do busier precincts have a different night share?
  sp <- suppressWarnings(cor.test(by_pct$complaints, by_pct$night_share, method = "spearman"))
  heterogeneity <- tibble(
    test = c("chi-square: night share homogeneous across precincts (>= 30 complaints)",
             "Spearman rho: complaints vs night share (all precincts)"),
    statistic = c(unname(chi$statistic), unname(sp$estimate)),
    df_or_n   = c(unname(chi$parameter), nrow(by_pct)),
    p_value   = c(chi$p.value, sp$p.value),
    precincts_below_50pct_night = sum(by_pct$night_share < 0.5),
    precincts_with_ratio_below_1 = sum(by_pct$night_day_rate_ratio < 1))
  print(heterogeneity, width = Inf)
  save_09(heterogeneity, "6b_precinct_heterogeneity_tests")
  save_09(by_pct, "6c_precinct_day_night_with_borough")
  message("Keep-test for 08C: heterogeneity is real if the chi-square p is tiny AND ",
          "some precincts have rate ratio < 1; it is a context slide either way, not an SQ answer.")
}

# -----------------------------------------------------------------------------
# 7. 08B — presentation utility only.  Nothing to test; confirm the artefact.
# -----------------------------------------------------------------------------
hdr("7. 08B artefact check")
html_08b <- file.path(OUT_09, "08B_month_adjusted_results.html")
message("08B HTML present: ", file.exists(html_08b),
        " | reuse in Quarto with  gt::gt(read_csv('06_month_adjusted_precipitation.csv'))",
        " or htmltools::includeHTML(); the rvest round-trip is a demonstration, not a result.")

# -----------------------------------------------------------------------------
# 8. Decision table: one row per extension, with the computed indicators.
# -----------------------------------------------------------------------------
hdr("8. Keep/drop indicators")
precise <- ratio_by_precision |> filter(str_detect(precision, "most precise"))
decision <- tibble(
  extension = c("08A regex timestamp audit", "08B gt/rvest HTML round-trip", "08C precinct counts"),
  changes_core_number = c(FALSE, FALSE, FALSE),
  new_data_source = c(FALSE, FALSE, FALSE),
  indicator = c(
    sprintf("night/day ratio on most-precise starts = %.3f (n = %d); day-night 5-min gap = %.1f pp (p = %.2g)",
            precise$night_day_ratio, precise$complaints, 100 * heaping_test$diff_day_minus_night, heaping_test$p_value),
    "no statistic; HTML contains all 3 RR strings (08B audit)",
    if (exists("heterogeneity")) sprintf("chi-square p = %.2g; %d precincts with night share < 0.5; borough night share %.2f-%.2f",
            heterogeneity$p_value[1], heterogeneity$precincts_below_50pct_night[1],
            min(by_boro$night_share), max(by_boro$night_share)) else "no precinct field"),
  bears_on_SQ = c("robustness of the night/day finding to recording precision",
                  "reporting format only",
                  "spatial context; links to the team's precinct map"))
print(decision, width = Inf)
save_09(decision, "8_step8_decision_indicators")
message("\n09 complete. Outputs in ", OUT_09)
