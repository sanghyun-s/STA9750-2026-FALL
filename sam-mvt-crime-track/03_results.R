# =============================================================================
# 03_results.R -- every result table, written to results/
# -----------------------------------------------------------------------------
# Requires: mvt, panel, spans, window_by_offense
# The console is not a record. Each table lands in results/ so the numbers on the
# slides can be traced back without re-running the pipeline.
# =============================================================================

# Loads the helper functions if this file is run before 01/02 in a fresh session.
# The data objects (mvt, panel, spans) still have to come from 01 and 02.
if (!exists("get_weather_hourly")) {
    TRACK_DIR <- "sam-mvt-crime-track"
    source(here::here(TRACK_DIR, "R", "00_functions.R"))
}

# Provenance, so a future reader knows which pull produced these numbers.
tibble(
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    source       = "data.cityofnewyork.us/resource/qgea-i56i + archive-api.open-meteo.com",
    offense      = MVT,
    year         = 2025L,
    n_complaints = nrow(mvt),
    n_hours      = nrow(panel),
    r_version    = paste(R.version$major, R.version$minor, sep = "."),
    dplyr        = as.character(packageVersion("dplyr")),
    lubridate    = as.character(packageVersion("lubridate"))
) |> save_result("00_provenance")

save_result(window_diagnostic, "01_window_diagnostic")
save_result(window_length,     "02_window_length")
save_result(window_by_offense, "03_window_by_offense")
save_result(spanning_summary,  "04_day_night_spanning")

# -----------------------------------------------------------------------------
# The headline: night vs day under all three assignment rules.
# If they agree, the finding does not depend on the assignment choice. If they
# disagree, the disagreement IS the finding -- either outcome is presentable.
# -----------------------------------------------------------------------------
spec_comparison <- bind_rows(
    panel |> summarize(spec = "A. Start-time (n=13,366)", per_hour = mean(n_start), .by = day_night),
    panel |> summarize(spec = "B. Exact + spread",        per_hour = mean(n_B),     .by = day_night),
    panel |> summarize(spec = "C. Exact-time only (519)", per_hour = mean(n_exact), .by = day_night)
) |>
    pivot_wider(names_from = day_night, values_from = per_hour) |>
    mutate(night_day_ratio = Nighttime / Daytime)
print(spec_comparison, width = Inf)
save_result(spec_comparison, "05_specification_comparison")

# Expected:
#   A. Start-time        Daytime 1.2008   Nighttime 1.8611   ratio 1.55
#   B. Exact + spread    Daytime 1.0302   Nighttime 1.8148   ratio 1.76
#   C. Exact-time only   Daytime 0.0461   Nighttime 0.0728   ratio 1.58

# A Poisson comparison against the pooled rate, for spec A (integer counts).
dn <- panel |> summarize(hours = n(), thefts = sum(n_start), .by = day_night)
lam <- sum(dn$thefts) / sum(dn$hours)
exp_night <- lam * dn$hours[dn$day_night == "Nighttime"]
obs_night <- dn$thefts[dn$day_night == "Nighttime"]
message(sprintf("\nSpec A night excess: observed %s vs %.0f expected, z = %.1f",
                format(obs_night, big.mark = ","), exp_night,
                (obs_night - exp_night) / sqrt(exp_night)))     # expect z = 17.8

# -----------------------------------------------------------------------------
# Seasonal robustness. Temperature is confounded with season, and season with
# daylight length, so the within-month comparison is the control the team
# proposal already committed to ("compare within the same month").
# -----------------------------------------------------------------------------
monthly_ratio <- panel |>
    summarize(rate_A = mean(n_start), rate_B = mean(n_B), hours = n(),
              .by = c(month_num, day_night)) |>
    pivot_wider(names_from = day_night, values_from = c(rate_A, rate_B, hours)) |>
    mutate(ratio_A = rate_A_Nighttime / rate_A_Daytime,
           ratio_B = rate_B_Nighttime / rate_B_Daytime) |>
    arrange(month_num)
print(monthly_ratio |> select(month_num, ratio_A, ratio_B), n = Inf)
save_result(monthly_ratio, "06_monthly_ratio")

message(sprintf("months with night > day: spec A %d/12, spec B %d/12",
                sum(monthly_ratio$ratio_A > 1), sum(monthly_ratio$ratio_B > 1)))
# Expected 12/12 under both. Spec A 1.31-1.86, spec B 1.61-2.08.

# -----------------------------------------------------------------------------
# Temperature. Report the denominator next to every rate -- a rate from 39 hours
# is not comparable to one from 1,363, and a reviewer who sees a rate without an
# n assumes the worst.
# -----------------------------------------------------------------------------
temp_table <- panel |>
    filter(!is.na(temp_band)) |>
    summarize(hours      = n(),
              thefts_A   = sum(n_start),
              rate_A     = mean(n_start),
              thefts_B   = sum(n_B),
              rate_B     = mean(n_B),
              thefts_C   = sum(n_exact),
              rate_C     = mean(n_exact),
              .by = c(day_night, temp_band)) |>
    arrange(day_night, temp_band)
print(temp_table, n = Inf, width = Inf)
save_result(temp_table, "07_temperature")

# -----------------------------------------------------------------------------
# Precipitation -- the interaction the research question actually asks about.
# -----------------------------------------------------------------------------
precip_table <- panel |>
    summarize(hours    = n(),
              thefts_A = sum(n_start), rate_A = mean(n_start),
              thefts_B = sum(n_B),     rate_B = mean(n_B),
              thefts_C = sum(n_exact), rate_C = mean(n_exact),
              .by = c(day_night, precip_any)) |>
    arrange(day_night, precip_any)
print(precip_table, width = Inf)
save_result(precip_table, "08_precipitation")

precip_ratio <- precip_table |>
    summarize(rain_dry_A = rate_A[precip_any] / rate_A[!precip_any],
              rain_dry_B = rate_B[precip_any] / rate_B[!precip_any],
              .by = day_night)
print(precip_ratio, width = Inf)
save_result(precip_ratio, "09_precipitation_ratio")

# Expected (spec B): Daytime 0.906 (-9.4%), Nighttime 0.967 (-3.3%).
# Expected (spec A, integer counts, full sample): 0.985 and 1.001 -- effectively null.
#
# A bootstrap over complaints (2,000 resamples, run separately) put the spec B
# daytime rain/dry ratio at 0.917 [0.855, 0.978] -- excludes 1.0 -- and the night
# ratio at 0.966 [0.910, 1.025] -- includes 1.0. But the INTERACTION (day ratio
# divided by night ratio) came out 0.950 [0.873, 1.029], which also includes 1.0.
# So: rain is associated with a modest reduction in daytime theft; the nighttime
# reduction is not distinguishable from zero; and the DIFFERENCE between them is
# not established. Report it as a directional hypothesis, not a result.

# -----------------------------------------------------------------------------
# Time heaping. Even the "exact" times are estimates.
# -----------------------------------------------------------------------------
heaping <- mvt |>
    mutate(minute = minute(start)) |>
    summarize(n          = n(),
              at_00      = sum(minute == 0),
              at_30      = sum(minute == 30),
              pct_00_30  = mean(minute %in% c(0, 30)),
              pct_mult_5 = mean(minute %% 5 == 0))
print(heaping, width = Inf)
save_result(heaping, "10_time_heaping")
# Expected: 6,214 at :00, 2,378 at :30, 64.3% at either, 86.6% on a multiple of
# five against a 20% chance expectation.

# Reusable inputs for anyone rebuilding a figure without re-running the pipeline.
save_result(mvt |> count(hour_of_day), "11_counts_by_hour")
save_result(mvt |> filter(has_window) |>
                mutate(bucket = cut(window_hours,
                                    breaks = c(0, 1, 3, 6, 12, 24, 48, 168, Inf),
                                    labels = c("0-1h","1-3h","3-6h","6-12h",
                                               "12-24h","24-48h","2-7d","7d+"))) |>
                count(bucket), "12_window_buckets")
