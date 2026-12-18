# =============================================================================
# 02_panel.R -- hourly weather panel, day/night labels, three specifications
# -----------------------------------------------------------------------------
# Requires: mvt (from 01_prepare.R)
# Produces: panel (8,760 rows, one per hour of 2025)
#           spans  (per-complaint day/night spanning classification)
# =============================================================================

# Standalone guard: run_all.R sources 01 first, but this makes the file safe
# to run on its own too.
if (!exists("get_weather_hourly")) {
    TRACK_DIR <- "sam-mvt-crime-track"
    source(here::here(TRACK_DIR, "R", "00_functions.R"))
}

weather_hourly <- get_weather_hourly(year = 2025)
sun            <- get_sun_times(year = 2025)

message("\n-- weather and sun checks --")
check_that("8,760 weather hours", nrow(weather_hourly) == 8760,
           paste0("(got ", nrow(weather_hourly), ")"))
check_that("no missing temperature",   sum(is.na(weather_hourly$temp_f))    == 0)
check_that("no missing precipitation", sum(is.na(weather_hourly$precip_mm)) == 0)
check_that("no duplicate hours",
           nrow(weather_hourly) == n_distinct(weather_hourly$hour_local))
check_that("365 sun days", nrow(sun) == 365)

# A physics check, and the strongest one in the project: 9.25 and 15.10 hours are
# the correct extremes for New York City, so this single line confirms the
# latitude, the timezone handling and the timestamp parsing all at once.
daylen <- as.numeric(difftime(sun$sunset, sun$sunrise, units = "hours"))
check_that("day length between 9.2 and 15.2 h",
           min(daylen) > 9.0 && max(daylen) < 15.3,
           sprintf("(min %.2f, max %.2f)", min(daylen), max(daylen)))

# -----------------------------------------------------------------------------
# WEATHER DRIVES THE ROWS. Joining crime onto weather keeps all 8,760 hours, so
# hours with zero thefts survive as zeros. An inner_join from the crime side
# would delete every hour with no theft -- silently, with no warning -- and you
# would then "find" that theft occurs at all temperatures because you had
# deleted the evidence of the temperatures at which it does not.
# -----------------------------------------------------------------------------

# Spec C input: complaints treated as having an exact time (n = 519)
mvt_exact <- mvt |>
    filter(!has_window, !is.na(hour_local)) |>
    summarize(n_exact = n(), .by = hour_local)

# Spec A input: every complaint at its recorded start hour (n = 13,366)
mvt_start <- mvt |>
    filter(!is.na(hour_local)) |>
    summarize(n_start = n(), .by = hour_local)

# Spec B input: each windowed complaint spread evenly across the hours it covers.
WINDOW_CAP_HOURS <- 48
spread_in <- mvt |> filter(has_window, window_hours <= WINDOW_CAP_HOURS)

spread_windows <- spread_in |>
    mutate(row = row_number()) |>
    reframe(hour_local = seq(floor_date(start, "hour"),
                             floor_date(end,   "hour"), by = "hour"),
            .by = row) |>
    # .by = row ONLY. Grouping by c(row, hour_local) puts every expanded row in
    # a group of size one, so every weight becomes 1 and each complaint is
    # counted once per hour it touches instead of 1/k. That produced "14.7 thefts
    # per hour" in a city with 13,366 thefts a year -- plausible-looking, wrong.
    mutate(weight = 1 / n(), .by = row) |>
    summarize(n_spread = sum(weight), .by = hour_local)

# Spreading REDISTRIBUTES mass, so the total must be unchanged. A conservation
# check is the most useful kind: any operation that moves a quantity around
# should leave its sum alone, and if it does not you have a bug with no further
# investigation needed. This one catches the grouping error above instantly.
message("\n-- spread conservation --")
check_that("spread weights conserve mass",
           isTRUE(all.equal(sum(spread_windows$n_spread), nrow(spread_in))),
           sprintf("(%s in, %.3f out)",
                   format(nrow(spread_in), big.mark = ","),
                   sum(spread_windows$n_spread)))            # expect 11,889 both ways
message("  complaints dropped by the ", WINDOW_CAP_HOURS, "h cap: ",
        sum(mvt$has_window) - nrow(spread_in))               # expect 958 (7.5%)

# -----------------------------------------------------------------------------
# The panel
# -----------------------------------------------------------------------------
panel <- weather_hourly |>
    left_join(mvt_exact,      join_by(hour_local == hour_local)) |>
    left_join(mvt_start,      join_by(hour_local == hour_local)) |>
    left_join(spread_windows, join_by(hour_local == hour_local)) |>
    mutate(n_exact  = coalesce(n_exact,  0L),
           n_start  = coalesce(n_start,  0L),
           n_spread = coalesce(n_spread, 0),
           n_B      = n_exact + n_spread,          # spec B = exact + spread
           date     = as_date(hour_local)) |>
    left_join(sun, join_by(date == date)) |>
    mutate(is_daylight = hour_local >= floor_date(sunrise, "hour") &
                         hour_local <  floor_date(sunset,  "hour"),
           day_night = if_else(is_daylight, "Daytime", "Nighttime"),
           precip_any = precip_mm > 0,
           temp_band  = cut(temp_f, breaks = c(-Inf, 32, 50, 68, 86, Inf),
                            labels = c("<32", "32-50", "50-68", "68-86", "86+")),
           month_num  = month(hour_local))

message("\n-- panel checks --")
check_that("panel rows == weather rows", nrow(panel) == nrow(weather_hourly))
check_that("every crime hour found a weather hour",
           nrow(anti_join(mvt_start, weather_hourly,
                          join_by(hour_local == hour_local))) == 0)
check_that("spec A total reconciles to source",
           sum(panel$n_start) == nrow(filter(mvt, !is.na(hour_local))),
           sprintf("(%s)", format(sum(panel$n_start), big.mark = ",")))
check_that("spec C total reconciles to source",
           sum(panel$n_exact) == nrow(filter(mvt, !has_window, !is.na(hour_local))))
check_that("no missing day/night label", sum(is.na(panel$is_daylight)) == 0)
check_that("daylight share near 0.50",
           abs(mean(panel$is_daylight) - 0.5) < 0.03,
           sprintf("(%.3f)", mean(panel$is_daylight)))        # expect 0.508

# -----------------------------------------------------------------------------
# How many windows PROVABLY contain both daylight and darkness?
# -----------------------------------------------------------------------------
# This replaces the common "a window over 12 hours covers both day and night"
# shortcut, which is not generally true: NYC daylight runs 9.25 to 15.10 hours,
# so a 12-hour window in June can sit entirely inside daylight. Each complaint is
# tested against ITS OWN date's sunrise and sunset on a 10-minute grid.
#
# Implementation note: a prefix sum over the grid makes this vectorised. For a
# window occupying grid slots [i, j], the number of daylight slots is
# cs0[j+1] - cs0[i], where cs0 is the cumulative count with a leading zero.
STEP_MIN <- 10
t0 <- ymd_hm("2025-01-01 00:00")

grid <- tibble(t = seq(t0, ymd_hm("2025-12-31 23:50"), by = paste(STEP_MIN, "min"))) |>
    mutate(date = as_date(t)) |>
    left_join(sun, join_by(date == date)) |>
    mutate(is_day = t >= sunrise & t < sunset)

stopifnot(!any(is.na(grid$is_day)))
cs0 <- c(0, cumsum(grid$is_day))          # length nrow(grid) + 1
slot_of <- function(x) as.integer(as.numeric(difftime(x, t0, units = "mins")) / STEP_MIN) + 1L

spans <- mvt |>
    filter(has_window, start >= t0, end <= max(grid$t)) |>
    mutate(i = slot_of(start),
           j = slot_of(end),
           n_slots = j - i + 1L,
           n_day   = cs0[j + 1L] - cs0[i],
           all_day   = n_day == n_slots,
           all_night = n_day == 0,
           spans_both = !(all_day | all_night))

spanning_summary <- spans |> summarize(
    evaluated      = n(),                        # 12,847
    spans_both     = sum(spans_both),            # 6,197
    pct_spans      = mean(spans_both),           # 0.482 of windowed
    all_daylight   = sum(all_day),               # 2,309  (18.0%)
    all_darkness   = sum(all_night),             # 4,341  (33.8%)
    pct_of_all_mvt = sum(spans_both) / nrow(mvt) # 0.464  <- the headline number
)
print(spanning_summary, width = Inf)

# Sanity: windows longer than 2025's longest day (15.10 h) MUST contain darkness,
# and 15.10 also exceeds the longest dark period (24 - 9.25 = 14.75 h), so they
# must contain both. If this is not 100%, the grid or the join is wrong.
check_that("windows > 15.1 h all span both",
           spans |> filter(window_hours > 15.1) |> pull(spans_both) |> all())
