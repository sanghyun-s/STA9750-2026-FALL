# =============================================================================
# 01_prepare.R -- acquire and prepare 2025 motor vehicle theft complaints
# -----------------------------------------------------------------------------
# Produces: mvt (one row per complaint, with occurrence-window fields)
#           offense_windows (four offences, for the cross-offense benchmark)
#
# Expected values from the run of 18 Oct 2026 are in comments. They were also
# reproduced by an independent implementation in Python, so if your numbers
# differ, something changed in the source data -- investigate before continuing.
# =============================================================================

if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
TRACK_DIR <- "sam-mvt-crime-track"
source(here::here(TRACK_DIR, "R", "00_functions.R"))

MVT <- "GRAND LARCENY OF MOTOR VEHICLE"

mvt_raw <- get_nypd_offense(MVT, year = 2025)
message("rows pulled: ", format(nrow(mvt_raw), big.mark = ","))   # expect 13,366

# -----------------------------------------------------------------------------
# Parse. Naive local wall-clock throughout: no timezone is attached anywhere,
# so ymd() + hms() cannot return NA at a DST transition.
# -----------------------------------------------------------------------------
mvt <- mvt_raw |>
    mutate(
        fr_date = as_date(str_sub(cmplnt_fr_dt, 1, 10)),
        to_date = as_date(str_sub(cmplnt_to_dt, 1, 10)),
        fr_time = cmplnt_fr_tm,
        to_time = cmplnt_to_tm,
        start   = ymd(fr_date) + hms(fr_time),

        # complete_window, NOT !is.na(to_time). Every 2025 MVT complaint carries
        # an end TIME (so !is.na(to_time) would be 100%, which reads like a bug);
        # 325 of them have no end DATE, so no window length can be computed.
        complete_window = !is.na(to_date) & !is.na(to_time),
        end = if_else(complete_window, ymd(to_date) + hms(to_time), as_datetime(NA)),

        window_hours = as.numeric(difftime(end, start, units = "hours")),

        # A zero-length window is an exact time recorded twice, not a window.
        has_window = complete_window & !is.na(window_hours) & window_hours > 0,

        hour_local  = floor_date(start, "hour"),
        hour_of_day = hour(start),
        month_num   = month(start)
    )

message("\n-- parse checks --")
check_that("no unparseable start times", sum(is.na(mvt$start)) == 0,
           paste0("(", sum(is.na(mvt$start)), " NA)"))                  # expect 0
check_that("no missing occurrence dates", sum(is.na(mvt$fr_date)) == 0)  # expect 0
check_that("all rows inside 2025",
           all(year(mvt$fr_date) == 2025, na.rm = TRUE))

# -----------------------------------------------------------------------------
# Window diagnostic.
# NOTE the output column names: never reuse an input column name as an output
# name inside summarize(). Later expressions see the new column, so
#   complete_window = sum(complete_window), pct = mean(complete_window)
# makes mean() read the scalar count and return it unchanged -- no error, and a
# meaningless number in the right place.
# -----------------------------------------------------------------------------
window_diagnostic <- mvt |> summarize(
    n                 = n(),                                   # 13,366
    n_complete_window = sum(complete_window),                   # 13,041
    pct_window        = mean(complete_window),                  # 0.9757
    n_has_window      = sum(has_window),                        # 12,847
    pct_has_window    = mean(has_window),                       # 0.9612
    to_time_only      = sum(!is.na(to_time) &  is.na(to_date)), # 325
    to_date_only      = sum( is.na(to_time) & !is.na(to_date)), # 0
    neither           = sum( is.na(to_time) &  is.na(to_date)), # 0
    zero_length       = sum(window_hours == 0, na.rm = TRUE),   # 191
    negative          = sum(window_hours <  0, na.rm = TRUE),   # 0
    window_unparsed   = sum(complete_window & is.na(window_hours))  # 3
)
print(window_diagnostic, width = Inf)

# The negative-window concern (an overnight theft whose end date was never
# advanced) was tested for and does not occur in 2025. Say so on the slide:
# "we checked for end-before-start records and found zero" beats silence.
check_that("no end-before-start records", window_diagnostic$negative == 0)

window_length <- mvt |> filter(has_window) |> summarize(
    n          = n(),                              # 12,847
    median_hrs = median(window_hours),             # 6.17
    p75        = quantile(window_hours, .75),      # 14.0
    p90        = quantile(window_hours, .90),      # 37.0
    p99        = quantile(window_hours, .99),      # 440.5
    max_hrs    = max(window_hours),                # 6,096.1
    over_6h    = mean(window_hours >   6),         # 0.501
    over_12h   = mean(window_hours >  12),         # 0.3055
    over_24h   = mean(window_hours >  24),         # 0.1326
    over_48h   = mean(window_hours >  48),         # 0.0746
    over_7d    = mean(window_hours > 168)          # 0.0228
)
print(window_length, width = Inf)

# -----------------------------------------------------------------------------
# Cross-offense benchmark. Window PRESENCE is near-universal across offences and
# carries no signal; window LENGTH separates contact crimes (a victim was there
# and knows when) from discovery crimes (the loss is found later).
# -----------------------------------------------------------------------------
BENCHMARK_OFFENSES <- c(MVT, "GRAND LARCENY", "ROBBERY", "FELONY ASSAULT")

offense_windows <- get_nypd_offenses(BENCHMARK_OFFENSES, year = 2025) |>
    mutate(start = ymd(as_date(str_sub(cmplnt_fr_dt, 1, 10))) + hms(cmplnt_fr_tm),
           end   = ymd(as_date(str_sub(cmplnt_to_dt, 1, 10))) + hms(cmplnt_to_tm),
           window_hours = as.numeric(difftime(end, start, units = "hours")),
           has_window   = !is.na(window_hours) & window_hours > 0)

window_by_offense <- offense_windows |>
    summarize(n               = n(),
              pct_with_window = mean(has_window),
              median_hrs      = median(window_hours[has_window], na.rm = TRUE),
              pct_over_12h    = mean(window_hours[has_window] > 12, na.rm = TRUE),
              .by = ofns_desc) |>
    arrange(desc(pct_over_12h))
print(window_by_offense, width = Inf)

# Expected:
#   GRAND LARCENY OF MOTOR VEHICLE  13,366   96.1%   6.17 h   30.6%
#   GRAND LARCENY                   45,507   95.7%   1.00 h   27.0%
#   FELONY ASSAULT                  29,474   92.7%   0.167 h   1.72%
#   ROBBERY                         15,024   94.6%   0.167 h   0.71%
# 0.167 h is 10 minutes -- a nominal default, not an expression of uncertainty.
