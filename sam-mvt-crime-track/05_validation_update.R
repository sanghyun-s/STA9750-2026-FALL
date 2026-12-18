# STA 9750 MVT | 05: independent validation + identical-sample sensitivity
# Run AFTER 01_prepare.R and 02_panel.R in the same R session.
# Existing 01-04 scripts and results/figs are NOT overwritten.

library(dplyr)
library(tidyr)
library(lubridate)
library(readr)

required_objects <- c("mvt", "panel", "spans", "WINDOW_CAP_HOURS")
stopifnot(all(vapply(required_objects, exists, logical(1), inherits = TRUE)))

find_track <- function() {
  candidates <- c(
    getwd(),
    if (exists("TRACK_PATH", inherits = TRUE)) get("TRACK_PATH", inherits = TRUE),
    file.path(getwd(), "sam-mvt-crime-track")
  )
  candidates <- unique(candidates)
  ok <- candidates[file.exists(file.path(candidates, "02_panel.R"))]
  if (!length(ok)) stop("Cannot find sam-mvt-crime-track. Set TRACK_PATH to that folder.")
  normalizePath(ok[[1]], mustWork = TRUE)
}

TRACK_ROOT_05 <- find_track()
OUT_05 <- file.path(TRACK_ROOT_05, "extensions", "results")
dir.create(OUT_05, recursive = TRUE, showWarnings = FALSE)

# 1. Fix the summary WITHOUT modifying 02_panel.R.
# The fraction must be computed from the original logical spans_both column.
spanning_corrected <- spans |>
  summarise(
    evaluated = n(),
    pct_spans_tmp = mean(spans_both),
    all_mvt_fraction = sum(spans_both) / nrow(mvt),
    spans_both_tmp = sum(spans_both),
    all_daylight = sum(all_day),
    all_darkness = sum(all_night)
  ) |>
  transmute(
    evaluated,
    spans_both = spans_both_tmp,
    pct_spans = pct_spans_tmp,
    all_daylight,
    all_darkness,
    pct_of_all_mvt = all_mvt_fraction
  )
stopifnot(
  spanning_corrected$spans_both + spanning_corrected$all_daylight +
    spanning_corrected$all_darkness == spanning_corrected$evaluated,
  spanning_corrected$pct_spans >= 0,
  spanning_corrected$pct_spans <= 1
)
write_csv(spanning_corrected, file.path(OUT_05, "05_spanning_corrected.csv"))
print(spanning_corrected, width = Inf)

# 2. Day/night boundary sensitivity: existing floor-of-hour vs hour midpoint.
# Diagnostic only. Both conventions use the same timestamp data.
classified <- bind_rows(
  panel |>
    transmute(method = "Existing hour-floor", day_night, n_start, n_B, n_exact),
  panel |>
    transmute(
      method = "Hour midpoint",
      day_night = if_else(
        hour_local + minutes(30) >= sunrise &
          hour_local + minutes(30) < sunset,
        "Daytime", "Nighttime"
      ),
      n_start, n_B, n_exact
    )
)
method_sensitivity <- classified |>
  pivot_longer(c(n_start, n_B, n_exact), names_to = "spec", values_to = "events") |>
  summarise(hours = n(), events = sum(events), .by = c(method, spec, day_night)) |>
  mutate(rate_per_hour = events / hours) |>
  select(method, spec, day_night, hours, events, rate_per_hour) |>
  pivot_wider(names_from = day_night, values_from = c(hours, events, rate_per_hour)) |>
  mutate(night_day_ratio = rate_per_hour_Nighttime / rate_per_hour_Daytime)
stopifnot(nrow(method_sensitivity) == 6L, all(is.finite(method_sensitivity$night_day_ratio)))
write_csv(method_sensitivity, file.path(OUT_05, "05_daylight_sensitivity.csv"))
print(method_sensitivity, width = Inf)

# 3. Identical-sample A/B comparison.
# B counts only exact-time reports plus windows <= WINDOW_CAP_HOURS.
# Build A from those SAME original complaints before comparing assignment rules.
common_mvt <- mvt |>
  filter(
    !is.na(hour_local),
    !has_window | (has_window & !is.na(window_hours) &
                     window_hours <= WINDOW_CAP_HOURS)
  )

start_common <- common_mvt |>
  count(hour_local, name = "n_A_common")

common_panel <- panel |>
  select(hour_local, day_night, n_B) |>
  left_join(start_common, by = "hour_local") |>
  mutate(n_A_common = coalesce(n_A_common, 0L))

mass_check <- tibble(
  measure = c("Common sample reports", "A common assigned", "B common assigned"),
  value = c(nrow(common_mvt), sum(common_panel$n_A_common), sum(common_panel$n_B))
)
print(mass_check)
stopifnot(
  sum(common_panel$n_A_common) == nrow(common_mvt),
  isTRUE(all.equal(sum(common_panel$n_B), as.numeric(nrow(common_mvt)), tolerance = 1e-7))
)
write_csv(mass_check, file.path(OUT_05, "05_common_mass_check.csv"))

common_sample_comparison <- common_panel |>
  pivot_longer(
    cols = c(n_A_common, n_B),
    names_to = "spec", values_to = "events"
  ) |>
  summarise(hours = n(), events = sum(events), .by = c(spec, day_night)) |>
  mutate(rate_per_hour = events / hours) |>
  select(spec, day_night, hours, events, rate_per_hour) |>
  pivot_wider(names_from = day_night, values_from = c(hours, events, rate_per_hour)) |>
  mutate(
    n_original_complaints = nrow(common_mvt),
    night_day_ratio = rate_per_hour_Nighttime / rate_per_hour_Daytime
  )
write_csv(common_sample_comparison, file.path(OUT_05, "05_common_sample_comparison.csv"))
print(common_sample_comparison, width = Inf)

message("05 completed: outputs saved to ", OUT_05)
