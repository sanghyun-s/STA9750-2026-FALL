# STA 9750 MVT | 07: graph-ready results for a 1-2 slide presentation
# Run AFTER 05 and 06. Creates only separate extension figures/tables.

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

stopifnot(exists("OUT_05"), exists("FIGS_06"))

common <- read_csv(file.path(OUT_05, "05_common_sample_comparison.csv"), show_col_types = FALSE)
sensitivity <- read_csv(file.path(OUT_05, "05_daylight_sensitivity.csv"), show_col_types = FALSE)
precip <- read_csv(file.path(OUT_05, "06_rain_dry_ratio.csv"), show_col_types = FALSE)

# Show full-sample Spec A/B vs common-sample A/B explicitly, not as interchangeable groups.
timing_summary <- bind_rows(
  sensitivity |>
    filter(method == "Existing hour-floor", spec %in% c("n_start", "n_B")) |>
    transmute(analysis = if_else(spec == "n_start", "A / all complaints", "B / capped windows"),
              sample = if_else(spec == "n_start", "Full", "Capped"),
              ratio = night_day_ratio),
  common |>
    transmute(analysis = if_else(spec == "n_A_common", "A / same eligible complaints", "B / same eligible complaints"),
              sample = "Matched A/B", ratio = night_day_ratio)
)
write_csv(timing_summary, file.path(OUT_05, "07_timing_summary_for_slides.csv"))
print(timing_summary, width = Inf)

p_timing <- ggplot(timing_summary,
  aes(x = reorder(analysis, ratio), y = ratio, fill = sample)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  coord_flip() +
  labs(x = NULL, y = "Night / day complaints per hour", title = NULL) +
  theme_minimal(base_size = 13)
ggsave(file.path(FIGS_06, "07_timing_sensitivity.png"), p_timing,
       width = 10, height = 5.2, dpi = 180)

p_rain <- ggplot(precip,
  aes(x = day_night, y = rain_dry_ratio, fill = spec)) +
  geom_col(position = "dodge", width = 0.7) +
  geom_hline(yintercept = 1, linetype = "dashed") +
  labs(x = NULL, y = "Rain / dry hourly complaint-rate ratio", title = NULL) +
  theme_minimal(base_size = 13)
ggsave(file.path(FIGS_06, "07_precipitation_ratio.png"), p_rain,
       width = 9, height = 5.2, dpi = 180)

message("07 completed: slide-ready figures are in ", FIGS_06)
