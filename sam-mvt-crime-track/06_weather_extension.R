# STA 9750 MVT | 06: weather/day-night analysis + month-adjusted model
# Run AFTER 01_prepare.R, 02_panel.R, and 05_validation_update.R.
# Does not replace the original result CSVs.

library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

stopifnot(exists("panel"), exists("OUT_05"), nrow(panel) == 8760L)
OUT_06 <- OUT_05
FIGS_06 <- file.path(dirname(OUT_06), "figs")
dir.create(FIGS_06, recursive = TRUE, showWarnings = FALSE)

# 1. Weather-specific rates: preserve hours as exposure denominators.
precip_rates <- panel |>
  select(day_night, precip_any, n_start, n_B) |>
  pivot_longer(c(n_start, n_B), names_to = "spec", values_to = "reports") |>
  summarise(
    hours = n(), reports = sum(reports),
    .by = c(spec, day_night, precip_any)
  ) |>
  mutate(rate_per_hour = reports / hours) |>
  arrange(spec, day_night, precip_any)
write_csv(precip_rates, file.path(OUT_06, "06_precipitation_rates.csv"))
print(precip_rates, width = Inf)

precip_ratio_comparison <- precip_rates |>
  select(spec, day_night, precip_any, rate_per_hour) |>
  pivot_wider(names_from = precip_any, values_from = rate_per_hour,
              names_prefix = "rain_") |>
  mutate(rain_dry_ratio = rain_TRUE / rain_FALSE)
write_csv(precip_ratio_comparison, file.path(OUT_06, "06_rain_dry_ratio.csv"))
print(precip_ratio_comparison, width = Inf)

# 2. Month-stratified weather rates, to spot seasonal dependence.
precip_monthly <- panel |>
  select(month_num, day_night, precip_any, n_start, n_B) |>
  pivot_longer(c(n_start, n_B), names_to = "spec", values_to = "reports") |>
  summarise(hours = n(), reports = sum(reports),
            .by = c(spec, month_num, day_night, precip_any)) |>
  mutate(rate_per_hour = reports / hours)
write_csv(precip_monthly, file.path(OUT_06, "06_precipitation_by_month.csv"))

# 3. An optional inference model for Spec A (integer counts ONLY).
# Quasi-Poisson adjusts variance for overdispersion; coefficients remain
# associations, not causal effects. No independence across adjacent hours is claimed.
model_df <- panel |>
  mutate(
    period = factor(day_night, levels = c("Daytime", "Nighttime")),
    wet = factor(if_else(precip_any, "Rain", "Dry"), levels = c("Dry", "Rain")),
    month = factor(month_num)
  )

weather_fit <- glm(
  n_start ~ period * wet + month,
  data = model_df,
  family = quasipoisson(link = "log")
)

b <- coef(weather_fit)
V <- vcov(weather_fit)

# Exponentiated contrasts: rain effect by period and effect modification.
contrast_rr <- function(label, terms) {
  weights <- setNames(rep(0, length(b)), names(b))
  stopifnot(all(terms %in% names(weights)))
  weights[terms] <- 1
  est <- sum(weights * b)
  se <- sqrt(as.numeric(t(weights) %*% V %*% weights))
  tibble(
    comparison = label,
    rate_ratio = exp(est),
    lower_95 = exp(est - 1.96 * se),
    upper_95 = exp(est + 1.96 * se),
    log_rr = est,
    std_error = se
  )
}

adjusted_precip <- bind_rows(
  contrast_rr("Daytime rain/dry", "wetRain"),
  contrast_rr("Nighttime rain/dry", c("wetRain", "periodNighttime:wetRain")),
  contrast_rr("Interaction: nighttime effect / daytime effect", "periodNighttime:wetRain")
)
write_csv(adjusted_precip, file.path(OUT_06, "06_month_adjusted_precipitation.csv"))
print(adjusted_precip, width = Inf)

# Export the primary descriptive weather chart.
p_precip <- ggplot(precip_rates,
  aes(x = day_night, y = rate_per_hour, fill = precip_any)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  facet_wrap(~ spec, scales = "free_y") +
  scale_fill_discrete(labels = c("Dry", "Rain"), name = "Precipitation") +
  labs(x = NULL, y = "MVT complaints per hour", title = NULL) +
  theme_minimal(base_size = 13)
ggsave(file.path(FIGS_06, "06_precipitation_daynight.png"), p_precip,
       width = 10, height = 5.5, dpi = 180)

message("06 completed: results -> ", OUT_06, "; figure -> ", FIGS_06)
