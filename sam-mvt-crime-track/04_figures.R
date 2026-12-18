# =============================================================================
# 04_figures.R -- the five figures, written to sam-mvt-crime-track/figs/
# -----------------------------------------------------------------------------
# Requires: mvt, panel, window_by_offense, monthly_ratio
# =============================================================================

library(scales)

if (!exists("TRACK_DIR")) TRACK_DIR <- "sam-mvt-crime-track"
FIG_DIR <- here::here(TRACK_DIR, "figs")
dir.create(FIG_DIR, showWarnings = FALSE, recursive = TRUE)   # BEFORE any ggsave

theme_set(theme_bw(base_size = 12) +
          theme(panel.grid.minor = element_blank(),
                plot.title.position = "plot"))

DARK  <- "grey25"
LIGHT <- "grey65"
ACC   <- "firebrick"

# -----------------------------------------------------------------------------
# Figure 1 -- complaints by hour of recorded start time (all 13,366).
# Built on spec A rather than the 519 exact-time records: 26x the data, and the
# heaping story in 03_results.R applies to both.
# -----------------------------------------------------------------------------
f1 <- mvt |>
    count(hour_of_day) |>
    ggplot(aes(x = hour_of_day, y = n)) +
    geom_col(fill = DARK) +
    scale_x_continuous(breaks = seq(0, 23, 3),
                       labels = \(h) sprintf("%02d:00", h)) +
    scale_y_continuous(labels = comma) +
    labs(x = "Hour of recorded start time (local)", y = "Complaints",
         title = "[WRITE THE TITLE]",
         subtitle = "[WRITE: all 13,366 complaints; 86.6% of start minutes are multiples of five]")
ggsave(file.path(FIG_DIR, "f1_hour_of_day.png"), f1, width = 7, height = 3.4, dpi = 200)

# -----------------------------------------------------------------------------
# Figure 2 -- share of complaints whose window exceeds 12 hours, by offense.
# NOT the share that carries any window: that runs 92.7% to 96.1% across these
# four offences -- a 3.4-point spread with no story in it. Window LENGTH is the
# discriminator, and here it is a 43-fold difference.
# -----------------------------------------------------------------------------
f2 <- window_by_offense |>
    mutate(label = str_to_title(ofns_desc) |> str_replace("Of Motor", "of Motor"),
           label = fct_reorder(label, pct_over_12h)) |>
    ggplot(aes(x = pct_over_12h, y = label)) +
    geom_col(fill = DARK) +
    geom_text(aes(label = percent(pct_over_12h, accuracy = 0.1)),
              hjust = -0.15, size = 3.4) +
    scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.20))) +
    labs(x = "Share of complaints whose occurrence window exceeds 12 hours", y = NULL,
         title = "[WRITE THE TITLE]",
         subtitle = "[WRITE: 2025; contact crimes vs discovery crimes]")
ggsave(file.path(FIG_DIR, "f2_offense_over12h.png"), f2, width = 7, height = 2.8, dpi = 200)

# -----------------------------------------------------------------------------
# Figure 3 -- window-length distribution.
# Two reference lines: 12 h as a practical marker, and 15.1 h, which is 2025's
# longest day -- any window longer than that MUST contain darkness, and since
# 15.1 also exceeds the longest dark period (14.75 h), it must contain both.
# -----------------------------------------------------------------------------
f3 <- mvt |>
    filter(has_window, window_hours <= 72) |>
    ggplot(aes(x = window_hours)) +
    geom_histogram(binwidth = 1, fill = DARK) +
    geom_vline(xintercept = 12,   linetype = "dashed", colour = ACC, linewidth = 0.5) +
    geom_vline(xintercept = 15.1, linetype = "dotted", colour = ACC, linewidth = 0.5) +
    annotate("text", x = 16.5, y = Inf, vjust = 1.6, hjust = 0, colour = ACC, size = 2.9,
             label = "15.1 h = longest day of 2025;\nany longer window must include darkness") +
    scale_x_continuous(breaks = seq(0, 72, 12)) +
    scale_y_continuous(labels = comma) +
    labs(x = "Occurrence-window length (hours)", y = "Complaints",
         title = "[WRITE THE TITLE]",
         subtitle = "[WRITE: n = 12,847; 5.0% exceed 72 h and are not shown]")
ggsave(file.path(FIG_DIR, "f3_window_length.png"), f3, width = 7, height = 3.4, dpi = 200)

# -----------------------------------------------------------------------------
# Figure 4 -- thefts per hour by temperature band and day/night (spec A).
# Labels give thefts OVER exposure hours. An earlier version labelled hours only,
# which made the 86+ nighttime bar read as n = 39 when it rests on 118 thefts --
# a reassuring number that was not the relevant one.
# -----------------------------------------------------------------------------
f4 <- panel |>
    filter(!is.na(temp_band)) |>
    summarize(rate = mean(n_start), thefts = sum(n_start), hours = n(),
              .by = c(day_night, temp_band)) |>
    ggplot(aes(x = temp_band, y = rate, fill = day_night)) +
    geom_col(position = position_dodge(0.8), width = 0.74,
             colour = "white", linewidth = 0.6) +
    geom_text(aes(label = paste0(comma(thefts), " / ", comma(hours), " h")),
              position = position_dodge(0.8), vjust = -0.45, size = 2.3,
              colour = "grey30") +
    scale_fill_grey(start = 0.3, end = 0.72) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.14))) +
    labs(x = "Temperature band (°F)", y = "Thefts per hour", fill = NULL,
         title = "[WRITE THE TITLE]",
         subtitle = "[WRITE: labels are thefts / exposure hours]") +
    theme(legend.position = "bottom")
ggsave(file.path(FIG_DIR, "f4_temperature.png"), f4, width = 7, height = 3.8, dpi = 200)

# -----------------------------------------------------------------------------
# Figure 5 -- the robustness chart. Night exceeds day in all twelve months under
# both assignment rules, which is what rules out the seasonal confound.
# -----------------------------------------------------------------------------
f5 <- monthly_ratio |>
    select(month_num, ratio_A, ratio_B) |>
    pivot_longer(c(ratio_A, ratio_B), names_to = "spec", values_to = "ratio") |>
    mutate(spec = recode(spec,
                         ratio_A = "Spec A — start-time",
                         ratio_B = "Spec B — window-spread")) |>
    ggplot(aes(x = month_num, y = ratio, colour = spec, shape = spec)) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = ACC, linewidth = 0.5) +
    annotate("text", x = 12.3, y = 1.03, hjust = 1, vjust = 0, colour = ACC, size = 2.8,
             label = "no day/night difference") +
    geom_line(linewidth = 0.7) +
    geom_point(size = 2.2) +
    scale_colour_grey(start = 0.2, end = 0.6) +
    scale_x_continuous(breaks = 1:12, labels = month.abb) +
    expand_limits(y = c(0.95, 2.2)) +
    labs(x = "Month of 2025", y = "Night ÷ day theft rate",
         colour = NULL, shape = NULL,
         title = "[WRITE THE TITLE]",
         subtitle = "[WRITE: ratio exceeds 1.0 in all twelve months under both rules]") +
    theme(legend.position = "bottom")
ggsave(file.path(FIG_DIR, "f5_monthly_ratio.png"), f5, width = 7, height = 3.6, dpi = 200)

message("\nfigures written to ", FIG_DIR)
print(list.files(FIG_DIR))

# Titles and subtitles are marked [WRITE]: STA 9750 does not permit generated
# non-code text, and captions are text. Fill them in before the figures are used.
