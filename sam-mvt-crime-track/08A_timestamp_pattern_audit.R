# =============================================================================
# STA 9750 — Optional Lecture 10 Extension 08A
# TIME-STAMP PATTERN AUDIT: stringr / regex / tidyverse
# Two steps: (1) independent timestamp-pattern audit; (2) graphics + saved CSVs.
# Prerequisite: source 01_prepare.R and 02_panel.R in the SAME R Console session.
# DO NOT rerun 01-07 automatically. This file never downloads external data.
# It does not modify mvt, panel, data/, results/, or figs/.
# Run: source(file.path(TRACK_PATH, "08A_timestamp_pattern_audit.R"))
# =============================================================================

required_08A <- c("dplyr", "stringr", "readr", "ggplot2", "scales")
missing_08A <- required_08A[!vapply(required_08A, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_08A)) {
  stop("08A missing R packages: ", paste(missing_08A, collapse = ", "),
       ". Install using install.packages(c(",
       paste(sprintf('"%s"', missing_08A), collapse = ", "), "))")
}

find_track_08A <- function() {
  candidates <- c(
    if (exists("TRACK_PATH", envir = .GlobalEnv)) get("TRACK_PATH", envir = .GlobalEnv) else character(),
    getwd(),
    file.path(getwd(), "sam-mvt-crime-track"),
    file.path(dirname(getwd()), "sam-mvt-crime-track")
  )
  candidates <- unique(candidates[nzchar(candidates)])
  good <- candidates[file.exists(file.path(candidates, "02_panel.R"))]
  if (!length(good)) stop("08A: project folder not found. Set TRACK_PATH to sam-mvt-crime-track.")
  normalizePath(good[[1]], mustWork = TRUE)
}

TRACK_ROOT_08A <- find_track_08A()
RESULT_DIR_08A <- file.path(TRACK_ROOT_08A, "extensions", "results")
FIG_DIR_08A <- file.path(TRACK_ROOT_08A, "extensions", "figs")
dir.create(RESULT_DIR_08A, recursive = TRUE, showWarnings = FALSE)
dir.create(FIG_DIR_08A, recursive = TRUE, showWarnings = FALSE)

if (!exists("mvt", envir = .GlobalEnv) || !exists("panel", envir = .GlobalEnv)) {
  stop("08A needs mvt and panel in the Console. Run 01_prepare.R then 02_panel.R first.")
}
stopifnot(all(c("start", "hour_local") %in% names(mvt)))
stopifnot(all(c("hour_local", "day_night") %in% names(panel)))
stopifnot(!anyDuplicated(panel$hour_local))

# STEP A1: Use regular expressions on recorded HH:MM strings.
# Strings with minutes 00, 05, ..., 55 match the first expression.
# This audits recorded start timestamps, not the true moment of the theft.
TIMESTAMP_RECORDS_08A <- mvt |>
  dplyr::filter(!is.na(start), !is.na(hour_local)) |>
  dplyr::mutate(
    clock_text = format(start, "%H:%M"),
    at_five_min = stringr::str_detect(clock_text, ":[0-5][05]$"),
    at_00_or_30 = stringr::str_detect(clock_text, ":(00|30)$")
  ) |>
  dplyr::left_join(
    panel |> dplyr::select(hour_local, day_night),
    by = "hour_local"
  )

if (anyNA(TIMESTAMP_RECORDS_08A$day_night)) {
  stop("08A: records without a day/night label. Check timestamp-to-panel join.")
}

TIMESTAMP_SUMMARY_08A <- TIMESTAMP_RECORDS_08A |>
  dplyr::summarise(
    complaints = dplyr::n(),
    n_five_min = sum(at_five_min),
    pct_five_min = mean(at_five_min),
    n_00_or_30 = sum(at_00_or_30),
    pct_00_or_30 = mean(at_00_or_30),
    .by = day_night
  ) |>
  dplyr::arrange(day_night)

TIMESTAMP_TOTAL_08A <- TIMESTAMP_RECORDS_08A |>
  dplyr::summarise(
    complaints = dplyr::n(),
    n_five_min = sum(at_five_min),
    pct_five_min = mean(at_five_min),
    n_00_or_30 = sum(at_00_or_30),
    pct_00_or_30 = mean(at_00_or_30)
  )

stopifnot(sum(TIMESTAMP_SUMMARY_08A$complaints) == nrow(TIMESTAMP_RECORDS_08A))
# Independent arithmetic check: regex vs numeric minute extraction.
stopifnot(identical(
  as.logical(TIMESTAMP_RECORDS_08A$at_five_min),
  as.logical(as.integer(substr(TIMESTAMP_RECORDS_08A$clock_text, 4, 5)) %% 5L == 0L)
))

readr::write_csv(TIMESTAMP_SUMMARY_08A,
                 file.path(RESULT_DIR_08A, "08A_timestamp_by_daynight.csv"))
readr::write_csv(TIMESTAMP_TOTAL_08A,
                 file.path(RESULT_DIR_08A, "08A_timestamp_overall.csv"))

message("\n08A STEP 1 — Day/night timestamp heaping")
print(TIMESTAMP_SUMMARY_08A, width = Inf)
message("08A overall: ", nrow(TIMESTAMP_RECORDS_08A), " usable timestamps; 5-minute share = ",
        round(100 * TIMESTAMP_TOTAL_08A$pct_five_min[[1]], 2), "%")
message("Historical reference is approximately 86.6%; differences require checking records/time handling.")

# STEP A2: Visualize data quality WITHOUT changing analysis counts.
P_TIMESTAMP_08A <- ggplot2::ggplot(
  TIMESTAMP_SUMMARY_08A,
  ggplot2::aes(x = day_night, y = pct_five_min)
) +
  ggplot2::geom_col(fill = "#397CAC", width = 0.65) +
  ggplot2::geom_text(
    ggplot2::aes(label = scales::percent(pct_five_min, accuracy = 0.1)),
    vjust = -0.5, size = 4.5
  ) +
  ggplot2::scale_y_continuous(labels = scales::label_percent(),
                              limits = c(0, 1.07)) +
  ggplot2::labs(x = NULL, y = "Share of recorded starts",
                title = "Five-minute timestamp heaping by day/night",
                subtitle = "2025 NYPD MVT complaint records; descriptive data-quality check") +
  ggplot2::theme_minimal(base_size = 13)

GG_08A <- file.path(FIG_DIR_08A, "08A_timestamp_heaping_daynight.png")
ggplot2::ggsave(GG_08A, P_TIMESTAMP_08A, width = 8.5, height = 5.2, dpi = 180)
message("08A STEP 2 — saved ", GG_08A)
message("08A COMPLETE: no external API or new data source used.")
