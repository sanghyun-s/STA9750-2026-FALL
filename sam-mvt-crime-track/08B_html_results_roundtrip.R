# =============================================================================
# STA 9750 — Optional Lecture 9 Extension 08B
# HTML REPORTING + READ-BACK AUDIT: gt, htmltools, rvest
# Two steps: (1) read validated regression CSV and create an HTML table;
#            (2) parse the generated HTML and verify it contains the outputs.
# Independent of active mvt/panel: only needs existing 06 extension CSV.
# NO external request / web scraping. Existing stats are not recalculated.
# Run: source(file.path(TRACK_PATH, "08B_html_results_roundtrip.R"))
# =============================================================================

required_08B <- c("dplyr", "readr", "gt", "rvest", "htmltools", "tibble")
missing_08B <- required_08B[!vapply(required_08B, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing_08B)) {
  stop("08B missing R packages: ", paste(missing_08B, collapse = ", "),
       ". Install using install.packages(c(",
       paste(sprintf('"%s"', missing_08B), collapse = ", "), "))")
}

find_track_08B <- function() {
  candidates <- c(
    if (exists("TRACK_PATH", envir = .GlobalEnv)) get("TRACK_PATH", envir = .GlobalEnv) else character(),
    getwd(), file.path(getwd(), "sam-mvt-crime-track"),
    file.path(dirname(getwd()), "sam-mvt-crime-track")
  )
  candidates <- unique(candidates[nzchar(candidates)])
  good <- candidates[file.exists(file.path(candidates, "02_panel.R"))]
  if (!length(good)) stop("08B: project folder not found. Set TRACK_PATH to sam-mvt-crime-track.")
  normalizePath(good[[1]], mustWork = TRUE)
}

TRACK_ROOT_08B <- find_track_08B()
INPUT_08B <- file.path(TRACK_ROOT_08B, "extensions", "results",
                       "06_month_adjusted_precipitation.csv")
OUT_08B <- file.path(TRACK_ROOT_08B, "extensions", "results")
dir.create(OUT_08B, recursive = TRUE, showWarnings = FALSE)
if (!file.exists(INPUT_08B)) {
  stop("08B missing input: ", INPUT_08B, "\nRun 06_weather_extension.R first.")
}

# STEP B1: Make a reproducible HTML representation of existing estimates.
REGRESSION_CI_08B <- readr::read_csv(INPUT_08B, show_col_types = FALSE)
expected <- c("comparison", "rate_ratio", "lower_95", "upper_95")
if (!all(expected %in% names(REGRESSION_CI_08B))) {
  stop("08B unexpected CSV schema; found: ", paste(names(REGRESSION_CI_08B), collapse = ", "))
}
if (nrow(REGRESSION_CI_08B) != 3L ||
    any(!is.finite(as.matrix(REGRESSION_CI_08B[, c("rate_ratio", "lower_95", "upper_95")]))) ||
    any(REGRESSION_CI_08B$lower_95 > REGRESSION_CI_08B$rate_ratio) ||
    any(REGRESSION_CI_08B$rate_ratio > REGRESSION_CI_08B$upper_95)) {
  stop("08B regression CSV failed validation: expected 3 finite, ordered CI rows.")
}

REGRESSION_DISPLAY_08B <- REGRESSION_CI_08B |>
  dplyr::transmute(
    Comparison = comparison,
    `Rate Ratio` = sprintf("%.3f", rate_ratio),
    `95% CI` = sprintf("%.3f to %.3f", lower_95, upper_95),
    `CI Includes 1` = dplyr::if_else(lower_95 <= 1 & upper_95 >= 1,
                                    "Yes", "No")
  )

HTML_TABLE_08B <- gt::gt(REGRESSION_DISPLAY_08B) |>
  gt::tab_header(
    title = "Month-adjusted precipitation rate ratios",
    subtitle = "Quasi-Poisson, Spec A; descriptive associations, not causal effects"
  )

HTML_FILE_08B <- file.path(OUT_08B, "08B_month_adjusted_results.html")
gt::gtsave(HTML_TABLE_08B,
           filename = basename(HTML_FILE_08B), path = dirname(HTML_FILE_08B))
stopifnot(file.exists(HTML_FILE_08B), file.info(HTML_FILE_08B)$size > 0)
message("08B STEP 1 — wrote ", HTML_FILE_08B)

# STEP B2: Read our own local HTML, NOT an external website.
DOC_08B <- rvest::read_html(HTML_FILE_08B)
TABLE_08B <- rvest::html_element(DOC_08B, "table")
if (inherits(TABLE_08B, "xml_missing")) stop("08B HTML has no <table> element.")
PARSED_08B <- rvest::html_table(TABLE_08B, trim = TRUE)
message("08B STEP 2 — HTML table read-back dimensions: ",
        nrow(PARSED_08B), " x ", ncol(PARSED_08B))

# Verify all three labels and their rendered RR values exist in the HTML text.
plain_table <- rvest::html_text2(TABLE_08B)
labels_ok <- vapply(REGRESSION_CI_08B$comparison,
                    function(s) grepl(s, plain_table, fixed = TRUE), logical(1))
ratios_ok <- vapply(REGRESSION_CI_08B$rate_ratio,
                    function(x) grepl(sprintf("%.3f", x), plain_table, fixed = TRUE), logical(1))
ROUNDTRIP_AUDIT_08B <- tibble::tibble(
  comparison = REGRESSION_CI_08B$comparison,
  label_found_in_html = labels_ok,
  rate_ratio_found_in_html = ratios_ok
)
print(ROUNDTRIP_AUDIT_08B, width = Inf)
readr::write_csv(ROUNDTRIP_AUDIT_08B,
                 file.path(OUT_08B, "08B_html_roundtrip_audit.csv"))
if (!all(labels_ok & ratios_ok)) {
  warning("08B: some formatted labels/values were not found in the HTML text. Inspect the HTML file.")
} else {
  message("08B COMPLETE: verified all formatted rate ratios in saved HTML.")
}
message("08B uses only existing local CSV; zero new external data sources.")
