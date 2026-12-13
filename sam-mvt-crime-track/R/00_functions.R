# =============================================================================
# Shared acquisition functions -- STA 9750 group project, Weather and Crime NYC
# -----------------------------------------------------------------------------
# These are written to be used by ALL FOUR tracks, not just motor vehicle theft.
# Call get_nypd_offense() with your own offense string and you get the identical
# 2025 pull everyone else has, cached to data/ on first use.
#
# Why this matters: if the four of us each write our own download, we end up with
# four slightly different datasets and four different row counts in the final
# report. One ingest, four analyses.
#
# Author: Sanghyun (Sam) Seong
# =============================================================================

library(tidyverse)
library(httr2)

# All paths in this track hang off one folder name, set once.
if (!exists("TRACK_DIR")) TRACK_DIR <- "sam-mvt-crime-track"

# Everything in this project is NAIVE LOCAL WALL-CLOCK, labelled UTC.
# Weather and sun times are requested in America/New_York, so the API already
# returns local clock time; we never convert, which means no DST arithmetic and
# no NA timestamps. The only cost is that 2 hours of 8,760 (the 9 March and
# 2 November transitions) are nominal. See README.

.cache_path <- function(name, cache_dir = here::here(TRACK_DIR, "data")) {
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    file.path(cache_dir, name)
}

# -----------------------------------------------------------------------------
# NYPD Complaint Data (Historic), dataset qgea-i56i
# -----------------------------------------------------------------------------
# offense : one OFNS_DESC value, e.g. "GRAND LARCENY OF MOTOR VEHICLE"
#           Use get_nypd_offenses() below for several at once.
get_nypd_offense <- function(offense,
                             year      = 2025,
                             cache_dir = here::here(TRACK_DIR, "data"),
                             page_size = 50000) {

    slug  <- offense |> str_to_lower() |> str_replace_all("[^a-z0-9]+", "_")
    cache <- .cache_path(paste0("nypd_", slug, "_", year, ".csv"), cache_dir)
    if (file.exists(cache)) {
        message("cached: ", cache)
        return(read_csv(cache, show_col_types = FALSE,
                        col_types = cols(.default = col_character())))
    }

    where <- paste0(
        "cmplnt_fr_dt >= '", year,     "-01-01T00:00:00' AND ",
        "cmplnt_fr_dt <  '", year + 1, "-01-01T00:00:00' AND ",
        "ofns_desc = '", offense, "'"
    )

    select <- paste(
        "cmplnt_num,cmplnt_fr_dt,cmplnt_fr_tm,cmplnt_to_dt,cmplnt_to_tm",
        "ofns_desc,law_cat_cd,boro_nm,addr_pct_cd,latitude,longitude",
        sep = ",")

    offset <- 0
    pages  <- list()

    repeat {
        resp <- request("https://data.cityofnewyork.us/resource/qgea-i56i.csv") |>
            req_url_query(
                `$select` = select,
                `$where`  = where,
                # $order is REQUIRED. Without a deterministic sort the server does
                # not guarantee stable page boundaries, so rows can be duplicated
                # or skipped across pages -- silently.
                `$order`  = "cmplnt_fr_dt",
                `$limit`  = page_size,
                `$offset` = offset
            ) |>
            req_perform()

        chunk <- read_csv(I(resp_body_string(resp)), show_col_types = FALSE,
                          col_types = cols(.default = col_character()))
        pages[[length(pages) + 1]] <- chunk
        offset <- offset + nrow(chunk)
        message("  downloaded ", format(offset, big.mark = ","), " rows")
        if (nrow(chunk) < page_size) break
    }

    out <- bind_rows(pages)
    write_csv(out, cache)
    out
}

# Several offences in one request -- used for the cross-offense benchmark.
get_nypd_offenses <- function(offenses, year = 2025,
                              cache_dir = here::here(TRACK_DIR, "data")) {

    cache <- .cache_path(paste0("nypd_multi_", year, ".csv"), cache_dir)
    if (file.exists(cache)) {
        message("cached: ", cache)
        return(read_csv(cache, show_col_types = FALSE,
                        col_types = cols(.default = col_character())))
    }

    quoted <- paste0("'", offenses, "'", collapse = ", ")
    resp <- request("https://data.cityofnewyork.us/resource/qgea-i56i.csv") |>
        req_url_query(
            `$select` = "ofns_desc,cmplnt_fr_dt,cmplnt_fr_tm,cmplnt_to_dt,cmplnt_to_tm",
            `$where`  = paste0("cmplnt_fr_dt >= '", year, "-01-01T00:00:00' AND ",
                               "cmplnt_fr_dt <  '", year + 1, "-01-01T00:00:00' AND ",
                               "ofns_desc in (", quoted, ")"),
            `$order`  = "cmplnt_fr_dt",
            `$limit`  = 400000
        ) |>
        req_perform()

    out <- read_csv(I(resp_body_string(resp)), show_col_types = FALSE,
                    col_types = cols(.default = col_character()))
    write_csv(out, cache)
    out
}

# -----------------------------------------------------------------------------
# Open-Meteo Historical (ERA5 reanalysis), hourly
# -----------------------------------------------------------------------------
get_weather_hourly <- function(lat = 40.7128, lon = -74.0060,
                               year = 2025, label = "citywide",
                               cache_dir = here::here(TRACK_DIR, "data")) {

    cache <- .cache_path(paste0("weather_hourly_", label, "_", year, ".csv"), cache_dir)
    if (file.exists(cache)) {
        message("cached: ", cache)
        return(read_csv(cache, show_col_types = FALSE))
    }

    resp <- request("https://archive-api.open-meteo.com/v1/archive") |>
        req_url_query(
            latitude   = lat,
            longitude  = lon,
            start_date = paste0(year, "-01-01"),
            end_date   = paste0(year, "-12-31"),
            hourly     = "temperature_2m,precipitation",
            timezone   = "America/New_York",   # returns naive LOCAL wall-clock
            temperature_unit = "fahrenheit"
        ) |>
        req_perform()

    j <- resp_body_json(resp, simplifyVector = TRUE)
    out <- tibble(hour_local  = ymd_hm(j$hourly$time),
                  temp_f      = j$hourly$temperature_2m,
                  precip_mm   = j$hourly$precipitation,
                  weather_loc = label)
    write_csv(out, cache)
    out
}

# Civil sunrise / sunset, used for the day-night label and the spanning test.
get_sun_times <- function(lat = 40.7128, lon = -74.0060,
                          year = 2025,
                          cache_dir = here::here(TRACK_DIR, "data")) {

    cache <- .cache_path(paste0("sun_", year, ".csv"), cache_dir)
    if (file.exists(cache)) {
        message("cached: ", cache)
        return(read_csv(cache, show_col_types = FALSE))
    }

    resp <- request("https://archive-api.open-meteo.com/v1/archive") |>
        req_url_query(
            latitude = lat, longitude = lon,
            start_date = paste0(year, "-01-01"),
            end_date   = paste0(year, "-12-31"),
            daily      = "sunrise,sunset",
            timezone   = "America/New_York"
        ) |>
        req_perform()

    j <- resp_body_json(resp, simplifyVector = TRUE)
    out <- tibble(date    = ymd(j$daily$time),
                  sunrise = ymd_hm(j$daily$sunrise),
                  sunset  = ymd_hm(j$daily$sunset))
    write_csv(out, cache)
    out
}

# -----------------------------------------------------------------------------
# Result logging -- the console is not a record.
# -----------------------------------------------------------------------------
save_result <- function(x, name,
                        results_dir = here::here(TRACK_DIR, "results")) {
    stopifnot(is.data.frame(x))
    dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)
    path <- file.path(results_dir, paste0(name, ".csv"))
    write_csv(x, path)
    message("saved: ", path, "  (", nrow(x), " rows)")
    invisible(x)
}

# A check is worth writing only if you can name a bug that would make it fail.
check_that <- function(label, condition, detail = "") {
    status <- if (isTRUE(condition)) "PASS" else "**FAIL**"
    message(sprintf("  [%s] %s %s", status, label, detail))
    invisible(isTRUE(condition))
}
