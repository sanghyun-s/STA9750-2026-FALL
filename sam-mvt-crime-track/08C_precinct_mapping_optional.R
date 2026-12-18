# =============================================================================
# STA 9750 — Optional Lecture 9 / MP03 Extension 08C
# PRECINCT-LEVEL DESCRIPTIVE MAP: sf / leaflet / HTML widget
# Step 1: Aggregate existing 2025 MVT complaints by NYPD precinct and day/night.
# Step 2: Look for locally cached precinct polygon data; join + render map.
# Default OFFLINE: NO new download unless explicitly set below to TRUE.
# Uses existing complaint precinct ID; DOES NOT fetch new crime/weather data.
# Not a population-adjusted rate or local-precinct weather estimate.
# Run: source(file.path(TRACK_PATH, "08C_precinct_mapping_optional.R"))
# =============================================================================

# USER OPTIONS (edit only if you consciously want a NEW external geometry file):
# These Console settings are OFF by default; source() does not overwrite them.
# To opt in: options(STA9750.download_precinct_boundaries = TRUE)
DOWNLOAD_NYC_BOUNDARIES_08C <- isTRUE(getOption("STA9750.download_precinct_boundaries", FALSE))
# To supply a team/local boundary file:
# Sys.setenv(STA9750_PRECINCT_BOUNDARY_FILE = "/full/path/to/precincts.geojson")
USER_BOUNDARY_PATH_08C <- Sys.getenv("STA9750_PRECINCT_BOUNDARY_FILE", unset = "")
# To enable web basemap tiles when viewing HTML:
# options(STA9750.use_osm_tiles = TRUE)
USE_ONLINE_BASEMAP_08C <- isTRUE(getOption("STA9750.use_osm_tiles", FALSE))
# NYC DCP, Police Precincts, dataset y76i-bdw7; 2026 boundary version 26c.
NYC_BOUNDARY_URL_08C <- paste0(
  "https://data.cityofnewyork.us/api/v3/views/",
  "y76i-bdw7/query.geojson?accessType=DOWNLOAD"
)

required_08C_base <- c("dplyr", "readr")
missing_08C_base <- required_08C_base[
  !vapply(required_08C_base, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_08C_base)) {
  stop("08C missing packages: ", paste(missing_08C_base, collapse = ", "),
       ". Install them with install.packages().")
}

find_track_08C <- function() {
  candidates <- c(
    if (exists("TRACK_PATH", envir = .GlobalEnv)) get("TRACK_PATH", envir = .GlobalEnv) else character(),
    getwd(), file.path(getwd(), "sam-mvt-crime-track"),
    file.path(dirname(getwd()), "sam-mvt-crime-track")
  )
  candidates <- unique(candidates[nzchar(candidates)])
  good <- candidates[file.exists(file.path(candidates, "02_panel.R"))]
  if (!length(good)) stop("08C: project folder not found. Set TRACK_PATH to the local project folder.")
  normalizePath(good[[1]], mustWork = TRUE)
}

TRACK_ROOT_08C <- find_track_08C()
OUT_08C <- file.path(TRACK_ROOT_08C, "extensions", "results")
FIGS_08C <- file.path(TRACK_ROOT_08C, "extensions", "figs")
DATA_08C <- file.path(TRACK_ROOT_08C, "extensions", "data")
for (p in c(OUT_08C, FIGS_08C, DATA_08C))
  dir.create(p, recursive = TRUE, showWarnings = FALSE)

if (!exists("mvt", envir = .GlobalEnv) || !exists("panel", envir = .GlobalEnv)) {
  stop("08C needs mvt and panel in memory. Run 01_prepare.R then 02_panel.R first.")
}
stopifnot(all(c("hour_local", "day_night") %in% names(panel)),
          "hour_local" %in% names(mvt),
          !anyDuplicated(panel$hour_local))

# STEP C1: Use the existing complaint's precinct field. No spatial point join.
possible_id_fields <- c("addr_pct_cd", "precinct", "precinct_id", "pct_cd")
found_id <- possible_id_fields[possible_id_fields %in% tolower(names(mvt))]
if (!length(found_id)) {
  stop("08C: the cleaned mvt object does not contain a precinct ID. Available fields: ",
       paste(names(mvt), collapse = ", "),
       "\nCheck 01_prepare.R and whether addr_pct_cd was dropped. Do not guess precincts.")
}
mvt_id_col <- names(mvt)[match(found_id[[1]], tolower(names(mvt)))]

PRECINCT_RECORDS_08C <- mvt |>
  dplyr::transmute(
    hour_local,
    precinct = suppressWarnings(as.integer(as.character(.data[[mvt_id_col]])))
  ) |>
  dplyr::left_join(panel |> dplyr::select(hour_local, day_night), by = "hour_local")

if (anyNA(PRECINCT_RECORDS_08C$day_night)) {
  stop("08C: some complaints do not match panel hours. Check hour_local joins.")
}

PRECINCT_MISSING_08C <- sum(is.na(PRECINCT_RECORDS_08C$precinct))
PRECINCT_COUNTS_08C <- PRECINCT_RECORDS_08C |>
  dplyr::filter(!is.na(precinct)) |>
  dplyr::summarise(
    complaints = dplyr::n(),
    nighttime = sum(day_night == "Nighttime"),
    daytime = sum(day_night == "Daytime"),
    .by = precinct
  ) |>
  dplyr::mutate(night_share = nighttime / complaints) |>
  dplyr::arrange(dplyr::desc(complaints))

stopifnot(
  sum(PRECINCT_COUNTS_08C$complaints) + PRECINCT_MISSING_08C ==
    nrow(PRECINCT_RECORDS_08C)
)
readr::write_csv(PRECINCT_COUNTS_08C,
                 file.path(OUT_08C, "08C_precinct_mvt_counts.csv"))
message("08C STEP 1 — unique precinct IDs: ", nrow(PRECINCT_COUNTS_08C),
        "; complaints missing precinct: ", PRECINCT_MISSING_08C)
print(utils::head(PRECINCT_COUNTS_08C, 10), width = Inf)

# STEP C2: Resolve polygon source; local first, no unapproved download.
cache_path <- file.path(DATA_08C, "08C_nyc_police_precincts_2026.geojson")
local_paths <- c(
  USER_BOUNDARY_PATH_08C,
  cache_path,
  file.path(TRACK_ROOT_08C, "data", "police_precincts.geojson"),
  file.path(TRACK_ROOT_08C, "data", "nyc_police_precincts.geojson"),
  file.path(TRACK_ROOT_08C, "data", "police_precincts.gpkg")
)
for (folder in c(file.path(TRACK_ROOT_08C, "data"), DATA_08C)) {
  if (dir.exists(folder)) {
    local_paths <- c(local_paths, list.files(
      folder, pattern = "precinct.*\\.(geojson|gpkg|shp)$",
      full.names = TRUE, recursive = TRUE, ignore.case = TRUE
    ))
  }
}
local_paths <- unique(local_paths[nzchar(local_paths)])
found_paths <- local_paths[file.exists(local_paths)]

if (!length(found_paths) && DOWNLOAD_NYC_BOUNDARIES_08C) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("08C: install.packages('httr2') required for optional download.")
  }
  message("08C explicitly authorized downloading official NYC precinct GeoJSON.")
  tryCatch({
    httr2::request(NYC_BOUNDARY_URL_08C) |>
      httr2::req_user_agent("STA9750 educational precinct map (2026)") |>
      httr2::req_retry(max_tries = 3) |>
      httr2::req_perform(path = cache_path)
  }, error = function(e) {
    warning("08C boundary download failed: ", conditionMessage(e))
  })
  found_paths <- if (file.exists(cache_path)) cache_path else character()
}

if (!length(found_paths)) {
  message("08C STEP 2 SKIPPED: no local precinct polygon file found; downloads OFF.")
  message("To download official polygons, run: options(STA9750.download_precinct_boundaries = TRUE); then source() again.")
  message("Official boundary: https://data.cityofnewyork.us/City-Government/Police-Precincts/y76i-bdw7")
  message("CSV counts already saved; NO external request was made.")
} else {
  needed_map <- c("sf", "leaflet", "htmlwidgets")
  missing_map <- needed_map[!vapply(needed_map, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_map)) {
    stop("08C polygon found but map libraries missing: ",
         paste(missing_map, collapse = ", "),
         ". Install with install.packages(). Note: sf may require system GIS dependencies.")
  }
  boundary_path <- found_paths[[1]]
  message("08C reading boundary: ", boundary_path)
  BOUNDARIES_08C <- sf::st_read(boundary_path, quiet = TRUE)
  if (is.na(sf::st_crs(BOUNDARIES_08C))) stop("08C: precinct layer has no coordinate reference system.")
  boundary_fields <- tolower(names(BOUNDARIES_08C))
  candidates <- c("precinct", "precinct_id", "precinctid", "precinct_number", "precinctno")
  possible <- candidates[candidates %in% boundary_fields]
  if (!length(possible)) {
    stop("08C: precinct polygon ID field missing. Found: ",
         paste(names(BOUNDARIES_08C), collapse = ", "))
  }
  boundary_id_col <- names(BOUNDARIES_08C)[match(possible[[1]], boundary_fields)]
  BOUNDARIES_08C <- BOUNDARIES_08C |>
    dplyr::mutate(precinct = suppressWarnings(as.integer(as.character(.data[[boundary_id_col]])))) |>
    dplyr::select(precinct)  # sf keeps its geometry column automatically

  if (anyNA(BOUNDARIES_08C$precinct) || anyDuplicated(BOUNDARIES_08C$precinct)) {
    stop("08C: invalid or duplicate precinct IDs in polygon layer. Inspect boundaries.")
  }
  BOUNDARIES_08C <- sf::st_transform(BOUNDARIES_08C, 4326)
  MAPPED_08C <- BOUNDARIES_08C |>
    dplyr::left_join(PRECINCT_COUNTS_08C, by = "precinct")
  unmatched <- setdiff(PRECINCT_COUNTS_08C$precinct, BOUNDARIES_08C$precinct)
  message("08C matched polygon IDs: ", sum(!is.na(MAPPED_08C$complaints)),
          "; complaint precinct IDs without polygons: ", length(unmatched))
  if (length(unmatched)) message("Unmatched precinct IDs: ", paste(unmatched, collapse = ", "))

  # Choropleth of recorded NIGHT SHARE, not per-capita crime rate.
  # For low-count precincts, shade as missing to avoid misleading proportions.
  MIN_REPORTS_08C <- 30L
  MAPPED_08C <- MAPPED_08C |>
    dplyr::mutate(
      night_share_plot = dplyr::if_else(
        !is.na(complaints) & complaints >= MIN_REPORTS_08C,
        night_share, NA_real_
      ),
      popup_text = paste0(
        "Precinct ", precinct,
        "<br>2025 MVT complaints: ", dplyr::coalesce(complaints, 0L),
        "<br>Night share: ",
        dplyr::if_else(is.na(night_share), "N/A", sprintf("%.1f%%", 100 * night_share))
      )
    )

  palette <- leaflet::colorNumeric("YlOrRd", domain = c(0, 1), na.color = "#dedede")
  map_base <- leaflet::leaflet(MAPPED_08C)
  if (USE_ONLINE_BASEMAP_08C) map_base <- leaflet::addTiles(map_base)
  PRECINCT_MAP_08C <- map_base |>
    leaflet::addPolygons(
      fillColor = ~palette(night_share_plot),
      fillOpacity = 0.7, color = "#666666", weight = 0.7,
      popup = ~popup_text
    ) |>
    leaflet::addLegend(
      position = "bottomright", pal = palette,
      values = MAPPED_08C$night_share_plot,
      title = "Night share of MVT reports", opacity = 0.8
    )
  html_path <- file.path(FIGS_08C, "08C_precinct_night_share.html")
  htmlwidgets::saveWidget(PRECINCT_MAP_08C, html_path, selfcontained = FALSE)
  message("08C COMPLETE: ", html_path)
  message("Source boundary could reflect 2026 geography, whereas complaints are from 2025.")
  message("Online OSM basemap tiles enabled: ", USE_ONLINE_BASEMAP_08C)
}
