# restart_task1.R -- re-create every Task 1 object from the cache after reopening the project.
# Usage (console, project open):   source("restart_task1.R")
# All chunks below are copied verbatim from mp04.qmd (setup + Task 1). Nothing downloads
# unless a page is missing from data/mp04/olympedia_cache/.
# After it finishes you have: EDITIONS, SPORTS, MEDALS_BY_GAMES, NEW_SPORTS, MEDALS, FAILED_PAGES.

# ============================== setup ==============================
library(tidyverse)
library(rvest)
library(fs)
library(infer)
library(sf)
library(necountries)
library(DT)
library(scales)

# ---- analysis constants ------------------------------------------------------
DATA_DIR        <- fs::path("data", "mp04")
SEASONS         <- c("Summer", "Winter")
FOCUS_NOC       <- "USA"           # Team USA, as Olympedia codes it
RECENT_FROM     <- 1960            # [EDIT: first year used for inference; justify in Task 4]
NOT_HELD        <- c(1916, 1940, 1944)
LAST_HELD_YEAR  <- 2026            # [EDIT: last edition with results on Olympedia]
NEW_EVENTS_2028 <- 22              # from the assignment: 22 more medal events in 2028 than 2024
MEDAL_TYPES     <- c("gold", "silver", "bronze", "total")
N_SIM           <- 1e6             # [EDIT: 1e7 as in the instructions once everything runs]
FULL_SCRAPE     <- FALSE           # TRUE = also fetch every sport-edition page (~1.5 h, background job)
set.seed(9750)

fs::dir_create(DATA_DIR)
theme_set(theme_minimal(base_size = 13))
GOLD_COL <- "#C9A227"; USA_COL <- "#1F4E79"; GREY_COL <- "#B8C0C8"

# ---- instructor's polite downloader (verbatim from the assignment) -----------
slow_download <- purrr::slowly(download.file, purrr::rate_delay(pause = 5))

read_olympedia <- function(url, ...) {
  if (stringr::str_starts(url, "/")) url <- stringr::str_remove(url, "/")
  cache_dir <- fs::path("data", "mp04", "olympedia_cache")
  if (!fs::dir_exists(cache_dir)) fs::dir_create(cache_dir)

  cache_path <- fs::path(cache_dir,
                         url |> as.character() |> stringr::str_replace_all("/", "_"))
  if (!fs::file_exists(cache_path)) {
    src_url <- paste0("https://www.olympedia.org/", url)
    slow_download(src_url, cache_path, mode = "wb")
  }
  rvest::read_html(cache_path)
}

# ---- tabular cache: parse the HTML once, keep the tidy result as CSV ---------
cache_csv <- function(name, fetch) {
  path <- fs::path(DATA_DIR, paste0(name, ".csv"))
  if (!fs::file_exists(path)) readr::write_csv(fetch(), path)
  readr::read_csv(path, show_col_types = FALSE, na = character())   # keep codes like "NA" literal
}

# ---- table finder: heading-sibling first, header-text fallback ---------------
# Olympedia pages put each table right after its <h2>/<h3>; if a page nests them
# differently, fall back to "the first table whose header row contains `header`".
table_after <- function(doc, heading, level = "h2", header = NULL) {
  tbl <- html_element(doc, xpath = sprintf("(//%s[normalize-space()='%s'])[1]/following-sibling::table[1]", level, heading))
  if (!inherits(tbl, "xml_missing") || is.null(header)) return(tbl)
  cands <- html_elements(doc, "table")
  hit <- cands[vapply(cands, \(t) any(str_detect(html_text2(html_elements(t, "th")), header)), logical(1))]
  if (length(hit) == 0) return(tbl)   # still xml_missing; the caller handles it
  hit[[1]]
}

# ---- table helper (same as MP02/MP03) ---------------------------------------
show_table <- function(df, caption = NULL, digits = 0, page_length = 10) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  small    <- nrow(df) <= page_length
  tbl <- datatable(df, caption = caption, rownames = FALSE,
                   class = "stripe hover compact",
                   options = list(pageLength = page_length,
                                  dom = if (small) "t" else "ftip", scrollX = TRUE))
  if (length(num_cols) > 0) tbl <- formatRound(tbl, num_cols, digits = digits, mark = ",")
  tbl
}

# ---- small parsers used by every scraping function --------------------------
code_from_flag <- function(img_src) {
  # "https://olympedia-flags.s3.eu-central-1.amazonaws.com/GRE.svg" -> "GRE"
  str_remove(basename(img_src), "\\.(svg|png)$")
}
last_path_part <- function(href) str_extract(href, "[^/]+$")
roman_to_integer <- function(x) setNames(as.integer(as.roman(x)), x)

# Olympedia medal tables (edition pages AND sport pages) share one layout:
# country name (link to /countries/XXX) | flag + code | Gold | Silver | Bronze | Total.
EMPTY_MEDALS <- tibble(noc = character(), country = character(),
                       gold = numeric(), silver = numeric(), bronze = numeric(), total = numeric())

# Resilient wrapper around the instructor's read_olympedia(): retries with a
# longer pause, deletes a partial/empty cached file, and records a failure
# instead of aborting a 1,000-page loop. The instructor's function is unchanged.
FAILED_PAGES <- character()
read_olympedia_safe <- function(url, tries = 3) {
  cache_path <- fs::path("data", "mp04", "olympedia_cache", str_replace_all(str_remove(url, "^/"), "/", "_"))
  for (i in seq_len(tries)) {
    if (fs::file_exists(cache_path) && fs::file_size(cache_path) == 0) fs::file_delete(cache_path)
    doc <- tryCatch(read_olympedia(url), error = function(e) NULL, warning = function(w) NULL)
    if (!is.null(doc)) return(doc)
    if (fs::file_exists(cache_path)) fs::file_delete(cache_path)
    Sys.sleep(10 * i)
  }
  FAILED_PAGES <<- c(FAILED_PAGES, url)
  NULL
}

parse_medal_table <- function(doc) {
  if (is.null(doc)) return(EMPTY_MEDALS)
  tbl <- table_after(doc, "Medal table", header = "^Gold$")
  if (inherits(tbl, "xml_missing")) return(EMPTY_MEDALS)
  rows <- tbl |> html_elements("tr") |> keep(\(tr) length(html_elements(tr, "td")) >= 6)
  if (length(rows) == 0) return(EMPTY_MEDALS)
  map(rows, \(tr) {
    cells <- html_elements(tr, "td")
    noc_href <- cells[[1]] |> html_element("a") |> html_attr("href")
    tibble(
      noc     = last_path_part(noc_href),
      country = html_text2(cells[[1]]),
      gold    = parse_number(html_text2(cells[[3]])),
      silver  = parse_number(html_text2(cells[[4]])),
      bronze  = parse_number(html_text2(cells[[5]])),
      total   = parse_number(html_text2(cells[[6]]))
    )
  }) |> list_rbind()
}

# ============================== task1-editions ==============================
# The /editions page holds several tables. Under "Olympic Games" there are two
# h3 headings, "Summer" and "Winter", each followed by a table. The Youth Games
# further down reuse the same h3 text, so we take the FIRST match of each.
parse_edition_table <- function(doc, season) {
  tbl <- table_after(doc, season, level = "h3")
  stopifnot(!inherits(tbl, "xml_missing"))

  # libxml2 (rvest) does NOT insert <tbody> the way a browser does, so select
  # <tr> directly and drop header rows (those with <th> and no <td>).
  rows <- tbl |> html_elements("tr") |> keep(\(tr) length(html_elements(tr, "td")) >= 4)
  stopifnot("no data rows found under the heading -- inspect the cached HTML" = length(rows) > 0)
  rows |>
    map(\(tr) {
      cells <- html_elements(tr, "td")
      href  <- cells |> html_element("a") |> html_attr("href") |> na.omit() |> first()
      flag  <- cells |> html_element("img") |> html_attr("src") |> na.omit() |> first()
      tibble(
        olympiad_roman = html_text2(cells[[1]]),
        year           = parse_number(html_text2(cells[[2]])),
        city           = html_text2(cells[[3]]),
        edition_id     = as.integer(last_path_part(href)),
        host_noc       = code_from_flag(flag)
      )
    }) |>
    list_rbind() |>
    mutate(season = season, .before = 1)
}

EDITIONS <- cache_csv("editions", function() {
  doc <- read_olympedia("editions")
  map(SEASONS, \(s) parse_edition_table(doc, s)) |>
    list_rbind() |>
    filter(!is.na(edition_id), !year %in% NOT_HELD, year <= LAST_HELD_YEAR) |>
    mutate(olympiad_num = roman_to_integer(olympiad_roman) |> unname(),
           games_label  = paste0(year, " ", city, " (", season, ")")) |>
    arrange(season, year)
})

stopifnot(nrow(EDITIONS) > 50, all(SEASONS %in% EDITIONS$season),
          !anyDuplicated(EDITIONS$edition_id))

EDITIONS |>
  count(season, name = "editions") |>
  left_join(EDITIONS |> summarize(first = min(year), last = max(year), .by = season), by = "season") |>
  show_table(caption = "Modern Olympic editions kept for the analysis (1906, Stockholm 1956 and the cancelled Games excluded).")

# ============================== task1-sports ==============================
# Each /editions/{id} page lists its sports under an h2 "Medal Disciplines"
# (links to /editions/{id}/sports/{CODE}) AND carries the Games-wide "Medal
# table". One download per edition yields both; the edition medal table is the
# input for Effects A and B, so the 1,100-page sport-level scrape is optional.
parse_edition_sports <- function(edition_id) {
  doc <- read_olympedia_safe(paste0("editions/", edition_id))
  stopifnot("edition page could not be fetched" = !is.null(doc))
  tbl <- table_after(doc, "Medal Disciplines")
  # Fallback: every link of the form /editions/{id}/sports/{CODE} on the page.
  # (Demonstration sports then slip in, but they have no medal table and drop out.)
  links <- if (inherits(tbl, "xml_missing")) html_elements(doc, "a") else html_elements(tbl, "a")
  tibble(href = html_attr(links, "href"), sport = html_text2(links)) |>
    filter(str_detect(href, paste0("/editions/", edition_id, "/sports/[A-Z0-9]+$"))) |>
    transmute(sport_code = last_path_part(href), sport) |>
    distinct()
}
parse_edition_medals <- function(edition_id) {
  parse_medal_table(read_olympedia_safe(paste0("editions/", edition_id)))
}

SPORTS <- cache_csv("sports_by_edition", function() {
  EDITIONS |>
    select(edition_id) |>
    mutate(sports = map(edition_id, parse_edition_sports, .progress = "edition pages")) |>
    unnest(sports)
})

# Games-wide medal table per edition: reads the SAME cached pages, no downloads.
MEDALS_BY_GAMES <- cache_csv("medals_by_games", function() {
  EDITIONS |>
    select(edition_id) |>
    mutate(medals = map(edition_id, parse_edition_medals, .progress = "edition medal tables")) |>
    unnest(medals)
}) |>
  left_join(EDITIONS, by = "edition_id") |>
  mutate(is_host = noc == host_noc, is_focus = noc == FOCUS_NOC)

stopifnot(nrow(SPORTS) > 400, all(SPORTS$edition_id %in% EDITIONS$edition_id),
          nrow(MEDALS_BY_GAMES) > 1000, n_distinct(MEDALS_BY_GAMES$edition_id) == nrow(EDITIONS),
          all(MEDALS_BY_GAMES$total == MEDALS_BY_GAMES$gold + MEDALS_BY_GAMES$silver + MEDALS_BY_GAMES$bronze, na.rm = TRUE))

SPORTS |>
  left_join(EDITIONS, by = "edition_id") |>
  summarize(sports = n_distinct(sport_code), .by = c(season, year)) |>
  ggplot(aes(year, sports, colour = season)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.8) +
  scale_colour_manual(values = c(Summer = USA_COL, Winter = "#1A9A8A")) +
  labs(title = "[WRITE: headline]", x = NULL, y = "Medal disciplines contested", colour = NULL,
       caption = "Source: Olympedia, editions pages.")

# ============================== task1-medals ==============================
# Which disciplines were NEW at their edition? (absent from the previous edition
# of the same season). Only these sport-level pages are required for Effect C.
NOT_REALLY_NEW <- c()                             # [EDIT: sport codes that are renames, after inspection]
PREV_EDITION <- EDITIONS |>
  arrange(season, year) |>
  mutate(prev_edition_id = lag(edition_id), .by = season)
NEW_SPORTS <- SPORTS |>
  left_join(PREV_EDITION, by = "edition_id") |>
  anti_join(SPORTS |> select(prev_edition_id = edition_id, sport_code), by = c("prev_edition_id", "sport_code")) |>
  filter(!is.na(prev_edition_id), !sport_code %in% NOT_REALLY_NEW)

# Sport-level pages to fetch: the new disciplines (lean) or all of them (full).
TO_FETCH <- if (FULL_SCRAPE) SPORTS else NEW_SPORTS |> select(edition_id, sport_code, sport)
cat(nrow(TO_FETCH), "sport-edition pages needed;",
    sum(fs::file_exists(fs::path(DATA_DIR, "olympedia_cache",
                                 paste0("editions_", TO_FETCH$edition_id, "_sports_", TO_FETCH$sport_code)))),
    "already cached\n")

parse_sport_medals <- function(edition_id, sport_code) {
  parse_medal_table(read_olympedia_safe(paste0("editions/", edition_id, "/sports/", sport_code)))
}

MEDALS <- cache_csv(if (FULL_SCRAPE) "medals_by_sport_edition" else "medals_new_disciplines", function() {
  TO_FETCH |>
    select(edition_id, sport_code) |>
    mutate(medals = map2(edition_id, sport_code, parse_sport_medals, .progress = "sport medal tables")) |>
    unnest(medals)
}) |>
  left_join(EDITIONS, by = "edition_id") |>
  left_join(SPORTS |> distinct(edition_id, sport_code, sport), by = c("edition_id", "sport_code")) |>
  mutate(is_host = noc == host_noc, is_focus = noc == FOCUS_NOC)

stopifnot(nrow(MEDALS) > 100,
          all(MEDALS$total == MEDALS$gold + MEDALS$silver + MEDALS$bronze, na.rm = TRUE))
if (length(FAILED_PAGES)) warning("pages that could not be fetched (rerun the chunk to retry): ",
                                  paste(FAILED_PAGES, collapse = ", "))

bind_rows(
  MEDALS_BY_GAMES |> summarize(table = "Games-wide medal tables (one per edition)", rows = n(),
                               editions = n_distinct(edition_id), countries = n_distinct(noc),
                               gold = sum(gold), silver = sum(silver), bronze = sum(bronze)),
  MEDALS |> summarize(table = if (FULL_SCRAPE) "By discipline (all sport-editions)" else "By discipline (new disciplines only)",
                      rows = n(), editions = n_distinct(edition_id), countries = n_distinct(noc),
                      gold = sum(gold), silver = sum(silver), bronze = sum(bronze))
) |> show_table(caption = "Olympic medal results scraped: size of the two tidy tables.")

MEDALS |>
  slice_sample(n = 5) |>
  transmute(Games = games_label, Discipline = sport, Competitor = country,
            Gold = gold, Silver = silver, Bronze = bronze, Total = total) |>
  show_table(caption = "Five random rows of the by-discipline medal table (the format the assignment asks for).")

# ============================== summary ==============================
cat("\nTask 1 objects ready:\n",
    " EDITIONS        ", nrow(EDITIONS), "editions\n",
    " SPORTS          ", nrow(SPORTS), "sport-edition rows\n",
    " MEDALS_BY_GAMES ", nrow(MEDALS_BY_GAMES), "rows (Games-wide tables)\n",
    " MEDALS          ", nrow(MEDALS), "rows (", if (FULL_SCRAPE) "all disciplines" else "new disciplines only", ")\n",
    " FAILED_PAGES    ", length(FAILED_PAGES), "\n")