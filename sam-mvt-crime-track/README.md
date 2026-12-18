# Motor Vehicle Theft Track — Sam Seong

Crime-records analysis for the group question *"Do weather-related patterns in motor vehicle theft
differ between daytime and nighttime?"*, NYPD Complaint Data (Historic) for calendar year 2025.

---

## Running it

From the repository root:

```r
source("sam-mvt-crime-track/run_all.R")
```

First run downloads and caches to `data/` (a few minutes). Later runs read the cache and take
seconds. Delete `data/` to force a fresh pull. Requires R ≥ 4.1 (native pipe), `tidyverse`,
`httr2`, `here`, `scales`.

| File | What it does |
|---|---|
| `R/00_functions.R` | Shared acquisition, **usable by all four tracks** — see below |
| `01_prepare.R` | Pull, parse, occurrence-window flags, cross-offense benchmark |
| `02_panel.R` | Weather + sun, day/night labels, the three specifications, spanning test |
| `03_results.R` | Every result table → `results/*.csv` |
| `04_figures.R` | Five figures → `figs/*.png` |

## For the rest of the team

`R/00_functions.R` is written to be shared, not just mine. Swap the offense string and you get the
identical 2025 pull, same columns, same cache convention:

```r
source(here::here("sam-mvt-crime-track", "R", "00_functions.R"))
assault <- get_nypd_offense("FELONY ASSAULT", year = 2025)
weather <- get_weather_hourly(year = 2025)     # 8,760 hourly rows, local clock
sun     <- get_sun_times(year = 2025)          # sunrise/sunset, for day/night
```

If we each write our own download we end up with four slightly different datasets and four
different row counts in the final report. One ingest, four analyses.

**Two conventions worth agreeing on before anyone builds on this:**

1. **Day/night definition.** Sunrise-to-sunset from `get_sun_times()`, with an hour assigned by
   `floor_date()` on both ends. Fixed clock hours would be simpler and wrong for half the year —
   NYC sunset moves about four hours between December and June.
2. **Weather at one point.** Currently 40.7128 / −74.0060 (lower Manhattan) for the whole city.
   Fine for temperature; precipitation is far more local. `get_weather_hourly()` takes `lat`/`lon`
   and a `label`, so a five-borough version is five calls and a compound join key.

## Timezone handling

Everything is **naive local wall-clock**. Weather and sun times are requested with
`timezone=America/New_York`, so the API already returns local clock time and nothing is ever
converted. This is deliberate: `ymd_hms(..., tz = "America/New_York")` can return `NA` at a DST
transition, and an `NA` timestamp propagates into an `NA` hour key, fails to join, and vanishes from
the counts without a warning.

The cost is that 2 hours of 8,760 (0.02%) are imprecise: Open-Meteo returns 24 local-hour rows for
both 9 March and 2 November 2025, so the spring-forward hour is nominal and one of the two
fall-back hours is absent.

## The three specifications

No single rule for assigning a complaint to an hour is obviously correct, so the analysis runs three
and reports all of them.

| Spec | Rule | n used | Known bias |
|---|---|---:|---|
| **A** | Recorded start hour | 13,366 | Start time is when the vehicle was last seen, not when it was taken |
| **B** | Spread evenly across the hours the window covers, capped at 48 h | 12,408 | Flattens real hourly structure; 958 long windows excluded by the cap |
| **C** | Complaints treated as having an exact time | 519 | Exact times attach to witnessed thefts, which favours daylight |

## Expected values

Reproduced independently in Python, so if your run differs the source data changed — investigate
before building on it.

| Quantity | Value |
|---|---:|
| Complaints, 2025 | 13,366 |
| Complete occurrence window | 13,041 (97.57%) |
| Usable positive window | 12,847 (96.12%) |
| Missing end **time** | 0 |
| Treated as exact time | 519 (3.88%) |
| Negative windows | 0 |
| Median window | 6.17 h |
| 90th percentile window | 37.0 h |
| Window over 12 h | 30.6% |
| **Provably spans both day and night** | **6,197 (46.4% of all complaints)** |
| Entirely within darkness | 4,341 (33.8% of windowed) |
| Entirely within daylight | 2,309 (18.0% of windowed) |
| Spread conservation | 11,889 in → 11,889.000 out |
| Night ÷ day, spec A / B / C | 1.55 / 1.76 / 1.58 |
| Spec A night excess | z ≈ 17.8 |
| Months with night > day | 12 / 12 under both A and B |
| Start minutes on a multiple of 5 | 86.6% (chance: 20%) |

## What the checks verify

Each `[PASS]`/`[FAIL]` line is a check that can actually fail. A check that cannot fail is worse
than none, because it buys confidence that was not earned.

- **Day length 9.25–15.10 h** — a physics check. Confirms the latitude, the timezone handling and
  the timestamp parsing in one query.
- **Spread conservation** — spreading redistributes mass, so the total must be unchanged. This is
  what caught a grouping error that had each complaint counted once per hour it touched instead of
  1/k, producing "14.7 thefts per hour" in a city with 13,366 thefts a year.
- **Panel rows == weather rows**, plus an `anti_join` in the crime→weather direction and a
  reconciliation of each spec's total against its source.
- **Windows > 15.1 h all span both** — an analytic certainty, so a failure means the grid or the
  sun join is wrong.

## Known limitations

| | |
|---|---|
| Reported crime, not crime | Complaints filed with NYPD, not offenses committed |
| Occurrence time unknown for most complaints | 46.4% span both day and night; hence three specifications |
| Time heaping | 86.6% of start minutes are multiples of five |
| Single weather point | Acceptable for temperature, weak for precipitation |
| Seasonal confounding of temperature | Controlled for the day/night result (monthly check); not for the temperature gradient itself |
| DST | 2 of 8,760 hours imprecise |
| 48-hour cap, spec B | 958 complaints (7.5% of windowed) excluded |

## Repository hygiene

This folder carries its own `.gitignore`, so nothing here can conflict with the repo-root one.
It excludes `data/` (regenerable, ~10 MB) and `results/` (regenerable); `figs/` is tracked, since
the figures go into slides and the report.

**If the team would rather pin the exact rows** — so all four analyses provably run on identical
data — drop `data/` from `.gitignore` and commit the cache. Roughly 10 MB, well inside GitHub's
limits, and it removes "did we all download the same thing?" as a question. Worth one line in the
group chat either way.

## Note on text

Figure titles, subtitles and captions are left as `[WRITE]` placeholders. STA 9750 does not permit
generated non-code text, and captions are text. Code, checks, tables and numbers in this folder are
reproducible output; the written argument is not generated.
