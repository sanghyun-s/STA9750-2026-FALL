# Optional: run the FULL sport-level scrape (~1,100 pages, ~1.5 h) as an RStudio
# Background Job so the console stays free.  Background Jobs > Start Background
# Job > Script = this file, Working directory = project root.  Every page is
# cached under data/mp04/olympedia_cache/, so it is safe to stop and rerun.
# Afterwards set FULL_SCRAPE <- TRUE in mp04.qmd and render.
library(knitr)
src <- tempfile(fileext = ".R")
purl("mp04.qmd", output = src, quiet = TRUE)
code <- readLines(src)
code <- sub("^FULL_SCRAPE\\s*<-\\s*FALSE", "FULL_SCRAPE <- TRUE", code)
stop_at <- grep("label: task2-countries|^WORLD <- necountries", code)[1]
if (is.na(stop_at)) stop_at <- length(code) + 1
eval(parse(text = code[seq_len(stop_at - 1)]), envir = globalenv())
cat("\nDONE:", nrow(MEDALS), "by-discipline rows cached in data/mp04/medals_by_sport_edition.csv\n")
