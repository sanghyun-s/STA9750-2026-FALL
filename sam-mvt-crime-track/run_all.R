# =============================================================================
# run_all.R -- reproduce the motor vehicle theft track end to end
# -----------------------------------------------------------------------------
# From the repository root:   source("sam-mvt-crime-track/run_all.R")
# Or in RStudio: open the .Rproj, then run this file.
#
# First run downloads and caches to data/ (a few minutes). Later runs read the
# cache and take seconds. Delete data/ to force a fresh pull.
#
# Every [PASS]/[FAIL] line is a check that can actually fail -- see README.
# =============================================================================

if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
TRACK_DIR <- "sam-mvt-crime-track"

# Fail loudly and early if this is run from the wrong place. here() finds the
# repository root via .git, so if the track folder is not under it, you are
# almost certainly running from the Desktop copy instead of the clone.
if (!dir.exists(here::here(TRACK_DIR))) {
    stop("Cannot find '", TRACK_DIR, "' under ", here::here(),
         "\n  Open the cloned repository as the project/workspace and run again.")
}

message("=== 01 prepare ===");  source(here::here(TRACK_DIR, "01_prepare.R"))
message("\n=== 02 panel ===");  source(here::here(TRACK_DIR, "02_panel.R"))
message("\n=== 03 results ==="); source(here::here(TRACK_DIR, "03_results.R"))
message("\n=== 04 figures ==="); source(here::here(TRACK_DIR, "04_figures.R"))

message("\nDone. Tables in sam-mvt-crime-track/results/, figures in sam-mvt-crime-track/figs/.")
