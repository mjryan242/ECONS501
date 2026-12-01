# ============================================================
# ECONS301 - Annual figure refresh (live-data topics)
# ============================================================
# Regenerates the figures that are driven by live data sources
# (FRED / IMF / World Bank). Static/historical figures (topic10
# PWT growth, topic13 BLS TFP, topic21/23 hardcoded-data) are NOT
# refreshed here - run their topic R scripts manually if needed.
#
# Usage (from anywhere):
#   Rscript ECONS301/R/update_figures.R
#   Rscript ECONS301/R/update_figures.R --force     # clear FRED/IMF cache
#
# Requires ECONS301/.Renviron with: FRED_API_KEY=...
# After it runs, recompile the affected decks (topic01, topic08, topic09).
# ============================================================

# --- Locate the ECONS301 folder and work from there ---------
.args <- commandArgs(FALSE)
.file <- sub("^--file=", "", .args[grep("^--file=", .args)])
if (length(.file) == 1) {
  E301 <- normalizePath(file.path(dirname(.file), ".."))   # .../ECONS301/R -> ECONS301
} else {
  E301 <- normalizePath(getwd())                            # sourced interactively: run from ECONS301/
}
if (!file.exists(file.path(E301, ".here"))) {
  stop("Could not locate the ECONS301 folder (no .here marker at: ", E301, ")")
}
setwd(E301)
readRenviron(file.path(E301, ".Renviron"))                  # load FRED_API_KEY if present
message("ECONS301 refresh - working dir: ", E301)

run <- function(label, path) {
  message("\n==== ", label, " ====")
  tryCatch(
    source(file.path(E301, path), chdir = FALSE),
    error = function(e) message("  !! ", label, " FAILED: ", e$message)
  )
}

# --- Live-data topics -------------------------------------------------
run("Topic 01 - international comparisons + NZ figures", "topic01/R/04_master.R")
run("Topic 08 - NZ Phillips curves",   "topic08/R/create_nz_phillips_figures.R")
run("Topic 08 - US+NZ Phillips curves","topic08/R/create_us_nz_phillips_figures.R")
run("Topic 09 - oil price + Japan inflation", "topic09/R/create_figures.R")

message("\n============================================================")
message("  Refresh complete. Recompile topic01, topic08, topic09 decks.")
message("============================================================")
