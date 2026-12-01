# ============================================================
# ECONS301 Topic 1 - Master Workflow Script
# ============================================================
# Runs the complete data visualization workflow:
#   1. Setup and verify environment
#   2. Fetch FRED data (inflation, unemployment, policy rates)
#   3. Fetch IMF WEO data (government debt)
#   4. Create all figures
#
# Usage:
#   From R:     source("R/04_master.R")
#   From CLI:   Rscript R/04_master.R
#   Force:      Rscript R/04_master.R --force
#
# The --force flag clears cached data and fetches fresh data.
# ============================================================

# ============================================================
# CONFIGURATION
# ============================================================

# Check for command line arguments
args <- commandArgs(trailingOnly = TRUE)
FORCE_REFRESH <- "--force" %in% args

# Global options
options(
  warn = 1,           # Show warnings immediately
  scipen = 999,       # Avoid scientific notation
  stringsAsFactors = FALSE
)

# ============================================================
# HEADER
# ============================================================

message("")
message("============================================================")
message("  ECONS301 Topic 1 - Data Visualization Workflow")
message("============================================================")
message("  Run date: ", Sys.Date())
message("  Run time: ", format(Sys.time(), "%H:%M:%S"))
if (FORCE_REFRESH) {
  message("  Mode: FORCE REFRESH (clearing cache)")
}
message("============================================================")
message("")

# ============================================================
# SET WORKING DIRECTORY
# ============================================================

# Use 'here' package for portable paths
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
library(here)

# Verify we're in the right place
if (!file.exists(here("topic01", "R", "00_setup.R"))) {
  stop("Cannot find R scripts. Please run from the 'slides' directory.")
}

# ============================================================
# FORCE REFRESH: CLEAR CACHE
# ============================================================

if (FORCE_REFRESH) {
  message("Clearing cached data...")

  cache_dirs <- c(
    here("topic01", "data", "raw", "fred"),
    here("topic01", "data", "raw", "imf")
  )

  for (cache_dir in cache_dirs) {
    if (dir.exists(cache_dir)) {
      files <- list.files(cache_dir, full.names = TRUE)
      if (length(files) > 0) {
        file.remove(files)
        message("  Cleared: ", cache_dir)
      }
    }
  }

  message("")
}

# ============================================================
# STEP 1: SETUP
# ============================================================

message("STEP 1: Checking environment...")
message("------------------------------------------------------------")

tryCatch({
  source(here("topic01", "R", "00_setup.R"))
}, error = function(e) {
  stop("Setup failed: ", e$message)
})

# ============================================================
# STEP 2: FETCH FRED DATA
# ============================================================

message("\nSTEP 2: Fetching FRED data...")
message("------------------------------------------------------------")

tryCatch({
  source(here("topic01", "R", "01_fetch_fred_data.R"))
}, error = function(e) {
  stop("FRED data fetch failed: ", e$message)
})

# ============================================================
# STEP 3: FETCH IMF DATA
# ============================================================

message("\nSTEP 3: Fetching IMF WEO data...")
message("------------------------------------------------------------")

tryCatch({
  source(here("topic01", "R", "02_fetch_imf_data.R"))
}, error = function(e) {
  stop("IMF data fetch failed: ", e$message)
})

# ============================================================
# STEP 4: CREATE FIGURES
# ============================================================

message("\nSTEP 4: Creating figures...")
message("------------------------------------------------------------")

tryCatch({
  source(here("topic01", "R", "03_create_figures.R"))
}, error = function(e) {
  stop("Figure creation failed: ", e$message)
})

# ============================================================
# STEP 5: ADDITIONAL NZ FIGURES (05-09)
# ============================================================

message("\nSTEP 5: Creating additional NZ figures (05-09)...")
message("------------------------------------------------------------")

for (s in c("05_phillips_curve.R", "06_okuns_law.R", "07_correlations.R",
            "08_output_gap.R", "09_us_china_gdp.R")) {
  tryCatch(
    source(here("topic01", "R", s)),
    error = function(e) message("  WARNING: ", s, " failed: ", e$message)
  )
}

# ============================================================
# SUMMARY
# ============================================================

message("")
message("============================================================")
message("  WORKFLOW COMPLETE!")
message("============================================================")
message("")
message("  Figures saved to: ", here("topic01", "figures"))
message("")
message("  Files created:")
message("    - fig_inflation.pdf / .png")
message("    - fig_unemployment.pdf / .png")
message("    - fig_policy_rates.pdf / .png")
message("    - fig_govt_debt.pdf / .png")
message("")
message("  Next steps:")
message("    1. Open chapter01-introduction.tex")
message("    2. Add \\graphicspath{{./figures/}}")
message("    3. Include figures with \\includegraphics")
message("    4. Compile with pdflatex")
message("")
message("  To update data next year:")
message("    source('R/04_master.R')  or")
message("    Rscript R/04_master.R --force")
message("")
message("============================================================")
message("  Completed at: ", format(Sys.time(), "%H:%M:%S"))
message("============================================================")
message("")
