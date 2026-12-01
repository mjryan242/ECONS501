# ============================================================
# ECONS301 Topic 1 - Package Setup and Configuration
# ============================================================
# Run this script first to install required packages and
# verify that the FRED API key is configured.
#
# Usage: source("R/00_setup.R")
# ============================================================

message("====================================")
message("ECONS301 Topic 1 - Environment Setup")
message("====================================")

# ============================================================
# REQUIRED PACKAGES
# ============================================================

required_packages <- c(
  # Data fetching
  "fredr",       # FRED API access
  "httr",        # HTTP requests (for IMF fallback)
  "jsonlite",    # JSON parsing

  # Data manipulation
  "dplyr",       # Data wrangling

  "tidyr",       # Data reshaping
  "readr",       # Fast CSV I/O
  "lubridate",   # Date handling
  "purrr",       # Functional programming

  # Visualization
  "ggplot2",     # Grammar of graphics
  "scales",      # Axis formatting
  "ggrepel",     # Non-overlapping labels (05/06; topic08)
  "patchwork",   # Multi-panel figures (topic08)
  "stringr",     # String helpers (topic08)
  "readxl",      # Excel import (topic10 PWT)
  "tibble",      # Tidy data frames (topic09)

  # Project management
  "here"         # Project-relative paths
)

# ============================================================
# INSTALL MISSING PACKAGES
# ============================================================

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Installing package: ", pkg)
    install.packages(pkg, repos = "https://cloud.r-project.org")
  }
}

message("\nChecking required packages...")
invisible(lapply(required_packages, install_if_missing))
message("All packages installed.")

# ============================================================
# LOAD CORE PACKAGES
# ============================================================

message("\nLoading core packages...")
suppressPackageStartupMessages({
  library(fredr)
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(here)
})
message("Packages loaded successfully.")

# ============================================================
# VERIFY FRED API KEY
# ============================================================

message("\nChecking FRED API key...")

fred_key <- Sys.getenv("FRED_API_KEY")

if (fred_key == "" || is.na(fred_key)) {
  message("\n")
  message("!!! FRED API KEY NOT FOUND !!!")
  message("=================================")
  message("To fetch data from FRED, you need an API key.")
  message("")
  message("Setup instructions:")
  message("1. Register at: https://fred.stlouisfed.org/docs/api/api_key.html")
  message("2. Create a file named '.Renviron' in the slides folder:")
  message("   ", here::here(".Renviron"))
  message("3. Add this line to the file:")
  message("   FRED_API_KEY=your_api_key_here")
  message("4. Restart R or run: readRenviron('.Renviron')")
  message("")
  stop("FRED_API_KEY not configured. See instructions above.")
} else {
  # Set the API key for fredr
  fredr::fredr_set_key(fred_key)
  message("FRED API key configured successfully.")

  # Test the connection
  message("Testing FRED API connection...")
  test_result <- tryCatch({
    fredr::fredr(series_id = "GNPCA", observation_start = as.Date("2020-01-01"))
    TRUE
  }, error = function(e) {
    message("Warning: FRED API test failed: ", e$message)
    FALSE
  })

  if (test_result) {
    message("FRED API connection successful!")
  }
}

# ============================================================
# SET GLOBAL OPTIONS
# ============================================================

message("\nSetting global options...")

options(
  # Avoid scientific notation
  scipen = 999,

  # Show warnings immediately
  warn = 1,

  # Timezone for dates
  tz = "Pacific/Auckland"
)

# ============================================================
# VERIFY DIRECTORY STRUCTURE
# ============================================================

message("\nVerifying directory structure...")

required_dirs <- c(
  here("topic01", "data", "raw", "fred"),
  here("topic01", "data", "raw", "imf"),
  here("topic01", "data", "processed"),
  here("topic01", "figures")
)

for (dir_path in required_dirs) {
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
    message("Created: ", dir_path)
  }
}
message("Directory structure verified.")

# ============================================================
# SUMMARY
# ============================================================

message("\n====================================")
message("Setup complete!")
message("====================================")
message("You can now run the data fetching scripts:")
message("  source('R/01_fetch_fred_data.R')")
message("  source('R/02_fetch_imf_data.R')")
message("  source('R/03_create_figures.R')")
message("")
message("Or run everything with:")
message("  source('R/04_master.R')")
message("====================================\n")
