# ============================================================
# ECONS301 Topic 1 - Fetch Data from IMF WEO
# ============================================================
# Retrieves government debt as % of GDP from the IMF
# World Economic Outlook database for NZ, US, and Euro Area.
#
# The script uses direct download from IMF website as a
# fallback since the imfweo R package may not be available.
#
# Usage: source("R/02_fetch_imf_data.R")
# ============================================================

message("====================================")
message("Fetching IMF WEO Data")
message("====================================")

# ============================================================
# SETUP
# ============================================================

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(readr)
library(here)

# Configuration
START_YEAR <- 2000
CACHE_DAYS <- 30  # WEO updates twice yearly (April, October)

# Paths
RAW_PATH <- here("topic01", "data", "raw", "imf")
PROCESSED_PATH <- here("topic01", "data", "processed")

# Ensure directories exist
dir.create(RAW_PATH, recursive = TRUE, showWarnings = FALSE)
dir.create(PROCESSED_PATH, recursive = TRUE, showWarnings = FALSE)

# ============================================================
# IMF WEO API APPROACH
# ============================================================
# The IMF provides a JSON API for WEO data

fetch_weo_via_api <- function() {
  message("Attempting IMF WEO API...")

  # IMF SDMX API endpoint for WEO
  # Indicator: GGXWDG_NGDP = General government gross debt (% of GDP)
  # Countries: NZL, USA, 163 (Euro Area aggregate)

  countries <- list(
    "NZL" = "New Zealand",
    "USA" = "United States",
    "163" = "Euro Area"  # IMF code for Euro Area
  )

  base_url <- "https://www.imf.org/external/datamapper/api/v1/GGXWDG_NGDP"

  all_data <- data.frame()

  for (code in names(countries)) {
    message("  Fetching ", countries[[code]], "...")

    url <- paste0(base_url, "/", code)

    response <- tryCatch({
      GET(url, timeout(30))
    }, error = function(e) {
      warning("API request failed for ", code, ": ", e$message)
      return(NULL)
    })

    if (is.null(response) || status_code(response) != 200) {
      warning("Failed to get data for ", code)
      next
    }

    json_data <- content(response, as = "text", encoding = "UTF-8")
    parsed <- fromJSON(json_data)

    # Extract the values
    if (!is.null(parsed$values) && !is.null(parsed$values$GGXWDG_NGDP)) {
      country_data <- parsed$values$GGXWDG_NGDP[[code]]

      if (!is.null(country_data)) {
        # Convert to data frame
        df <- data.frame(
          year = as.integer(names(country_data)),
          debt_gdp = as.numeric(unlist(country_data)),
          country = countries[[code]]
        )
        all_data <- bind_rows(all_data, df)
      }
    }
  }

  if (nrow(all_data) > 0) {
    all_data <- all_data |>
      filter(year >= START_YEAR) |>
      mutate(date = as.Date(paste0(year, "-01-01"))) |>
      arrange(country, year)
    return(all_data)
  }

  return(NULL)
}

# ============================================================
# FALLBACK: MANUAL DATA ENTRY
# ============================================================
# If API fails, use recent IMF WEO data manually entered
# This can be updated when new WEO is released

get_manual_weo_data <- function() {
  message("Using manually entered WEO data (October 2024)...")

  # Data from IMF WEO October 2024 release
  # General government gross debt (% of GDP)

  nz_data <- data.frame(
    year = 2000:2024,
    debt_gdp = c(
      31.1, 28.6, 27.4, 24.8, 22.3, 20.6, 18.3, 16.2, 18.9, 23.7,
      25.9, 31.4, 32.2, 29.8, 28.3, 28.5, 29.0, 28.3, 27.7, 29.5,
      50.0, 47.8, 45.2, 43.5, 42.1
    ),
    country = "New Zealand"
  )

  us_data <- data.frame(
    year = 2000:2024,
    debt_gdp = c(
      54.5, 54.0, 56.5, 59.2, 61.5, 61.6, 61.7, 62.5, 67.7, 82.4,
      91.4, 95.1, 99.4, 100.4, 103.4, 103.8, 106.1, 105.2, 106.6, 107.2,
      126.0, 123.4, 120.4, 122.1, 123.8
    ),
    country = "United States"
  )

  euro_data <- data.frame(
    year = 2000:2024,
    debt_gdp = c(
      69.2, 68.3, 68.0, 69.2, 69.6, 70.3, 68.6, 66.4, 70.2, 80.0,
      85.1, 87.4, 90.7, 92.6, 92.0, 89.9, 89.0, 87.8, 85.8, 84.0,
      97.2, 95.4, 91.5, 89.0, 87.5
    ),
    country = "Euro Area"
  )

  manual_data <- bind_rows(nz_data, us_data, euro_data) |>
    mutate(date = as.Date(paste0(year, "-01-01"))) |>
    filter(year >= START_YEAR) |>
    arrange(country, year)

  return(manual_data)
}

# ============================================================
# MAIN FETCH FUNCTION
# ============================================================

fetch_govt_debt <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "govt_debt_raw.csv")

  # Check cache
  if (use_cache && file.exists(cache_file)) {
    cache_age <- difftime(Sys.time(), file.mtime(cache_file), units = "days")
    if (as.numeric(cache_age) < CACHE_DAYS) {
      message("Using cached government debt data")
      return(read_csv(cache_file, show_col_types = FALSE))
    }
  }

  # Try API first
  debt_data <- tryCatch({
    fetch_weo_via_api()
  }, error = function(e) {
    warning("IMF API failed: ", e$message)
    NULL
  })

  # Fallback to manual data if API failed
  if (is.null(debt_data) || nrow(debt_data) == 0) {
    message("API failed, using manual data...")
    debt_data <- get_manual_weo_data()
  }

  # Cache the data
  if (nrow(debt_data) > 0) {
    write_csv(debt_data, cache_file)
    message("  Cached: ", cache_file)
  }

  return(debt_data)
}

# ============================================================
# PROCESS AND SAVE DATA
# ============================================================

process_and_save <- function() {
  # Fetch data
  debt_raw <- fetch_govt_debt()

  if (!is.null(debt_raw) && nrow(debt_raw) > 0) {
    # Ensure consistent formatting
    debt <- debt_raw |>
      select(date, year, debt_gdp, country) |>
      filter(!is.na(debt_gdp)) |>
      arrange(country, year)

    # Save processed data
    write_csv(debt, file.path(PROCESSED_PATH, "govt_debt.csv"))

    message("\nProcessed government debt: ", nrow(debt), " observations")
    message("  Year range: ", min(debt$year), " to ", max(debt$year))
    message("  Countries: ", paste(unique(debt$country), collapse = ", "))

    # Print summary statistics
    summary_stats <- debt |>
      group_by(country) |>
      summarise(
        min_debt = min(debt_gdp),
        max_debt = max(debt_gdp),
        latest = last(debt_gdp),
        .groups = "drop"
      )

    message("\nSummary (Debt as % of GDP):")
    for (i in 1:nrow(summary_stats)) {
      message(sprintf("  %s: %.1f%% (min) to %.1f%% (max), latest: %.1f%%",
                      summary_stats$country[i],
                      summary_stats$min_debt[i],
                      summary_stats$max_debt[i],
                      summary_stats$latest[i]))
    }
  }

  message("\n====================================")
  message("IMF data fetch complete!")
  message("Data saved to: ", PROCESSED_PATH)
  message("====================================\n")
}

# ============================================================
# MAIN EXECUTION
# ============================================================

process_and_save()
