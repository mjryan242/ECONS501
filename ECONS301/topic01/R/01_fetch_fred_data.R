# ============================================================
# ECONS301 Topic 1 - Fetch Data from FRED
# ============================================================
# Retrieves macroeconomic data from the Federal Reserve
# Economic Data (FRED) API for NZ, US, and Euro Area:
#   - Inflation (CPI annual % change)
#   - Unemployment rate
#   - Policy interest rates
#
# Data is cached to avoid repeated API calls.
#
# Usage: source("R/01_fetch_fred_data.R")
# ============================================================

message("====================================")
message("Fetching FRED Data")
message("====================================")

# ============================================================
# SETUP
# ============================================================

library(fredr)
library(dplyr)
library(readr)
library(purrr)
library(lubridate)
library(here)

# Set API key
fredr_set_key(Sys.getenv("FRED_API_KEY"))

# Configuration
START_DATE <- as.Date("2000-01-01")
END_DATE <- Sys.Date()
CACHE_DAYS <- 7  # Refresh cache after this many days

# Paths
RAW_PATH <- here("topic01", "data", "raw", "fred")
PROCESSED_PATH <- here("topic01", "data", "processed")

# Ensure directories exist
dir.create(RAW_PATH, recursive = TRUE, showWarnings = FALSE)
dir.create(PROCESSED_PATH, recursive = TRUE, showWarnings = FALSE)

# ============================================================
# HELPER FUNCTIONS
# ============================================================

#' Check if cached data is still valid
#' @param cache_file Path to cache file
#' @param max_age_days Maximum age in days
#' @return TRUE if cache is valid, FALSE otherwise
check_cache <- function(cache_file, max_age_days = CACHE_DAYS) {
  if (!file.exists(cache_file)) {
    return(FALSE)
  }
  age <- difftime(Sys.time(), file.mtime(cache_file), units = "days")
  return(as.numeric(age) < max_age_days)
}

#' Safely fetch a FRED series with error handling
#' @param series_id FRED series identifier
#' @param country_name Display name for the country
#' @return Data frame or NULL on error
safe_fredr <- function(series_id, country_name) {
  tryCatch({
    message("  Fetching ", country_name, " (", series_id, ")...")
    data <- fredr(
      series_id = series_id,
      observation_start = START_DATE,
      observation_end = END_DATE
    )
    data |>
      mutate(country = country_name) |>
      select(date, value, country)
  }, error = function(e) {
    warning("Failed to fetch ", series_id, ": ", e$message)
    return(NULL)
  })
}

# ============================================================
# INFLATION DATA
# ============================================================
# Series: Annual % change in CPI (World Bank via FRED)

fetch_inflation <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "inflation_raw.csv")

  if (use_cache && check_cache(cache_file)) {
    message("Using cached inflation data")
    return(read_csv(cache_file, show_col_types = FALSE))
  }

  message("\nFetching inflation data...")

  series_list <- list(
    "New Zealand"   = "FPCPITOTLZGNZL",
    "United States" = "FPCPITOTLZGUSA",
    "Euro Area"     = "FPCPITOTLZGEMU"
  )

  inflation_data <- map_dfr(names(series_list), function(country) {
    safe_fredr(series_list[[country]], country)
  })

  if (nrow(inflation_data) > 0) {
    # Cache raw data
    write_csv(inflation_data, cache_file)
    message("  Cached: ", cache_file)
  }

  inflation_data
}

# ============================================================
# UNEMPLOYMENT DATA
# ============================================================
# Series: Unemployment rate, seasonally adjusted

fetch_unemployment <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "unemployment_raw.csv")

  if (use_cache && check_cache(cache_file)) {
    message("Using cached unemployment data")
    return(read_csv(cache_file, show_col_types = FALSE))
  }

  message("\nFetching unemployment data...")

  series_list <- list(
    "New Zealand"   = "LRUNTTTTNZQ156S",  # OECD, quarterly
    "United States" = "UNRATE",            # BLS, monthly
    "Euro Area"     = "LRHUTTTTEZM156S"    # OECD, monthly
  )

  unemployment_data <- map_dfr(names(series_list), function(country) {
    safe_fredr(series_list[[country]], country)
  })

  if (nrow(unemployment_data) > 0) {
    write_csv(unemployment_data, cache_file)
    message("  Cached: ", cache_file)
  }

  unemployment_data
}

# ============================================================
# POLICY INTEREST RATES
# ============================================================
# Series: Central bank policy rates or close proxies

fetch_policy_rates <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "policy_rates_raw.csv")

  if (use_cache && check_cache(cache_file)) {
    message("Using cached policy rates data")
    return(read_csv(cache_file, show_col_types = FALSE))
  }

  message("\nFetching policy rates data...")

  # Note: NZ OCR not directly available, using 3-month interbank as proxy
  # ECB rate may have limited history
  series_list <- list(
    "New Zealand"   = "IR3TIB01NZM156N",  # 3-month interbank (proxy)
    "United States" = "FEDFUNDS",          # Fed Funds effective rate
    "Euro Area"     = "ECBDFR"             # ECB Deposit Facility Rate
  )

  # Try alternative ECB series if main one fails
  ecb_alternatives <- c("ECBDFR", "INTDSREZM193N", "IR3TIB01EZM156N")

  rates_data <- map_dfr(names(series_list), function(country) {
    result <- safe_fredr(series_list[[country]], country)

    # If ECB series failed, try alternatives
    if (is.null(result) && country == "Euro Area") {
      for (alt_series in ecb_alternatives[-1]) {
        message("  Trying alternative ECB series: ", alt_series)
        result <- safe_fredr(alt_series, country)
        if (!is.null(result) && nrow(result) > 0) break
      }
    }

    result
  })

  if (nrow(rates_data) > 0) {
    write_csv(rates_data, cache_file)
    message("  Cached: ", cache_file)
  }

  rates_data
}

# ============================================================
# PROCESS AND SAVE DATA
# ============================================================

process_and_save <- function() {
  # Fetch all data
  inflation_raw <- fetch_inflation()
  unemployment_raw <- fetch_unemployment()
  policy_rates_raw <- fetch_policy_rates()

  # Process inflation
  if (!is.null(inflation_raw) && nrow(inflation_raw) > 0) {
    inflation <- inflation_raw |>
      rename(inflation = value) |>
      filter(!is.na(inflation)) |>
      arrange(country, date)

    write_csv(inflation, file.path(PROCESSED_PATH, "inflation.csv"))
    message("\nProcessed inflation: ", nrow(inflation), " observations")
    message("  Date range: ", min(inflation$date), " to ", max(inflation$date))
    message("  Countries: ", paste(unique(inflation$country), collapse = ", "))
  }

  # Process unemployment
  if (!is.null(unemployment_raw) && nrow(unemployment_raw) > 0) {
    unemployment <- unemployment_raw |>
      rename(unemployment_rate = value) |>
      filter(!is.na(unemployment_rate)) |>
      arrange(country, date)

    write_csv(unemployment, file.path(PROCESSED_PATH, "unemployment.csv"))
    message("\nProcessed unemployment: ", nrow(unemployment), " observations")
    message("  Date range: ", min(unemployment$date), " to ", max(unemployment$date))
  }

  # Process policy rates
  if (!is.null(policy_rates_raw) && nrow(policy_rates_raw) > 0) {
    policy_rates <- policy_rates_raw |>
      rename(policy_rate = value) |>
      filter(!is.na(policy_rate)) |>
      arrange(country, date)

    write_csv(policy_rates, file.path(PROCESSED_PATH, "policy_rates.csv"))
    message("\nProcessed policy rates: ", nrow(policy_rates), " observations")
    message("  Date range: ", min(policy_rates$date), " to ", max(policy_rates$date))
  }

  message("\n====================================")
  message("FRED data fetch complete!")
  message("Data saved to: ", PROCESSED_PATH)
  message("====================================\n")
}

# ============================================================
# MAIN EXECUTION
# ============================================================

# Run if script is sourced directly
process_and_save()
