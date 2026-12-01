# ============================================================
# ECONS301 Topic 1 - New Zealand Okun's Law
# ============================================================
# Creates a scatter plot of Okun's Law for New Zealand using
# real GDP growth and unemployment changes.
#
# Okun's Law: Negative relationship between GDP growth and
# changes in unemployment.
#
# Data: Q4 observations only (annual frequency using Q4 values)
#
# Usage: source("R/06_okuns_law.R")
# ============================================================

message("====================================")
message("Creating NZ Okun's Law Figure")
message("====================================")

# ============================================================
# SETUP
# ============================================================

library(fredr)
library(ggplot2)
library(dplyr)
library(readr)
library(lubridate)
library(here)
library(ggrepel)

# Set API key
fredr_set_key(Sys.getenv("FRED_API_KEY"))

# Load custom theme
source(here("R", "utils", "theme_econs301.R"))

# Paths
RAW_PATH <- here("topic01", "data", "raw", "fred")
PROCESSED_PATH <- here("topic01", "data", "processed")
FIGURE_PATH <- here("topic01", "figures")

# Configuration
START_DATE <- as.Date("1999-01-01")  # Start earlier to get 2000 growth
END_DATE <- Sys.Date()

# ============================================================
# FETCH NZ REAL GDP DATA
# ============================================================

fetch_nz_gdp <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "nz_gdp_level_raw.csv")

  if (use_cache && file.exists(cache_file)) {
    file_age <- difftime(Sys.time(), file.mtime(cache_file), units = "days")
    if (as.numeric(file_age) < 7) {
      message("Using cached NZ GDP level data")
      return(read_csv(cache_file, show_col_types = FALSE))
    }
  }

  message("\nFetching NZ real GDP LEVEL data from FRED...")

  # FRED series for NZ Real GDP LEVELS (not growth rates)
  # NGDPRSAXDCNZQ = Real GDP, Constant Prices, SA, Domestic Currency
  # NZLRGDPQDSNAQ = Real GDP, Quarterly, SA

  gdp_data <- tryCatch({
    # Try GDP level series (constant prices, SA)
    # NZLGDPRQPSMEI = Real GDP at Constant National Prices, Quarterly
    message("  Trying NZLGDPRQPSMEI (NZ Real GDP level, quarterly)...")
    data <- fredr(
      series_id = "NZLGDPRQPSMEI",
      observation_start = START_DATE,
      observation_end = END_DATE
    )

    if (is.null(data) || nrow(data) == 0) {
      # Try annual series and note for user
      message("  Trying alternative: NZLGDPRAPSMEI (annual)...")
      data <- fredr(
        series_id = "NZLGDPRAPSMEI",
        observation_start = START_DATE,
        observation_end = END_DATE
      )
    }

    if (is.null(data) || nrow(data) == 0) {
      # Fall back to growth rate series
      message("  Trying NAEXKP01NZQ657S (quarterly growth rates)...")
      data <- fredr(
        series_id = "NAEXKP01NZQ657S",
        observation_start = START_DATE,
        observation_end = END_DATE
      )
    }

    data
  }, error = function(e) {
    warning("Failed to fetch NZ GDP: ", e$message)
    return(NULL)
  })

  if (!is.null(gdp_data) && nrow(gdp_data) > 0) {
    gdp_data <- gdp_data |>
      select(date, value) |>
      rename(real_gdp = value)

    write_csv(gdp_data, cache_file)
    message("  Cached: ", cache_file)
    message("  Observations: ", nrow(gdp_data))
    message("  Date range: ", min(gdp_data$date), " to ", max(gdp_data$date))
    message("  Sample values: ", paste(head(gdp_data$real_gdp, 5), collapse = ", "))
  }

  gdp_data
}

# ============================================================
# LOAD AND PREPARE DATA
# ============================================================

message("\nLoading data...")

# Fetch GDP data
gdp_raw <- fetch_nz_gdp()

# Load unemployment data (already have this)
unemployment <- read_csv(file.path(PROCESSED_PATH, "unemployment.csv"),
                         show_col_types = FALSE) |>
  filter(country == "New Zealand")

# Check if we got GDP data
if (is.null(gdp_raw) || nrow(gdp_raw) == 0) {
  stop("Failed to fetch NZ GDP data. Check FRED API key and series IDs.")
}

message("\nGDP data loaded: ", nrow(gdp_raw), " quarterly observations")
message("Unemployment data loaded: ", nrow(unemployment), " observations")

# ============================================================
# PREPARE OKUN'S LAW DATA (Q4 observations only)
# ============================================================

message("\nPreparing Okun's Law data (Q4 observations)...")

# Check if GDP values are levels (large numbers) or growth rates (small numbers)
gdp_median <- median(gdp_raw$real_gdp, na.rm = TRUE)
is_level_data <- gdp_median > 100  # Levels are typically in billions

if (is_level_data) {
  message("  GDP data appears to be LEVELS (median = ", round(gdp_median, 0), ")")
  # Extract Q4 GDP observations and calculate year-on-year growth
  gdp_q4 <- gdp_raw |>
    mutate(
      year = year(date),
      quarter = quarter(date)
    ) |>
    filter(quarter == 4) |>
    arrange(year) |>
    mutate(
      gdp_growth = (real_gdp / lag(real_gdp) - 1) * 100
    ) |>
    filter(!is.na(gdp_growth)) |>
    select(year, gdp_growth)
} else {
  message("  GDP data appears to be YoY GROWTH RATES (median = ", round(gdp_median, 2), "%)")
  message("  Using Q4 YoY growth rate as annual growth")
  # Data is quarterly YoY growth rates - Q4 value represents annual growth
  gdp_q4 <- gdp_raw |>
    mutate(
      year = year(date),
      quarter = quarter(date)
    ) |>
    filter(quarter == 4) |>
    arrange(year) |>
    rename(gdp_growth = real_gdp) |>
    select(year, gdp_growth) |>
    filter(year >= 2000)
}

# Extract Q4 unemployment and calculate annual change
unemp_q4 <- unemployment |>
  mutate(
    year = year(date),
    quarter = quarter(date)
  ) |>
  filter(quarter == 4) |>
  arrange(year) |>
  mutate(
    unemp_change = unemployment_rate - lag(unemployment_rate)
  ) |>
  filter(!is.na(unemp_change)) |>
  select(year, unemployment_rate, unemp_change)

# Merge datasets
okun_data <- inner_join(gdp_q4, unemp_q4, by = "year") |>
  filter(year >= 2000)

# Print some diagnostics
message("\n  GDP growth range: ", round(min(okun_data$gdp_growth), 1), "% to ",
        round(max(okun_data$gdp_growth), 1), "%")
message("  Unemployment change range: ", round(min(okun_data$unemp_change), 1), " to ",
        round(max(okun_data$unemp_change), 1), " pp")

message(sprintf("  Okun's Law data: %d to %d (%d observations)",
                min(okun_data$year),
                max(okun_data$year),
                nrow(okun_data)))

# Save processed data
write_csv(okun_data, file.path(PROCESSED_PATH, "okuns_law.csv"))
message("  Saved to: ", file.path(PROCESSED_PATH, "okuns_law.csv"))

# ============================================================
# CREATE OKUN'S LAW FIGURE
# ============================================================

create_okuns_law_figure <- function(data) {
  message("\nCreating Okun's Law figure...")

  # Calculate regression
  lm_fit <- lm(unemp_change ~ gdp_growth, data = data)
  intercept <- coef(lm_fit)[1]
  slope <- coef(lm_fit)[2]
  r_squared <- summary(lm_fit)$r.squared

  # Format equation: Δu = a + b*g
  # Okun's Law typically shows: Δu = -β(g - g_bar)
  # Our simple form: Δu = a + b*g where b should be negative
  eq_label <- sprintf("Δu = %.2f %s %.2f × g\nR² = %.3f",
                      intercept,
                      ifelse(slope >= 0, "+", "−"),
                      abs(slope),
                      r_squared)

  # Calculate threshold growth (where Δu = 0)
  threshold_growth <- -intercept / slope

  # Add year labels
  plot_data <- data |>
    mutate(label_year = as.character(year))

  p <- ggplot(plot_data, aes(x = gdp_growth, y = unemp_change)) +
    # Add quadrant shading
    # Upper-left: low growth, rising unemployment (bad)
    annotate("rect",
             xmin = -Inf, xmax = threshold_growth,
             ymin = 0, ymax = Inf,
             fill = econs301_colors$accent, alpha = 0.05) +
    # Lower-right: high growth, falling unemployment (good)
    annotate("rect",
             xmin = threshold_growth, xmax = Inf,
             ymin = -Inf, ymax = 0,
             fill = econs301_colors$success, alpha = 0.05) +

    # Zero line for unemployment change
    geom_hline(yintercept = 0, linetype = "solid",
               color = econs301_colors$mutedtext, linewidth = 0.4) +

    # Vertical line at threshold growth
    geom_vline(xintercept = threshold_growth, linetype = "dashed",
               color = econs301_colors$mutedtext, linewidth = 0.4) +
    annotate("text",
             x = threshold_growth + 0.3,
             y = max(data$unemp_change) * 0.85,
             label = sprintf("g* ≈ %.1f%%", threshold_growth),
             color = econs301_colors$mutedtext,
             size = 3, hjust = 0) +

    # Points
    geom_point(color = econs301_colors$secondary, size = 3) +

    # Regression line
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                color = econs301_colors$accent, fill = econs301_colors$accent,
                linewidth = 1, alpha = 0.15) +

    # Regression equation
    annotate("text",
             x = min(data$gdp_growth) + 0.5,
             y = max(data$unemp_change) * 0.9,
             label = eq_label,
             color = econs301_colors$accent,
             size = 3.5,
             hjust = 0,
             fontface = "italic",
             lineheight = 0.9) +

    # Year labels
    geom_text_repel(
      aes(label = label_year),
      size = 2.5,
      color = econs301_colors$darktext,
      min.segment.length = 0.2,
      segment.color = econs301_colors$mutedtext,
      segment.size = 0.2,
      max.overlaps = 25
    ) +

    # Scales
    scale_x_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(-4, 8, by = 2)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, " pp"),
      breaks = seq(-2, 2, by = 0.5)
    ) +

    # Labels
    labs(
      title = "Okun's Law in New Zealand (2000-2024)",
      subtitle = "GDP growth vs change in unemployment (Q4 observations)",
      x = "Real GDP Growth (year-on-year)",
      y = "Change in Unemployment Rate",
      caption = "Source: OECD via FRED | Q4 observations each year"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_nz_okuns_law", FIGURE_PATH)

  # Print summary
  message("\n  Regression results:")
  message(sprintf("    Intercept: %.3f", intercept))
  message(sprintf("    Slope (β): %.3f", slope))
  message(sprintf("    R²: %.3f", r_squared))
  message(sprintf("    Threshold growth (g*): %.2f%%", threshold_growth))
  message("    Interpretation: GDP growth must exceed g* for unemployment to fall")

  return(p)
}

# ============================================================
# MAIN EXECUTION
# ============================================================

p <- create_okuns_law_figure(okun_data)

message("\n====================================")
message("Okun's Law figure created!")
message("====================================")
message("\nFile created:")
message("  - fig_nz_okuns_law.pdf / .png")
message("\nInclude in LaTeX with:")
message('  \\includegraphics[width=0.95\\textwidth]{fig_nz_okuns_law.pdf}')
message("====================================\n")
