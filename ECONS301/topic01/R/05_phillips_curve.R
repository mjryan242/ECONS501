# ============================================================
# ECONS301 Topic 1 - New Zealand Phillips Curve
# ============================================================
# Creates a scatter plot of the empirical Phillips Curve for
# New Zealand using inflation and unemployment data.
#
# The Phillips Curve shows the historical relationship between
# inflation and unemployment - a key concept in macroeconomics.
#
# Data: Q4 observations only (matching Okun's Law approach)
#   - Inflation: Q4 year-on-year CPI change (quarterly data from FRED)
#   - Unemployment: Q4 unemployment rate (quarterly HLFS data)
#
# Usage: source("R/05_phillips_curve.R")
# ============================================================

message("====================================")
message("Creating NZ Phillips Curve Figure")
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
START_DATE <- as.Date("1999-01-01")
END_DATE <- Sys.Date()

# ============================================================
# FETCH QUARTERLY INFLATION DATA
# ============================================================

fetch_quarterly_inflation <- function(use_cache = TRUE) {
  cache_file <- file.path(RAW_PATH, "nz_inflation_quarterly_raw.csv")

  if (use_cache && file.exists(cache_file)) {
    file_age <- difftime(Sys.time(), file.mtime(cache_file), units = "days")
    if (as.numeric(file_age) < 7) {
      message("Using cached quarterly inflation data")
      return(read_csv(cache_file, show_col_types = FALSE))
    }
  }

  message("\nFetching quarterly inflation data from FRED...")

  # FRED series for NZ quarterly CPI inflation (year-on-year)
  # NZLCPIALLQINMEI = CPI All Items for NZ (YoY growth rate, quarterly)
  # CPALTT01NZQ657N = CPI All Items Total for NZ (growth rate previous period)

  inflation_data <- tryCatch({
    message("  Trying NZLCPIALLQINMEI (NZ CPI YoY, quarterly)...")
    data <- fredr(
      series_id = "NZLCPIALLQINMEI",
      observation_start = START_DATE,
      observation_end = END_DATE
    )

    if (is.null(data) || nrow(data) == 0) {
      message("  Trying alternative: CPALTT01NZQ659N...")
      data <- fredr(
        series_id = "CPALTT01NZQ659N",
        observation_start = START_DATE,
        observation_end = END_DATE
      )
    }

    data
  }, error = function(e) {
    warning("Failed to fetch NZ inflation: ", e$message)
    return(NULL)
  })

  if (!is.null(inflation_data) && nrow(inflation_data) > 0) {
    inflation_data <- inflation_data |>
      select(date, value) |>
      rename(cpi_index = value) |>
      arrange(date)

    # Check if data is CPI index (values > 50) or growth rates (values < 20)
    median_val <- median(inflation_data$cpi_index, na.rm = TRUE)

    if (median_val > 50) {
      message("  Data is CPI INDEX (median = ", round(median_val, 1), "), calculating YoY growth...")
      # Calculate year-on-year inflation from index
      inflation_data <- inflation_data |>
        mutate(
          inflation = (cpi_index / lag(cpi_index, 4) - 1) * 100
        ) |>
        filter(!is.na(inflation)) |>
        select(date, inflation)
    } else {
      message("  Data is already GROWTH RATES (median = ", round(median_val, 2), "%)")
      inflation_data <- inflation_data |>
        rename(inflation = cpi_index)
    }

    write_csv(inflation_data, cache_file)
    message("  Cached: ", cache_file)
    message("  Observations: ", nrow(inflation_data))
    message("  Date range: ", min(inflation_data$date), " to ", max(inflation_data$date))
    message("  Sample values: ", paste(round(head(inflation_data$inflation, 5), 2), collapse = ", "))
  }

  inflation_data
}

# ============================================================
# LOAD AND PREPARE DATA
# ============================================================

message("\nLoading data...")

# Fetch quarterly inflation data
inflation_raw <- fetch_quarterly_inflation()

# Load unemployment data (quarterly)
unemployment <- read_csv(file.path(PROCESSED_PATH, "unemployment.csv"),
                         show_col_types = FALSE) |>
  filter(country == "New Zealand")

# Check if we got inflation data
if (is.null(inflation_raw) || nrow(inflation_raw) == 0) {
  stop("Failed to fetch NZ quarterly inflation data. Check FRED API key and series IDs.")
}

message("\nInflation data loaded: ", nrow(inflation_raw), " quarterly observations")
message("Unemployment data loaded: ", nrow(unemployment), " observations")

# ============================================================
# PREPARE PHILLIPS CURVE DATA (Q4 observations only)
# ============================================================

message("\nPreparing Phillips Curve data (Q4 observations)...")

# Extract Q4 inflation
inflation_q4 <- inflation_raw |>
  mutate(
    year = year(date),
    quarter = quarter(date)
  ) |>
  filter(quarter == 4) |>
  select(year, inflation)

# Extract Q4 unemployment
unemployment_q4 <- unemployment |>
  mutate(
    year = year(date),
    quarter = quarter(date)
  ) |>
  filter(quarter == 4) |>
  select(year, unemployment = unemployment_rate)

# Merge datasets
phillips_data <- inner_join(inflation_q4, unemployment_q4, by = "year") |>
  filter(year >= 2000)

message(sprintf("  Phillips Curve data: %d to %d (%d observations)",
                min(phillips_data$year),
                max(phillips_data$year),
                nrow(phillips_data)))
message(sprintf("  Inflation range: %.1f%% to %.1f%%",
                min(phillips_data$inflation),
                max(phillips_data$inflation)))
message(sprintf("  Unemployment range: %.1f%% to %.1f%%",
                min(phillips_data$unemployment),
                max(phillips_data$unemployment)))

# Save processed data
write_csv(phillips_data, file.path(PROCESSED_PATH, "phillips_curve.csv"))
message("  Saved to: ", file.path(PROCESSED_PATH, "phillips_curve.csv"))

# ============================================================
# CREATE PHILLIPS CURVE FIGURE
# ============================================================

create_phillips_curve <- function(data) {
  message("\nCreating Phillips Curve figure...")

  # Define periods for coloring
  plot_data <- data |>
    mutate(
      period = case_when(
        year >= 2000 & year <= 2007 ~ "Pre-GFC (2000-2007)",
        year >= 2008 & year <= 2012 ~ "GFC & Recovery (2008-2012)",
        year >= 2013 & year <= 2019 ~ "Low Inflation (2013-2019)",
        year >= 2020 ~ "COVID Era (2020+)",
        TRUE ~ "Other"
      ),
      # Years to label (interesting points)
      label_year = case_when(
        year %in% c(2000, 2008, 2011, 2015, 2020, 2022, 2024) ~ as.character(year),
        TRUE ~ ""
      )
    )

  # Period colors
  period_colors <- c(
    "Pre-GFC (2000-2007)" = econs301_colors$secondary,      # Blue
    "GFC & Recovery (2008-2012)" = econs301_colors$accent,  # Red
    "Low Inflation (2013-2019)" = econs301_colors$success,  # Green
    "COVID Era (2020+)" = "#9B59B6"                          # Purple
  )

  # Create the plot
  p <- ggplot(plot_data, aes(x = unemployment, y = inflation)) +
    # Add quadrant shading
    annotate("rect",
             xmin = -Inf, xmax = 4.5,  # Low unemployment threshold
             ymin = 3, ymax = Inf,      # High inflation threshold
             fill = econs301_colors$accent, alpha = 0.05) +
    annotate("text",
             x = 3.8, y = 6.5,
             label = "Overheating",
             color = econs301_colors$mutedtext,
             size = 2.5, fontface = "italic") +

    # RBNZ target band (1-3%)
    annotate("rect",
             xmin = -Inf, xmax = Inf,
             ymin = 1, ymax = 3,
             fill = econs301_colors$success, alpha = 0.08) +
    annotate("text",
             x = 6.3, y = 2,
             label = "RBNZ\nTarget\n(1-3%)",
             color = econs301_colors$success,
             size = 2.2, fontface = "italic",
             lineheight = 0.8) +

    # Add 2% target line
    geom_hline(yintercept = 2, linetype = "dashed",
               color = econs301_colors$mutedtext, linewidth = 0.4) +

    # Points colored by period
    geom_point(aes(color = period), size = 3, alpha = 0.85) +

    # Add year labels for key points
    geom_text_repel(
      aes(label = label_year),
      size = 2.8,
      color = econs301_colors$darktext,
      min.segment.length = 0.3,
      segment.color = econs301_colors$mutedtext,
      segment.size = 0.3,
      box.padding = 0.4,
      point.padding = 0.3,
      max.overlaps = 15,
      show.legend = FALSE
    ) +

    # Scales
    scale_color_manual(values = period_colors, name = NULL) +
    scale_x_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(3, 7, by = 0.5),
      limits = c(3, 7)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(0, 8, by = 1),
      limits = c(0, 8)
    ) +

    # Labels
    labs(
      title = "The New Zealand Phillips Curve (2000-2024)",
      subtitle = "Relationship between inflation and unemployment (Q4 observations)",
      x = "Unemployment Rate",
      y = "Inflation Rate (CPI, YoY)",
      caption = "Source: Stats NZ via FRED | Q4 observations each year"
    ) +

    # Theme
    theme_econs301() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      legend.box.spacing = unit(0.2, "cm"),
      legend.text = element_text(size = 8),
      legend.key.size = unit(0.4, "cm")
    )

  # Save figure
  save_figure(p, "fig_nz_phillips", FIGURE_PATH)

  return(p)
}

# ============================================================
# ALTERNATIVE: SIMPLE VERSION (no period coloring)
# ============================================================

create_phillips_curve_simple <- function(data) {
  message("\nCreating simple Phillips Curve figure...")

  # Add year labels for all points
  plot_data <- data |>
    mutate(label_year = as.character(year))

  # Calculate regression for equation display
  lm_fit <- lm(inflation ~ unemployment, data = plot_data)
  intercept <- coef(lm_fit)[1]
  slope <- coef(lm_fit)[2]
  r_squared <- summary(lm_fit)$r.squared

  # Format equation string
  eq_label <- sprintf("π = %.2f %s %.2fu\nR² = %.3f",
                      intercept,
                      ifelse(slope >= 0, "+", "−"),
                      abs(slope),
                      r_squared)

  # Print regression results
  message(sprintf("  Regression: π = %.3f %s %.3f × u",
                  intercept,
                  ifelse(slope >= 0, "+", "-"),
                  abs(slope)))
  message(sprintf("  R² = %.3f", r_squared))

  p <- ggplot(plot_data, aes(x = unemployment, y = inflation)) +
    # RBNZ target band
    annotate("rect",
             xmin = -Inf, xmax = Inf,
             ymin = 1, ymax = 3,
             fill = econs301_colors$success, alpha = 0.1) +

    # 2% target line
    geom_hline(yintercept = 2, linetype = "dashed",
               color = econs301_colors$mutedtext, linewidth = 0.5) +
    annotate("text",
             x = 6.5, y = 2.4,
             label = "2% target",
             color = econs301_colors$mutedtext,
             size = 3) +

    # Points
    geom_point(color = econs301_colors$secondary, size = 3) +

    # Add regression line
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                color = econs301_colors$accent, fill = econs301_colors$accent,
                linewidth = 1, alpha = 0.15) +

    # Add regression equation
    annotate("text",
             x = 3.5, y = 7.2,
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
      breaks = seq(3, 7, by = 0.5),
      limits = c(3, 7)
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(0, 8, by = 1),
      limits = c(0, 8)
    ) +

    # Labels
    labs(
      title = "The New Zealand Phillips Curve (2000-2024)",
      subtitle = "Q4 inflation (YoY) vs Q4 unemployment rate",
      x = "Unemployment Rate",
      y = "Inflation Rate (CPI, YoY)",
      caption = "Source: Stats NZ via FRED | Q4 observations each year"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_nz_phillips_simple", FIGURE_PATH)

  return(p)
}

# ============================================================
# MAIN EXECUTION
# ============================================================

# Create both versions
p1 <- create_phillips_curve(phillips_data)
p2 <- create_phillips_curve_simple(phillips_data)

message("\n====================================")
message("Phillips Curve figures created!")
message("====================================")
message("\nFiles created:")
message("  - fig_nz_phillips.pdf / .png (with period colors)")
message("  - fig_nz_phillips_simple.pdf / .png (simple version with regression)")
message("\nData methodology:")
message("  - Inflation: Q4 year-on-year CPI change (quarterly FRED data)")
message("  - Unemployment: Q4 unemployment rate (quarterly HLFS)")
message("\nInclude in LaTeX with:")
message('  \\includegraphics[width=0.95\\textwidth]{fig_nz_phillips.pdf}')
message("====================================\n")
