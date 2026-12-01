# ============================================================
# ECONS301 Topic 1 - Create Figures
# ============================================================
# Generates publication-quality figures for Topic 1 slides:
#   1. Inflation comparison (NZ, US, Euro Area)
#   2. Unemployment rate comparison
#   3. Policy interest rates comparison
#   4. Government debt as % of GDP
#
# Figures are saved as PDF (vector) and PNG (raster) for
# inclusion in LaTeX Beamer slides.
#
# Usage: source("R/03_create_figures.R")
# ============================================================

message("====================================")
message("Creating Topic 1 Figures")
message("====================================")

# ============================================================
# SETUP
# ============================================================

library(ggplot2)
library(dplyr)
library(readr)
library(scales)
library(lubridate)
library(here)

# Load custom theme
source(here("R", "utils", "theme_econs301.R"))

# Paths
DATA_PATH <- here("topic01", "data", "processed")
FIGURE_PATH <- here("topic01", "figures")

# Ensure figure directory exists
dir.create(FIGURE_PATH, recursive = TRUE, showWarnings = FALSE)

# ============================================================
# FIGURE 1: INFLATION COMPARISON
# ============================================================

create_inflation_figure <- function() {
  message("\nCreating inflation figure...")

  # Load data
  inflation <- read_csv(file.path(DATA_PATH, "inflation.csv"),
                        show_col_types = FALSE)

  # Create plot
  p <- ggplot(inflation, aes(x = date, y = inflation, color = country)) +
    # Add reference line for 2% target
    geom_hline(yintercept = 2, linetype = "dashed",
               color = econs301_colors$mutedtext, linewidth = 0.5) +
    annotate("text",
             x = min(inflation$date) + years(2),
             y = 2.7,
             label = "2% target",
             color = econs301_colors$mutedtext,
             size = 3,
             hjust = 0) +

    # Main line plot
    geom_line(linewidth = 1.1) +

    # Scales
    scale_color_econs301() +
    scale_x_date(
      date_breaks = "5 years",
      date_labels = "%Y",
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(-2, 16, by = 2),
      limits = c(NA, NA)
    ) +

    # Labels
    labs(
      title = "Annual Inflation Rate",
      subtitle = "Consumer Price Index, year-over-year percentage change",
      x = NULL,
      y = NULL,
      caption = "Source: World Bank via FRED"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_inflation", FIGURE_PATH)

  return(p)
}

# ============================================================
# FIGURE 2: UNEMPLOYMENT COMPARISON
# ============================================================

create_unemployment_figure <- function() {
  message("\nCreating unemployment figure...")

  # Load data
  unemployment <- read_csv(file.path(DATA_PATH, "unemployment.csv"),
                           show_col_types = FALSE)

  # Aggregate to quarterly for NZ consistency
  unemployment_q <- unemployment |>
    mutate(quarter = floor_date(date, "quarter")) |>
    group_by(quarter, country) |>
    summarise(unemployment_rate = mean(unemployment_rate, na.rm = TRUE),
              .groups = "drop") |>
    rename(date = quarter)

  # Create plot
  p <- ggplot(unemployment_q, aes(x = date, y = unemployment_rate, color = country)) +
    # GFC shading
    annotate("rect",
             xmin = as.Date("2008-09-01"), xmax = as.Date("2009-12-01"),
             ymin = -Inf, ymax = Inf,
             fill = econs301_colors$mutedtext, alpha = 0.12) +
    annotate("text",
             x = as.Date("2009-03-01"),
             y = 14,
             label = "GFC",
             color = econs301_colors$mutedtext,
             size = 2.8,
             fontface = "italic") +

    # COVID shading
    annotate("rect",
             xmin = as.Date("2020-03-01"), xmax = as.Date("2021-06-01"),
             ymin = -Inf, ymax = Inf,
             fill = econs301_colors$accent, alpha = 0.1) +
    annotate("text",
             x = as.Date("2020-09-01"),
             y = 14,
             label = "COVID-19",
             color = econs301_colors$mutedtext,
             size = 2.8,
             fontface = "italic") +

    # Main line plot
    geom_line(linewidth = 1.1) +

    # Scales
    scale_color_econs301() +
    scale_x_date(
      date_breaks = "5 years",
      date_labels = "%Y",
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(0, 16, by = 2),
      limits = c(0, NA)
    ) +

    # Labels
    labs(
      title = "Unemployment Rate",
      subtitle = "Percent of labour force, seasonally adjusted",
      x = NULL,
      y = NULL,
      caption = "Source: OECD, BLS via FRED"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_unemployment", FIGURE_PATH)

  return(p)
}

# ============================================================
# FIGURE 3: POLICY INTEREST RATES
# ============================================================

create_policy_rates_figure <- function() {
  message("\nCreating policy rates figure...")

  # Load data
  rates <- read_csv(file.path(DATA_PATH, "policy_rates.csv"),
                    show_col_types = FALSE)

  # Aggregate to monthly
  rates_m <- rates |>
    mutate(month = floor_date(date, "month")) |>
    group_by(month, country) |>
    summarise(policy_rate = mean(policy_rate, na.rm = TRUE),
              .groups = "drop") |>
    rename(date = month)

  # Create plot
  p <- ggplot(rates_m, aes(x = date, y = policy_rate, color = country)) +
    # Zero line
    geom_hline(yintercept = 0, linetype = "solid",
               color = econs301_colors$mutedtext, linewidth = 0.4) +

    # GFC shading
    annotate("rect",
             xmin = as.Date("2008-09-01"), xmax = as.Date("2009-12-01"),
             ymin = -Inf, ymax = Inf,
             fill = econs301_colors$mutedtext, alpha = 0.12) +

    # COVID shading
    annotate("rect",
             xmin = as.Date("2020-03-01"), xmax = as.Date("2021-06-01"),
             ymin = -Inf, ymax = Inf,
             fill = econs301_colors$accent, alpha = 0.1) +

    # Main line plot
    geom_line(linewidth = 1.1) +

    # Scales
    scale_color_manual(
      values = country_colors,
      labels = c("New Zealand" = "New Zealand*",
                 "United States" = "United States",
                 "Euro Area" = "Euro Area")
    ) +
    scale_x_date(
      date_breaks = "5 years",
      date_labels = "%Y",
      expand = expansion(mult = c(0.02, 0.02))
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(-1, 9, by = 1)
    ) +

    # Labels
    labs(
      title = "Policy Interest Rates",
      subtitle = "Central bank policy rates (NZ: 3-month interbank, US: Fed Funds, Euro: ECB rate)",
      x = NULL,
      y = NULL,
      caption = "Source: RBNZ, Federal Reserve, ECB via FRED"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_policy_rates", FIGURE_PATH)

  return(p)
}

# ============================================================
# FIGURE 4: GOVERNMENT DEBT
# ============================================================

create_debt_figure <- function() {
  message("\nCreating government debt figure...")

  # Load data
  debt <- read_csv(file.path(DATA_PATH, "govt_debt.csv"),
                   show_col_types = FALSE)

  # Create plot
  p <- ggplot(debt, aes(x = date, y = debt_gdp, color = country)) +
    # Forecast line at 2025
    geom_vline(xintercept = as.Date("2025-01-01"), linetype = "dashed",
               color = econs301_colors$mutedtext, linewidth = 0.5) +
    annotate("text",
             x = as.Date("2025-04-01"),
             y = 125,
             label = "IMF forecast \u2192",
             color = econs301_colors$mutedtext,
             size = 2.8,
             hjust = 0,
             fontface = "italic") +

    # Main line plot
    geom_line(linewidth = 1.1) +
    geom_point(data = debt |> filter(year == max(year)),
               size = 2.5) +

    # Scales
    scale_color_econs301() +
    scale_x_date(
      date_breaks = "5 years",
      date_labels = "%Y",
      expand = expansion(mult = c(0.02, 0.05))
    ) +
    scale_y_continuous(
      labels = function(x) paste0(x, "%"),
      breaks = seq(0, 140, by = 20),
      limits = c(0, NA)
    ) +

    # Labels
    labs(
      title = "Government Debt",
      subtitle = "General government gross debt as percent of GDP",
      x = NULL,
      y = NULL,
      caption = "Source: IMF World Economic Outlook"
    ) +

    # Theme
    theme_econs301()

  # Save figure
  save_figure(p, "fig_govt_debt", FIGURE_PATH)

  return(p)
}

# ============================================================
# MAIN EXECUTION
# ============================================================

create_all_figures <- function() {
  message("\n====================================")
  message("Generating all figures...")
  message("====================================")

  # Check that data files exist
  required_files <- c("inflation.csv", "unemployment.csv",
                      "policy_rates.csv", "govt_debt.csv")

  missing_files <- required_files[!file.exists(file.path(DATA_PATH, required_files))]

  if (length(missing_files) > 0) {
    stop("Missing data files: ", paste(missing_files, collapse = ", "),
         "\nRun 01_fetch_fred_data.R and 02_fetch_imf_data.R first.")
  }

  # Create all figures
  fig1 <- create_inflation_figure()
  fig2 <- create_unemployment_figure()
  fig3 <- create_policy_rates_figure()
  fig4 <- create_debt_figure()

  message("\n====================================")
  message("All figures created successfully!")
  message("Saved to: ", FIGURE_PATH)
  message("====================================")
  message("\nFiles created:")
  message("  - fig_inflation.pdf / .png")
  message("  - fig_unemployment.pdf / .png")
  message("  - fig_policy_rates.pdf / .png")
  message("  - fig_govt_debt.pdf / .png")
  message("\nInclude in LaTeX with:")
  message('  \\includegraphics[width=0.95\\textwidth]{fig_inflation.pdf}')
  message("====================================\n")

  invisible(list(
    inflation = fig1,
    unemployment = fig2,
    policy_rates = fig3,
    govt_debt = fig4
  ))
}

# Run
create_all_figures()
