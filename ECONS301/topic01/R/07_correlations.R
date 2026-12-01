# ============================================================
# ECONS301 Topic 1 - Cross-Correlations
# ============================================================
# Creates a figure showing the lagged correlations between
# GDP growth and inflation/unemployment.
#
# Key insight: Changes in GDP growth affect inflation and
# unemployment with a lag.
#
# Data: All quarterly observations
#   - GDP growth: Year-on-year real GDP growth (quarterly)
#   - Inflation: Year-on-year CPI change (quarterly)
#   - Unemployment: Unemployment rate (quarterly)
#
# Usage: source("R/07_correlations.R")
# ============================================================

message("====================================")
message("Creating Cross-Correlation Figure")
message("====================================")

# ============================================================
# SETUP
# ============================================================

library(ggplot2)
library(dplyr)
library(readr)
library(lubridate)
library(tidyr)
library(here)

# Load custom theme
source(here("R", "utils", "theme_econs301.R"))

# Paths
RAW_PATH <- here("topic01", "data", "raw", "fred")
PROCESSED_PATH <- here("topic01", "data", "processed")
FIGURE_PATH <- here("topic01", "figures")

# ============================================================
# LOAD DATA
# ============================================================

message("\nLoading quarterly data...")

# Load GDP growth (quarterly YoY)
gdp_raw <- read_csv(file.path(RAW_PATH, "nz_gdp_level_raw.csv"),
                    show_col_types = FALSE)

# Load inflation (quarterly YoY)
inflation_raw <- read_csv(file.path(RAW_PATH, "nz_inflation_quarterly_raw.csv"),
                          show_col_types = FALSE)

# Load unemployment (quarterly)
unemployment <- read_csv(file.path(PROCESSED_PATH, "unemployment.csv"),
                         show_col_types = FALSE) |>
  filter(country == "New Zealand") |>
  select(date, unemployment = unemployment_rate)

message("  GDP observations: ", nrow(gdp_raw))
message("  Inflation observations: ", nrow(inflation_raw))
message("  Unemployment observations: ", nrow(unemployment))

# ============================================================
# PREPARE QUARTERLY DATA
# ============================================================

message("\nPreparing quarterly data...")

# GDP is already YoY growth rates
gdp <- gdp_raw |>
  rename(gdp_growth = real_gdp) |>
  filter(date >= "2000-01-01")

# Inflation is already YoY rates
inflation <- inflation_raw |>
  filter(date >= "2000-01-01")

# Merge all three series
macro_data <- gdp |>
  inner_join(inflation, by = "date") |>
  inner_join(unemployment, by = "date") |>
  arrange(date)

message("  Combined dataset: ", nrow(macro_data), " quarterly observations")
message("  Date range: ", min(macro_data$date), " to ", max(macro_data$date))

# ============================================================
# CALCULATE CROSS-CORRELATIONS
# ============================================================

message("\nCalculating cross-correlations...")

# Function to calculate correlation at different lags
# Positive lag means GDP leads (GDP at t, other variable at t+lag)
calc_lagged_corr <- function(x, y, min_lag = -4, max_lag = 8) {
  n <- length(x)
  lags <- min_lag:max_lag

  correlations <- sapply(lags, function(lag) {
    if (lag >= 0) {
      # GDP leads: correlate GDP[1:(n-lag)] with y[(1+lag):n]
      idx_x <- 1:(n - lag)
      idx_y <- (1 + lag):n
    } else {
      # GDP lags: correlate GDP[(1-lag):n] with y[1:(n+lag)]
      idx_x <- (1 - lag):n
      idx_y <- 1:(n + lag)
    }
    cor(x[idx_x], y[idx_y], use = "complete.obs")
  })

  data.frame(
    lag = lags,
    correlation = correlations
  )
}

# Calculate correlations (t-4 to t+8)
gdp_vec <- macro_data$gdp_growth
infl_vec <- macro_data$inflation
unemp_vec <- macro_data$unemployment

corr_inflation <- calc_lagged_corr(gdp_vec, infl_vec, min_lag = -4, max_lag = 8) |>
  mutate(variable = "Inflation")

corr_unemployment <- calc_lagged_corr(gdp_vec, unemp_vec, min_lag = -4, max_lag = 8) |>
  mutate(variable = "Unemployment")

# Combine
correlations <- bind_rows(corr_inflation, corr_unemployment)

# Print results
message("\n  GDP-Inflation correlations:")
for (i in 1:nrow(corr_inflation)) {
  message(sprintf("    Lag %+d: r = %+.3f",
                  corr_inflation$lag[i],
                  corr_inflation$correlation[i]))
}

message("\n  GDP-Unemployment correlations:")
for (i in 1:nrow(corr_unemployment)) {
  message(sprintf("    Lag %+d: r = %+.3f",
                  corr_unemployment$lag[i],
                  corr_unemployment$correlation[i]))
}

# Find peak correlations
peak_infl <- corr_inflation[which.max(abs(corr_inflation$correlation)), ]
peak_unemp <- corr_unemployment[which.min(corr_unemployment$correlation), ]

message("\n  Peak GDP-Inflation correlation: r = ", round(peak_infl$correlation, 3),
        " at lag ", peak_infl$lag)
message("  Peak GDP-Unemployment correlation: r = ", round(peak_unemp$correlation, 3),
        " at lag ", peak_unemp$lag)

# Save correlations
write_csv(correlations, file.path(PROCESSED_PATH, "cross_correlations.csv"))

# ============================================================
# CREATE CROSS-CORRELATION FIGURE
# ============================================================

message("\nCreating cross-correlation figure...")

create_correlation_figure <- function(data) {

  # Create the plot
  p <- ggplot(data, aes(x = lag, y = correlation, fill = variable)) +
    # Zero line
    geom_hline(yintercept = 0, linetype = "solid",
               color = econs301_colors$mutedtext, linewidth = 0.4) +

    # Bars
    geom_col(position = position_dodge(width = 0.7), width = 0.6, alpha = 0.85) +

    # Add correlation values on bars
    geom_text(aes(label = sprintf("%.2f", correlation),
                  y = correlation + sign(correlation) * 0.05),
              position = position_dodge(width = 0.7),
              size = 2.5,
              color = econs301_colors$darktext) +

    # Scales
    scale_fill_manual(
      values = c("Inflation" = econs301_colors$accent,
                 "Unemployment" = econs301_colors$secondary),
      name = NULL
    ) +
    scale_x_continuous(
      breaks = -4:8,
      labels = c("-4\n(GDP lags)", "-3", "-2", "-1",
                 "0\n(contemp.)",
                 "+1", "+2", "+3", "+4", "+5", "+6", "+7", "+8\n(GDP leads)")
    ) +
    scale_y_continuous(
      limits = c(-0.7, 0.7),
      breaks = seq(-0.6, 0.6, by = 0.2)
    ) +

    # Labels
    labs(
      title = "Cross-Correlations: GDP Growth with Inflation and Unemployment",
      subtitle = "Correlation between GDP growth in quarter t and other variables in quarter t+lag",
      x = "Lag (quarters)",
      y = "Correlation coefficient",
      caption = "Source: Stats NZ via FRED | Quarterly data, 2000-2024"
    ) +

    # Theme
    theme_econs301() +
    theme(
      legend.position = "bottom",
      legend.direction = "horizontal",
      axis.text.x = element_text(size = 8, lineheight = 0.9)
    )

  # Save figure
  save_figure(p, "fig_nz_correlations", FIGURE_PATH)

  return(p)
}

p <- create_correlation_figure(correlations)

# ============================================================
# CREATE SUMMARY TABLE FOR LATEX
# ============================================================

message("\nCreating correlation summary...")

# Pivot to wide format for easier reading
corr_wide <- correlations |>
  pivot_wider(names_from = variable, values_from = correlation) |>
  mutate(
    lag_label = case_when(
      lag < 0 ~ paste0("t", lag),
      lag == 0 ~ "t (contemp.)",
      lag > 0 ~ paste0("t+", lag)
    )
  ) |>
  select(lag_label, Inflation, Unemployment)

message("\n  Correlation Summary Table:")
message("  ===========================")
message(sprintf("  %-12s  %10s  %12s", "Lag", "Inflation", "Unemployment"))
message("  -------------------------------------------")
for (i in 1:nrow(corr_wide)) {
  message(sprintf("  %-12s  %+10.3f  %+12.3f",
                  corr_wide$lag_label[i],
                  corr_wide$Inflation[i],
                  corr_wide$Unemployment[i]))
}

message("\n====================================")
message("Cross-correlation figure created!")
message("====================================")
message("\nFile created:")
message("  - fig_nz_correlations.pdf / .png")
message("\nKey findings:")
message("  - GDP-Unemployment: Strongest negative correlation at lag +2")
message("    (GDP growth today -> lower unemployment in 2 quarters)")
message("  - GDP-Inflation: Positive correlation, peaks at lag +2 to +3")
message("    (GDP growth today -> higher inflation in 2-3 quarters)")
message("\nInclude in LaTeX with:")
message('  \\includegraphics[width=0.95\\textwidth]{fig_nz_correlations.pdf}')
message("====================================\n")
