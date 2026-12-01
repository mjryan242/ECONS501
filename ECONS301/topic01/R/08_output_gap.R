# ============================================================
# ECONS301 - Output Gap and Potential Output Figure
# ============================================================
# Creates visualization of:
#   1. Log real GDP with HP filter trend (potential output)
#   2. Output gap (deviation from trend)
# ============================================================

library(ggplot2)
library(dplyr)
library(readr)
library(lubridate)
library(tidyr)
library(here)

# Load theme
source(here("R", "utils", "theme_econs301.R"))

FIGURE_PATH <- here("topic01", "figures")

message("====================================")
message("Creating Output Gap Figures")
message("====================================\n")

# ============================================================
# LOAD AND PREPARE DATA
# ============================================================

message("Loading Real GDP data...")

gdp_raw <- read_csv(
  here("topic01", "data", "raw", "snz", "RealGDP.csv"),
  col_names = c("quarter", "gdp"),
  skip = 1,
  show_col_types = FALSE
)

# Parse quarter and GDP
gdp_data <- gdp_raw |>
  mutate(
    # Remove commas and convert to numeric
    gdp = as.numeric(gsub(",", "", gdp)),
    # Parse quarter to date (start of quarter)
    year = as.numeric(substr(quarter, 1, 4)),
    qtr = as.numeric(substr(quarter, 6, 6)),
    date = ymd(paste0(year, "-", (qtr - 1) * 3 + 1, "-01")),
    # Log GDP
    log_gdp = log(gdp)
  ) |>
  filter(!is.na(gdp)) |>
  arrange(date)

message(sprintf("  Observations: %d", nrow(gdp_data)))
message(sprintf("  Date range: %s to %s", min(gdp_data$date), max(gdp_data$date)))

# ============================================================
# HP FILTER IMPLEMENTATION
# ============================================================
# The Hodrick-Prescott filter separates a time series into
# trend (τ) and cycle (c) components: y = τ + c
#
# It minimizes: Σ(y_t - τ_t)² + λ Σ[(τ_{t+1} - τ_t) - (τ_t - τ_{t-1})]²
#
# λ = smoothing parameter (1600 for quarterly data is standard)
# ============================================================

hp_filter <- function(y, lambda = 1600) {
  n <- length(y)

  # Build the second difference matrix D
  # D is (n-2) x n matrix
  D <- matrix(0, nrow = n - 2, ncol = n)
  for (i in 1:(n - 2)) {
    D[i, i] <- 1
    D[i, i + 1] <- -2
    D[i, i + 2] <- 1
  }

  # Trend is: τ = (I + λ D'D)^(-1) y
  I <- diag(n)
  trend <- solve(I + lambda * t(D) %*% D) %*% y

  return(as.vector(trend))
}

message("\nApplying HP filter (λ = 1600)...")

gdp_data <- gdp_data |>
  mutate(
    log_trend = hp_filter(log_gdp, lambda = 1600),
    # Output gap as percentage deviation from trend
    output_gap = (log_gdp - log_trend) * 100
  )

message(sprintf("  Mean output gap: %.2f%%", mean(gdp_data$output_gap)))
message(sprintf("  SD of output gap: %.2f%%", sd(gdp_data$output_gap)))
message(sprintf("  Range: %.2f%% to %.2f%%", min(gdp_data$output_gap), max(gdp_data$output_gap)))

# ============================================================
# FIGURE 1: LOG GDP AND TREND
# ============================================================

message("\nCreating log GDP and trend figure...")

# Prepare data for plotting - reshape to long format
gdp_long <- gdp_data |>
  select(date, log_gdp, log_trend) |>
  pivot_longer(
    cols = c(log_gdp, log_trend),
    names_to = "series",
    values_to = "value"
  ) |>
  mutate(
    series = factor(series,
                    levels = c("log_gdp", "log_trend"),
                    labels = c("Actual GDP", "Potential Output (HP trend)"))
  )

p1 <- ggplot(gdp_long, aes(x = date, y = value, color = series, linetype = series)) +
  geom_line(linewidth = 1) +

  # Recession shading (approximate NZ recessions)
  annotate("rect", xmin = as.Date("1991-01-01"), xmax = as.Date("1991-12-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("1997-06-01"), xmax = as.Date("1998-06-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2008-03-01"), xmax = as.Date("2009-06-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2020-01-01"), xmax = as.Date("2020-09-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +

  # Scales
  scale_color_manual(
    values = c("Actual GDP" = econs301_colors$secondary,
               "Potential Output (HP trend)" = econs301_colors$accent),
    name = NULL
  ) +
  scale_linetype_manual(
    values = c("Actual GDP" = "solid",
               "Potential Output (HP trend)" = "dashed"),
    name = NULL
  ) +
  scale_x_date(
    date_breaks = "5 years",
    date_labels = "%Y",
    expand = c(0.02, 0)
  ) +
  scale_y_continuous(
    breaks = seq(10.2, 11.2, by = 0.2),
    labels = function(x) sprintf("%.1f", x)
  ) +

  # Labels
  labs(
    title = "New Zealand Real GDP: Actual vs Potential Output",
    subtitle = "Log of quarterly real GDP with Hodrick-Prescott trend (λ = 1600)",
    x = NULL,
    y = "Log(Real GDP)",
    caption = "Source: Stats NZ | Shaded areas indicate approximate recession periods"
  ) +

  # Theme
  theme_econs301() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

save_figure(p1, "fig_nz_potential_output", FIGURE_PATH)

# ============================================================
# FIGURE 2: OUTPUT GAP
# ============================================================

message("\nCreating output gap figure...")

p2 <- ggplot(gdp_data, aes(x = date, y = output_gap)) +
  # Zero line
  geom_hline(yintercept = 0, color = "gray50", linewidth = 0.5) +

  # Recession shading
  annotate("rect", xmin = as.Date("1991-01-01"), xmax = as.Date("1991-12-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("1997-06-01"), xmax = as.Date("1998-06-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2008-03-01"), xmax = as.Date("2009-06-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2020-01-01"), xmax = as.Date("2020-09-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +

  # Shaded area under/over zero
  geom_ribbon(
    aes(ymin = pmin(output_gap, 0), ymax = 0),
    fill = econs301_colors$accent, alpha = 0.3
  ) +
  geom_ribbon(
    aes(ymin = 0, ymax = pmax(output_gap, 0)),
    fill = econs301_colors$success, alpha = 0.3
  ) +

  # Output gap line
  geom_line(color = econs301_colors$primary, linewidth = 1) +

  # Annotate key events
  annotate("text", x = as.Date("1991-06-01"), y = -4.5,
           label = "1991\nRecession", size = 2.5, color = "gray40") +
  annotate("text", x = as.Date("2009-01-01"), y = -4.5,
           label = "GFC", size = 2.5, color = "gray40") +
  annotate("text", x = as.Date("2020-06-01"), y = -12,
           label = "COVID", size = 2.5, color = "gray40") +

  # Scales
  scale_x_date(
    date_breaks = "5 years",
    date_labels = "%Y",
    expand = c(0.02, 0)
  ) +
  scale_y_continuous(
    breaks = seq(-12, 6, by = 2),
    labels = function(x) paste0(x, "%")
  ) +

  # Labels
  labs(
    title = "New Zealand Output Gap",
    subtitle = "Percentage deviation of actual GDP from potential output (HP trend)",
    x = NULL,
    y = "Output Gap (%)",
    caption = "Source: Stats NZ | Green = positive gap (overheating), Red = negative gap (slack)"
  ) +

  # Theme
  theme_econs301()

save_figure(p2, "fig_nz_output_gap", FIGURE_PATH)

# ============================================================
# FIGURE 3: COMBINED - GDP LEVELS WITH OUTPUT GAP
# ============================================================

message("\nCreating combined figure...")

# Convert log trend back to levels for display
gdp_data <- gdp_data |>
  mutate(
    potential_gdp = exp(log_trend)
  )

p3 <- ggplot(gdp_data, aes(x = date)) +
  # Recession shading
  annotate("rect", xmin = as.Date("1991-01-01"), xmax = as.Date("1991-12-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2008-03-01"), xmax = as.Date("2009-06-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +
  annotate("rect", xmin = as.Date("2020-01-01"), xmax = as.Date("2020-09-01"),
           ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "gray40") +

  # Potential output
  geom_line(aes(y = potential_gdp, color = "Potential Output (Ȳ)"),
            linewidth = 1.2, linetype = "dashed") +

  # Actual GDP
  geom_line(aes(y = gdp, color = "Actual GDP (Y)"),
            linewidth = 1) +

  # Scales
  scale_color_manual(
    values = c("Actual GDP (Y)" = econs301_colors$secondary,
               "Potential Output (Ȳ)" = econs301_colors$accent),
    name = NULL
  ) +
  scale_x_date(
    date_breaks = "5 years",
    date_labels = "%Y",
    expand = c(0.02, 0)
  ) +
  scale_y_continuous(
    labels = function(x) paste0("$", x / 1000, "B"),
    breaks = seq(30000, 70000, by = 10000)
  ) +

  # Annotations for gap
  annotate("segment",
           x = as.Date("2020-06-01"), xend = as.Date("2020-06-01"),
           y = 58000, yend = 65500,
           color = econs301_colors$accent, linewidth = 0.8,
           arrow = arrow(length = unit(0.15, "cm"), ends = "both")) +
  annotate("text", x = as.Date("2020-06-01"), y = 55000,
           label = "Output\nGap", size = 2.5, color = econs301_colors$accent) +

  # Labels
  labs(
    title = "New Zealand: Actual GDP and Potential Output",
    subtitle = "Quarterly real GDP with HP filter trend (billions of 2009/10 NZD)",
    x = NULL,
    y = "Real GDP",
    caption = "Source: Stats NZ | Shaded areas indicate approximate recession periods"
  ) +

  # Theme
  theme_econs301() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

save_figure(p3, "fig_nz_gdp_potential", FIGURE_PATH)

# ============================================================
# SUMMARY STATISTICS
# ============================================================

message("\n====================================")
message("Output Gap Figures Created!")
message("====================================\n")

message("Files created:")
message("  - fig_nz_potential_output.pdf / .png (log GDP with trend)")
message("  - fig_nz_output_gap.pdf / .png (output gap time series)")
message("  - fig_nz_gdp_potential.pdf / .png (GDP levels with potential)")

# Recent output gap values
recent <- gdp_data |>
  filter(date >= as.Date("2020-01-01")) |>
  select(quarter, gdp, output_gap) |>
  arrange(desc(quarter))

message("\nRecent output gap values:")
message("  Quarter    GDP      Output Gap")
message("  --------------------------------")
for (i in 1:min(8, nrow(recent))) {
  message(sprintf("  %s   $%.0fM    %+.1f%%",
                  recent$quarter[i],
                  recent$gdp[i],
                  recent$output_gap[i]))
}

message("\nKey observations:")
message(sprintf("  - COVID trough (2020Q2): %.1f%% gap",
                gdp_data$output_gap[gdp_data$quarter == "2020Q2"]))
message(sprintf("  - Post-COVID peak (2021Q2): %.1f%% gap",
                gdp_data$output_gap[gdp_data$quarter == "2021Q2"]))
message(sprintf("  - Latest (%s): %.1f%% gap",
                tail(gdp_data$quarter, 1),
                tail(gdp_data$output_gap, 1)))

message("\n====================================")
