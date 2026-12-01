# ============================================================
# ECONS301 - US vs China GDP Comparison (PPP terms)
# ============================================================
# Creates two figures:
#   1. GDP in PPP terms (total economy size)
#   2. GDP per capita in PPP terms (living standards)
# ============================================================

library(ggplot2)
library(dplyr)
library(readr)
library(lubridate)
library(tidyr)
library(here)
library(jsonlite)

# Load theme
source(here("R", "utils", "theme_econs301.R"))

FIGURE_PATH <- here("topic01", "figures")
DATA_PATH <- here("topic01", "data", "raw")

message("====================================")
message("Creating US vs China GDP Figures")
message("====================================\n")

# ============================================================
# FETCH DATA FROM WORLD BANK API
# ============================================================

message("Downloading World Bank data...")

# World Bank API - GDP, PPP (current international $)
# NY.GDP.MKTP.PP.CD

download_wb_indicator <- function(indicator, countries = c("USA", "CHN")) {
  all_data <- list()

  for (country in countries) {
    url <- sprintf(
      "https://api.worldbank.org/v2/country/%s/indicator/%s?format=json&date=1990:2024&per_page=100",
      country, indicator
    )

    response <- tryCatch({
      fromJSON(url)
    }, error = function(e) {
      message(sprintf("    Failed to fetch %s for %s", indicator, country))
      return(NULL)
    })

    if (!is.null(response) && length(response) >= 2) {
      df <- response[[2]]
      if (!is.null(df) && nrow(df) > 0) {
        all_data[[country]] <- data.frame(
          country = df$country$value,
          country_code = country,
          year = as.numeric(df$date),
          value = as.numeric(df$value),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  bind_rows(all_data)
}

# Fetch GDP PPP (current international $)
message("  Fetching GDP PPP (NY.GDP.MKTP.PP.CD)...")
gdp_ppp <- download_wb_indicator("NY.GDP.MKTP.PP.CD")

# Fetch GDP per capita PPP (current international $)
message("  Fetching GDP per capita PPP (NY.GDP.PCAP.PP.CD)...")
gdp_pc_ppp <- download_wb_indicator("NY.GDP.PCAP.PP.CD")

# Check if we got data
if (nrow(gdp_ppp) == 0 || nrow(gdp_pc_ppp) == 0) {
  stop("Failed to fetch World Bank data")
}

# Process GDP data
gdp_data <- gdp_ppp |>
  filter(!is.na(value)) |>
  mutate(
    country = ifelse(country_code == "USA", "United States", "China"),
    gdp_trillion = value / 1e12
  ) |>
  arrange(country, year)

# Process GDP per capita data
gdp_pc_data <- gdp_pc_ppp |>
  filter(!is.na(value)) |>
  mutate(
    country = ifelse(country_code == "USA", "United States", "China"),
    gdp_pc_thousand = value / 1000
  ) |>
  arrange(country, year)

message(sprintf("  GDP data: %d observations", nrow(gdp_data)))
message(sprintf("  GDP per capita data: %d observations", nrow(gdp_pc_data)))
message(sprintf("  Year range: %d to %d", min(gdp_data$year), max(gdp_data$year)))

# ============================================================
# FIGURE 1: GDP PPP (Total Economy Size)
# ============================================================

message("\nCreating GDP PPP figure...")

# Find crossover year
gdp_wide <- gdp_data |>
  select(year, country, gdp_trillion) |>
  pivot_wider(names_from = country, values_from = gdp_trillion)

crossover_year <- gdp_wide |>
  filter(China > `United States`) |>
  slice_min(year) |>
  pull(year)

if (length(crossover_year) > 0) {
  message(sprintf("  China overtook US in PPP terms in: %d", crossover_year))
}

# Latest values
latest_gdp <- gdp_data |>
  filter(year == max(year)) |>
  select(country, gdp_trillion, year)

message(sprintf("  Latest year: %d", latest_gdp$year[1]))
message(sprintf("  US GDP (PPP): $%.1f trillion", latest_gdp$gdp_trillion[latest_gdp$country == "United States"]))
message(sprintf("  China GDP (PPP): $%.1f trillion", latest_gdp$gdp_trillion[latest_gdp$country == "China"]))

p1 <- ggplot(gdp_data, aes(x = year, y = gdp_trillion, color = country)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +

  # Crossover annotation
 {if (length(crossover_year) > 0)
    annotate("segment", x = crossover_year, xend = crossover_year,
             y = 0, yend = max(gdp_data$gdp_trillion, na.rm = TRUE) * 0.85,
             linetype = "dashed", color = "gray50", linewidth = 0.5)
  } +
  {if (length(crossover_year) > 0)
    annotate("text", x = crossover_year, y = max(gdp_data$gdp_trillion, na.rm = TRUE) * 0.9,
             label = sprintf("China overtakes\nUS (%d)", crossover_year),
             size = 3, color = "gray40", hjust = 0.5)
  } +

  # Scales
  scale_color_manual(
    values = c("United States" = econs301_colors$accent,
               "China" = econs301_colors$secondary),
    name = NULL
  ) +
  scale_x_continuous(
    breaks = seq(1990, 2025, by = 5),
    expand = c(0.02, 0)
  ) +
  scale_y_continuous(
    labels = function(x) paste0("$", x, "T"),
    expand = c(0, 0),
    limits = c(0, NA)
  ) +

  # Labels
  labs(
    title = "GDP in PPP Terms: United States vs China",
    subtitle = "Gross Domestic Product at Purchasing Power Parity (current international $)",
    x = NULL,
    y = "GDP (trillions)",
    caption = "Source: World Bank"
  ) +

  # Theme
  theme_econs301() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

save_figure(p1, "fig_us_china_gdp_ppp", FIGURE_PATH)

# ============================================================
# FIGURE 2: GDP Per Capita PPP (Living Standards)
# ============================================================

message("\nCreating GDP per capita PPP figure...")

# Latest values
latest_pc <- gdp_pc_data |>
  filter(year == max(year)) |>
  select(country, gdp_pc_thousand, year)

us_pc <- latest_pc$gdp_pc_thousand[latest_pc$country == "United States"]
china_pc <- latest_pc$gdp_pc_thousand[latest_pc$country == "China"]
ratio <- us_pc / china_pc

message(sprintf("  US GDP per capita (PPP): $%.1fk", us_pc))
message(sprintf("  China GDP per capita (PPP): $%.1fk", china_pc))
message(sprintf("  US/China ratio: %.1fx", ratio))

p2 <- ggplot(gdp_pc_data, aes(x = year, y = gdp_pc_thousand, color = country)) +
 geom_line(linewidth = 1.2) +
  geom_point(size = 1.5) +

  # Add gap annotation
  annotate("segment",
           x = max(gdp_pc_data$year) + 0.5,
           xend = max(gdp_pc_data$year) + 0.5,
           y = china_pc, yend = us_pc,
           color = "gray50", linewidth = 0.8,
           arrow = arrow(length = unit(0.15, "cm"), ends = "both")) +
  annotate("text",
           x = max(gdp_pc_data$year) + 1.5,
           y = (us_pc + china_pc) / 2,
           label = sprintf("%.1fx\ngap", ratio),
           size = 3, color = "gray40", hjust = 0) +

  # Scales
  scale_color_manual(
    values = c("United States" = econs301_colors$accent,
               "China" = econs301_colors$secondary),
    name = NULL
  ) +
  scale_x_continuous(
    breaks = seq(1990, 2025, by = 5),
    expand = expansion(mult = c(0.02, 0.08))
  ) +
  scale_y_continuous(
    labels = function(x) paste0("$", x, "k"),
    expand = c(0, 0),
    limits = c(0, NA)
  ) +

  # Labels
  labs(
    title = "GDP per Capita in PPP Terms: United States vs China",
    subtitle = "GDP per capita at Purchasing Power Parity (current international $)",
    x = NULL,
    y = "GDP per capita (thousands)",
    caption = "Source: World Bank"
  ) +

  # Theme
  theme_econs301() +
  theme(
    legend.position = "bottom",
    legend.direction = "horizontal"
  )

save_figure(p2, "fig_us_china_gdp_pc_ppp", FIGURE_PATH)

# ============================================================
# SUMMARY
# ============================================================

message("\n====================================")
message("US vs China GDP Figures Created!")
message("====================================\n")

message("Files created:")
message("  - fig_us_china_gdp_ppp.pdf / .png")
message("  - fig_us_china_gdp_pc_ppp.pdf / .png")

message("\nKey findings:")
if (length(crossover_year) > 0) {
  message(sprintf("  - China overtook US in PPP GDP in %d", crossover_year))
}
message(sprintf("  - But US GDP per capita is still %.1fx China's", ratio))
message("  - This illustrates: economic size ≠ living standards")

message("\n====================================")
