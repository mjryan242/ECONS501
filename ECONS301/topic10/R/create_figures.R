# ==============================================================================
# create_figures.R
# Lecture 10: The Facts of Growth
# Source: Penn World Tables v11.0 (pwt110.xlsx)
#
# Outputs (saved to topic_10/ folder):
#   Fig10_1a_NZL.jpg  -- NZL real GDP (rgdpo), log scale, 1950-2023
#   Fig10_1b_NZL.jpg  -- NZL real GDP per person, log scale, 1950-2023
#   Fig10_2.jpg       -- OECD convergence scatter, updated to 2023
#   Table10_1_updated.csv -- Five-country table with 2023 data
# ==============================================================================

library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(ggrepel)

# ------------------------------------------------------------------------------
# Paths
# ------------------------------------------------------------------------------
topic_dir <- here::here("topic10")
data_file  <- file.path(topic_dir, "pwt110.xlsx")

# ------------------------------------------------------------------------------
# Style constants (consistent with ECONS301 theme)
# ------------------------------------------------------------------------------
col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"   # NZL blue
col_accent    <- "#E74C3C"
col_mutedtext <- "#7F8C8D"
col_gridline  <- "#E8E8E8"

theme_lecture <- function(base_size = 13) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.title    = element_text(colour = col_primary,  face = "bold",
                                   size = rel(1.25), hjust = 0),
      plot.subtitle = element_text(colour = col_mutedtext, size = rel(0.9),
                                   hjust = 0),
      plot.caption  = element_text(colour = col_mutedtext, size = rel(0.75),
                                   hjust = 0),
      axis.title    = element_text(colour = col_primary,   size = rel(0.95)),
      axis.text     = element_text(colour = col_primary,   size = rel(0.85)),
      panel.grid.major = element_line(colour = col_gridline, linewidth = 0.35),
      panel.grid.minor = element_blank(),
      plot.background  = element_rect(fill = "white", colour = NA),
      plot.margin      = margin(15, 20, 10, 15)
    )
}

save_jpg <- function(p, filename, width = 10, height = 5.625, dpi = 300) {
  path <- file.path(topic_dir, filename)
  ggsave(path, plot = p, width = width, height = height, dpi = dpi,
         device = "jpeg", quality = 95)
  message("Saved: ", path)
}

# ------------------------------------------------------------------------------
# Step 1: Load data
# ------------------------------------------------------------------------------
message("Loading PWT 11.0...")
pwt <- read_excel(data_file, sheet = "Data") %>%
  mutate(gdppc = rgdpo / pop)   # millions USD / millions persons = USD per person

message(sprintf("  %d rows, %d countries, years %d-%d",
                nrow(pwt), n_distinct(pwt$countrycode),
                min(pwt$year, na.rm = TRUE), max(pwt$year, na.rm = TRUE)))

# ==============================================================================
# FIGURE 10.1(a): NZL Real GDP (rgdpo), log scale
# ==============================================================================
message("\nBuilding Fig 10.1(a) NZL...")

nzl <- pwt %>%
  filter(countrycode == "NZL", !is.na(rgdpo))

nzl_start <- nzl %>% filter(year == min(year))
nzl_end   <- nzl %>% filter(year == max(year))
factor_gdp <- round(nzl_end$rgdpo / nzl_start$rgdpo, 1)

p1a <- ggplot(nzl, aes(x = year, y = rgdpo)) +
  geom_line(colour = col_secondary, linewidth = 1.1) +
  # Start and end point markers
  geom_point(data = bind_rows(nzl_start, nzl_end),
             colour = col_secondary, size = 3) +
  # Annotate start value
  annotate("text",
           x = nzl_start$year + 1, y = nzl_start$rgdpo * 1.15,
           label = paste0("$", round(nzl_start$rgdpo / 1000, 0), "bn\n(",
                          nzl_start$year, ")"),
           colour = col_mutedtext, size = 3.5, hjust = 0) +
  # Annotate end value
  annotate("text",
           x = nzl_end$year - 1, y = nzl_end$rgdpo * 0.80,
           label = paste0("$", round(nzl_end$rgdpo / 1000, 0), "bn\n(",
                          nzl_end$year, ")"),
           colour = col_mutedtext, size = 3.5, hjust = 1) +
  scale_y_log10(
    labels = label_dollar(prefix = "$", suffix = "bn",
                          scale = 1/1000, accuracy = 1),
    breaks = c(10000, 20000, 50000, 100000, 200000)
  ) +
  scale_x_continuous(breaks = seq(1950, 2023, by = 10)) +
  labs(
    title    = "New Zealand: Real GDP, 1950–2023",
    subtitle = paste0("Output has increased by a factor of ", factor_gdp,
                      " since 1950"),
    x        = NULL,
    y        = "Real GDP (millions 2017 USD, log scale)",
    caption  = "Source: Penn World Tables v11.0 (rgdpo, output-side GDP, 2017 USD PPP)."
  ) +
  theme_lecture()

save_jpg(p1a, "Fig10_1a_NZL.jpg")

# ==============================================================================
# FIGURE 10.1(b): NZL Real GDP per Person, log scale
# ==============================================================================
message("Building Fig 10.1(b) NZL...")

nzl_pc_start <- nzl %>% filter(year == min(year), !is.na(gdppc))
nzl_pc_end   <- nzl %>% filter(year == max(year), !is.na(gdppc))
factor_pc    <- round(nzl_pc_end$gdppc / nzl_pc_start$gdppc, 1)

p1b <- ggplot(nzl %>% filter(!is.na(gdppc)), aes(x = year, y = gdppc)) +
  geom_line(colour = col_secondary, linewidth = 1.1) +
  geom_point(data = bind_rows(nzl_pc_start, nzl_pc_end),
             colour = col_secondary, size = 3) +
  annotate("text",
           x = nzl_pc_start$year + 1, y = nzl_pc_start$gdppc * 1.12,
           label = paste0("$", format(round(nzl_pc_start$gdppc, 0),
                                      big.mark = ","), "\n(",
                          nzl_pc_start$year, ")"),
           colour = col_mutedtext, size = 3.5, hjust = 0) +
  annotate("text",
           x = nzl_pc_end$year - 1, y = nzl_pc_end$gdppc * 0.85,
           label = paste0("$", format(round(nzl_pc_end$gdppc, 0),
                                      big.mark = ","), "\n(",
                          nzl_pc_end$year, ")"),
           colour = col_mutedtext, size = 3.5, hjust = 1) +
  scale_y_log10(
    labels = label_dollar(prefix = "$", big.mark = ",", accuracy = 1),
    breaks = c(5000, 10000, 20000, 40000, 80000)
  ) +
  scale_x_continuous(breaks = seq(1950, 2023, by = 10)) +
  labs(
    title    = "New Zealand: Real GDP per Person, 1950–2023",
    subtitle = paste0("GDP per person has increased by a factor of ", factor_pc,
                      " since 1950"),
    x        = NULL,
    y        = "Real GDP per person (2017 USD, log scale)",
    caption  = "Source: Penn World Tables v11.0. GDP per person = rgdpo / pop."
  ) +
  theme_lecture()

save_jpg(p1b, "Fig10_1b_NZL.jpg")

# ==============================================================================
# TABLE 10.1 (updated to 2023, adding NZL)
# ==============================================================================
message("Building Table 10.1...")

table_countries <- c("FRA", "JPN", "GBR", "USA", "NZL")
country_names   <- c(FRA = "France", JPN = "Japan", GBR = "United Kingdom",
                     USA = "United States", NZL = "New Zealand")

table_data <- pwt %>%
  filter(countrycode %in% table_countries, !is.na(gdppc)) %>%
  group_by(countrycode) %>%
  summarise(
    gdppc_1950  = gdppc[year == 1950],
    gdppc_2023  = gdppc[year == 2023],
    .groups = "drop"
  ) %>%
  mutate(
    country      = country_names[countrycode],
    n_years      = 2023 - 1950,
    growth_pct   = round((gdppc_2023 / gdppc_1950)^(1 / n_years) * 100 - 100, 1),
    gdppc_1950_r = round(gdppc_1950),
    gdppc_2023_r = round(gdppc_2023),
    ratio        = round(gdppc_2023 / gdppc_1950, 1)
  ) %>%
  arrange(match(countrycode, table_countries))

avg_row <- tibble(
  countrycode  = "AVG",
  country      = "Average",
  gdppc_1950   = mean(table_data$gdppc_1950),
  gdppc_2023   = mean(table_data$gdppc_2023),
  n_years      = 73,
  growth_pct   = round((mean(table_data$gdppc_2023) / mean(table_data$gdppc_1950))^(1/73)*100 - 100, 1),
  gdppc_1950_r = round(mean(table_data$gdppc_1950)),
  gdppc_2023_r = round(mean(table_data$gdppc_2023)),
  ratio        = round(mean(table_data$gdppc_2023) / mean(table_data$gdppc_1950), 1)
)

table_out <- bind_rows(table_data, avg_row) %>%
  select(country, growth_pct, gdppc_1950_r, gdppc_2023_r, ratio)

# Print to console
message("\nTable 10.1 (updated, 2017 USD PPP):")
print(table_out, n = Inf)

# Save CSV
write.csv(table_out, file.path(topic_dir, "Table10_1_updated.csv"),
          row.names = FALSE)
message("Saved: Table10_1_updated.csv")

# ==============================================================================
# FIGURE 10.2: OECD Convergence Scatter (updated to 2023, NZL highlighted)
# ==============================================================================
message("\nBuilding Fig 10.2 (OECD convergence, 1950-2023)...")

oecd_codes <- c("AUS","AUT","BEL","CAN","DNK","FIN","FRA","DEU",
                "GRC","ISL","IRL","ITA","JPN","LUX","NLD","NZL",
                "NOR","PRT","ESP","SWE","CHE","TUR","GBR","USA")

# Short labels for scatter (ISO alpha-3, but readable 2-3 char labels)
country_labels <- c(
  AUS="AUS", AUT="AUT", BEL="BEL", CAN="CAN", DNK="DNK", FIN="FIN",
  FRA="FRA", DEU="DEU", GRC="GRC", ISL="ISL", IRL="IRL", ITA="ITA",
  JPN="JPN", LUX="LUX", NLD="NLD", NZL="NZL", NOR="NOR", PRT="PRT",
  ESP="ESP", SWE="SWE", CHE="CHE", TUR="TUR", GBR="GBR", USA="USA"
)

yr_1950 <- pwt %>%
  filter(countrycode %in% oecd_codes, year == 1950, !is.na(gdppc)) %>%
  select(countrycode, gdppc_1950 = gdppc)

yr_2023 <- pwt %>%
  filter(countrycode %in% oecd_codes, year == 2023, !is.na(gdppc)) %>%
  select(countrycode, gdppc_2023 = gdppc)

scatter <- inner_join(yr_1950, yr_2023, by = "countrycode") %>%
  mutate(
    avg_growth = ((gdppc_2023 / gdppc_1950)^(1/73) - 1) * 100,
    label      = country_labels[countrycode],
    is_nzl     = (countrycode == "NZL"),
    point_col  = if_else(is_nzl, col_secondary, col_primary),
    label_col  = if_else(is_nzl, col_secondary, col_mutedtext)
  )

message("  Countries included: ", nrow(scatter))
message(scatter %>% select(countrycode, gdppc_1950, gdppc_2023, avg_growth) %>%
          arrange(countrycode) %>% format() %>% paste(collapse = "\n"))

p2 <- ggplot(scatter, aes(x = gdppc_1950, y = avg_growth)) +
  # OLS trend line (all OECD)
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
              colour = col_mutedtext, linewidth = 0.8, linetype = "dashed") +
  # Non-NZL points
  geom_point(data = filter(scatter, !is_nzl),
             colour = col_primary, fill = "white",
             shape = 21, size = 3, stroke = 1) +
  # NZL point (highlighted)
  geom_point(data = filter(scatter, is_nzl),
             colour = col_secondary, fill = col_secondary,
             shape = 21, size = 4, stroke = 1.5) +
  # Country labels
  geom_text_repel(aes(label = label),
                  colour = scatter$label_col,
                  size = 3,
                  min.segment.length = 0.3,
                  box.padding = 0.3,
                  max.overlaps = 20,
                  seed = 42) +
  scale_x_continuous(
    labels = label_dollar(prefix = "$", big.mark = ",", accuracy = 1),
    breaks = seq(0, 25000, by = 5000)
  ) +
  scale_y_continuous(
    labels = function(x) paste0(x, "%"),
    breaks = seq(0, 7, by = 1)
  ) +
  labs(
    title    = "Convergence among OECD Countries, 1950–2023",
    subtitle = "Countries with lower output per person in 1950 have typically grown faster",
    x        = "GDP per person in 1950 (2017 USD PPP)",
    y        = "Average annual growth rate, 1950–2023",
    caption  = "Source: Penn World Tables v11.0. New Zealand highlighted in blue.\nGrowth rate = geometric average over 73 years."
  ) +
  theme_lecture()

save_jpg(p2, "Fig10_2.jpg")

message("\nAll done! Files saved to: ", topic_dir)
message("  Fig10_1a_NZL.jpg")
message("  Fig10_1b_NZL.jpg")
message("  Fig10_2.jpg")
message("  Table10_1_updated.csv")
