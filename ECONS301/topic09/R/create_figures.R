library(fredr)
library(ggplot2)
library(dplyr)
library(lubridate)
library(tibble)
library(tidyr)

# ── API key ───────────────────────────────────────────────
if (Sys.getenv("FRED_API_KEY") == "") stop("FRED_API_KEY not set. Add it to ECONS301/.Renviron")
fredr_set_key(Sys.getenv("FRED_API_KEY"))

# ── Colour palette (matches econs301-template) ────────────
col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_accent    <- "#E74C3C"

theme_econs301 <- theme_minimal(base_size = 11) +
  theme(
    plot.background  = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey90"),
    axis.title       = element_text(colour = col_primary, size = 10),
    axis.text        = element_text(colour = col_primary, size = 9),
    plot.title       = element_text(colour = col_primary, face = "bold", size = 11),
    plot.subtitle    = element_text(colour = "grey40", size = 9),
    plot.caption     = element_text(colour = "grey50", size = 7),
    legend.position  = "bottom",
    legend.title     = element_blank()
  )

# ══════════════════════════════════════════════════════════
# FIGURE 9.5 — Real Price of Oil (latest data)
# ══════════════════════════════════════════════════════════
cat("Fetching oil price data...\n")

today <- Sys.Date()

# Nominal WTI spot price (monthly, back to 1946)
oil_raw <- fredr(series_id = "WTISPLC",
                 observation_start = as.Date("1970-01-01"),
                 observation_end   = today,
                 frequency = "m")

# CPI for deflating (base = Jan 1970)
cpi_raw <- fredr(series_id = "CPIAUCSL",
                 observation_start = as.Date("1970-01-01"),
                 observation_end   = today,
                 frequency = "m")

# Extend CPI forward for months not yet released, using 2% annual growth
last_cpi_date  <- max(cpi_raw$date)
last_cpi_value <- cpi_raw %>% filter(date == last_cpi_date) %>% pull(value)
last_oil_date  <- max(oil_raw$date)

if (last_oil_date > last_cpi_date) {
  # build monthly sequence of missing months
  missing_months <- seq(last_cpi_date %m+% months(1), last_oil_date, by = "month")
  n_months <- seq_along(missing_months)
  extended <- tibble(
    date  = missing_months,
    value = last_cpi_value * (1 + 0.02)^(n_months / 12)
  )
  cpi_raw <- bind_rows(cpi_raw %>% select(date, value), extended)
  cat(sprintf("Extended CPI by %d month(s) at 2%% annual growth.\n", length(missing_months)))
}

# Merge and compute real price
base_cpi <- cpi_raw %>% filter(date == min(date)) %>% pull(value)

oil_data <- oil_raw %>%
  select(date, nominal = value) %>%
  left_join(cpi_raw %>% select(date, cpi = value), by = "date") %>%
  filter(!is.na(nominal), !is.na(cpi)) %>%
  mutate(real = nominal * (base_cpi / cpi))        # real in 1970 dollars

end_year <- format(max(oil_data$date), "%Y")

fig95 <- ggplot(oil_data, aes(x = date, y = real)) +
  geom_line(colour = col_secondary, linewidth = 0.8) +
  geom_area(fill = col_secondary, alpha = 0.12) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(title    = paste0("The Real Price of Oil, 1970\u2013", end_year),
       subtitle = "WTI spot price deflated by US CPI (base = Jan 1970 USD; recent months extrapolated at 2% p.a.)",
       x = NULL, y = "Real price (1970 USD per barrel)",
       caption  = "Source: FRED (WTISPLC, CPIAUCSL)") +
  theme_econs301

ggsave(here::here("topic09", "fig9_5_oil_price.pdf"), fig95,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(here::here("topic09", "fig9_5_oil_price.png"), fig95,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig9_5_oil_price.pdf\n")

# ══════════════════════════════════════════════════════════
# JAPAN INFLATION — Annual CPI Inflation from world_inflation.csv
# ══════════════════════════════════════════════════════════
cat("Reading Japan inflation from world_inflation.csv...\n")

# Read the WDI-format CSV (data starts on row 5, years in columns 5 onward)
wdi_raw <- read.csv(here::here("topic09", "world_inflation.csv"), skip = 4, header = TRUE,
                    check.names = FALSE, stringsAsFactors = FALSE)

# Extract Japan row and pivot to long format
jpn_row <- wdi_raw %>%
  filter(`Country Code` == "JPN") %>%
  select(-`Country Name`, -`Country Code`, -`Indicator Name`, -`Indicator Code`)

jpn_inf <- jpn_row %>%
  tidyr::pivot_longer(everything(), names_to = "year", values_to = "inflation") %>%
  mutate(year      = as.integer(year),
         inflation = as.numeric(inflation),
         date      = as.Date(paste0(year, "-01-01"))) %>%
  filter(!is.na(inflation), year >= 1971)

end_year_jpn <- as.character(max(jpn_inf$year))

fig_jpn <- ggplot(jpn_inf, aes(x = date, y = inflation)) +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.5, linetype = "dashed") +
  geom_hline(yintercept = 2, colour = col_accent, linewidth = 0.5, linetype = "dotted") +
  geom_col(aes(fill = inflation >= 0), width = 280) +
  scale_fill_manual(values = c("TRUE" = col_secondary, "FALSE" = col_accent),
                    labels = c("TRUE" = "Positive", "FALSE" = "Negative"),
                    guide = "none") +
  annotate("text", x = as.Date("2005-01-01"), y = 2.4,
           label = "2% target", colour = col_accent, size = 3, hjust = 0) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(title    = paste0("Japan: Annual CPI Inflation, 1971\u2013", end_year_jpn),
       subtitle = "Blue = positive inflation; red = deflation",
       x = NULL, y = "Inflation rate (%)",
       caption  = "Source: World Bank, World Development Indicators (FP.CPI.TOTL.ZG)") +
  theme_econs301

ggsave(here::here("topic09", "fig_japan_inflation.pdf"), fig_jpn,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(here::here("topic09", "fig_japan_inflation.png"), fig_jpn,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig_japan_inflation.pdf\n")
cat("Done.\n")
