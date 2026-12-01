# US + NZ Phillips Curve Figures for Chapter 8
# Fetches US data from FRED, merges with NZ data, creates side-by-side regime plots

library(ggplot2)
library(dplyr)
library(readr)
library(stringr)
library(httr)
library(jsonlite)
library(patchwork)

# ============================================================
# Theme
# ============================================================
theme_econs301 <- function(base_size = 10) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = "grey90", linewidth = 0.4),
      axis.title         = element_text(size = base_size - 1, colour = "#2D3E50"),
      axis.text          = element_text(size = base_size - 2, colour = "#2D3E50"),
      plot.title         = element_text(size = base_size + 1, face = "bold",
                                        colour = "#2D3E50"),
      plot.subtitle      = element_text(size = base_size - 2, colour = "#666666"),
      legend.position    = "none",
      plot.background    = element_rect(fill = "white", colour = NA),
      panel.background   = element_rect(fill = "white", colour = NA)
    )
}

col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_fit       <- "#E74C3C"

out_dir <- here::here("topic08", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

FRED_KEY <- Sys.getenv("FRED_API_KEY")
if (FRED_KEY == "") stop("FRED_API_KEY not set. Add it to ECONS301/.Renviron")

# ============================================================
# Helper: fetch FRED series as quarterly data
# ============================================================
fred_fetch <- function(series_id, key = FRED_KEY) {
  url <- paste0(
    "https://api.stlouisfed.org/fred/series/observations?series_id=", series_id,
    "&api_key=", key, "&file_type=json&frequency=q&aggregation_method=avg"
  )
  resp <- GET(url)
  dat  <- fromJSON(content(resp, "text", encoding = "UTF-8"))$observations
  tibble(
    date  = as.Date(dat$date),
    value = suppressWarnings(as.numeric(dat$value))
  ) %>%
    filter(!is.na(value)) %>%
    mutate(
      year = as.integer(format(date, "%Y")),
      q    = as.integer(ceiling(as.integer(format(date, "%m")) / 3))
    )
}

# ============================================================
# 1. FETCH US DATA
# ============================================================
cat("Fetching US CPI from FRED...\n")
us_cpi_raw <- fred_fetch("CPIAUCSL")  # index level, quarterly avg

# Compute annual inflation rate: % change from same quarter last year
us_cpi <- us_cpi_raw %>%
  arrange(date) %>%
  mutate(pi = 100 * (value / lag(value, 4) - 1)) %>%
  filter(!is.na(pi)) %>%
  select(date, year, q, pi)

cat("Fetching US unemployment from FRED...\n")
us_ur <- fred_fetch("UNRATE") %>%
  select(date, year, q, u = value)

us <- inner_join(us_cpi, us_ur, by = c("date", "year", "q")) %>%
  arrange(date) %>%
  mutate(delta_pi = pi - lag(pi, 4))

cat(sprintf("US data: %d quarters, %d-%d\n", nrow(us), min(us$year), max(us$year)))

# ============================================================
# 2. LOAD NZ DATA  (same as before)
# ============================================================
nz_inf_lines <- readLines(
  here::here("topic08", "Annual_inflation.csv")
)
inf_lines <- nz_inf_lines[grepl('^"[0-9]{4}Q[1-4]"', nz_inf_lines)]
nz_inf <- tibble(
  qtr = str_extract(inf_lines, "[0-9]{4}Q[1-4]"),
  pi  = as.numeric(str_extract(inf_lines, "(?<=[,])[-0-9\\.]+$"))
) %>%
  filter(!is.na(pi)) %>%
  mutate(year = as.integer(str_extract(qtr, "^[0-9]{4}")),
         q    = as.integer(str_extract(qtr, "[0-9]$")))

nz_ur_raw <- read_csv(
  here::here("topic08", "UR_1850.csv"),
  skip = 0, col_names = TRUE, show_col_types = FALSE
)
names(nz_ur_raw) <- c("qtr", "female", "male", "total")
nz_ur <- nz_ur_raw %>%
  filter(grepl("^[0-9]{4}Q", qtr)) %>%
  mutate(u    = as.numeric(total),
         year = as.integer(str_extract(qtr, "^[0-9]{4}")),
         q    = as.integer(str_extract(qtr, "[0-9]$"))) %>%
  filter(!is.na(u)) %>%
  select(qtr, year, q, u)

nz <- inner_join(nz_inf, nz_ur, by = c("qtr", "year", "q")) %>%
  arrange(year, q) %>%
  mutate(delta_pi = pi - lag(pi, 4))

cat(sprintf("NZ data: %d quarters, %d-%d\n", nrow(nz), min(nz$year), max(nz$year)))

# ============================================================
# Helper: one-panel PC scatter + OLS
# ============================================================
pc_panel <- function(df, xvar, yvar, title, xlab, ylab,
                     hline = NULL, vline = NULL,
                     eq_label = NULL, eq_x = NULL, eq_y = NULL,
                     base_size = 9) {

  p <- ggplot(df, aes(x = .data[[xvar]], y = .data[[yvar]])) +
    geom_point(colour = col_secondary, size = 1.8, alpha = 0.8) +
    geom_smooth(method = "lm", formula = y ~ x,
                colour = col_fit, fill = col_fit, alpha = 0.12,
                linewidth = 0.9, se = TRUE) +
    labs(title = title, x = xlab, y = ylab) +
    theme_econs301(base_size = base_size)

  if (!is.null(hline))
    p <- p + geom_hline(yintercept = hline, colour = "grey55",
                        linetype = "dashed", linewidth = 0.6)

  if (!is.null(vline))
    p <- p + geom_vline(xintercept = vline, colour = col_primary,
                        linetype = "dotted", linewidth = 0.7)

  if (!is.null(eq_label))
    p <- p + annotate("text", x = eq_x, y = eq_y,
                      label = eq_label, parse = TRUE,
                      hjust = 1, size = 2.8, colour = col_fit)
  p
}

# ============================================================
# REGIME 1: Original PC (pre-1970)
# US: 1961-1969   NZ: 1960-1969
# ============================================================
us1 <- us %>% filter(year >= 1961, year <= 1969)
nz1 <- nz %>% filter(year >= 1960, year <= 1969)
fit_us1 <- lm(pi ~ u, data = us1); s <- summary(fit_us1)
cat(sprintf("\nUS 1961-69: pi = %.2f %+.2f*u  R2=%.2f\n",
            coef(fit_us1)[1], coef(fit_us1)[2], s$r.squared))
fit_nz1 <- lm(pi ~ u, data = nz1); s <- summary(fit_nz1)
cat(sprintf("NZ 1960-69: pi = %.2f %+.2f*u  R2=%.2f\n",
            coef(fit_nz1)[1], coef(fit_nz1)[2], s$r.squared))

p_us1 <- pc_panel(us1, "u", "pi",
  title  = "United States, 1961\u20131969",
  xlab   = "Unemployment rate (%)",
  ylab   = "Inflation rate (% pa)",
  eq_label = sprintf("hat(pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_us1)[1], coef(fit_us1)[2], summary(fit_us1)$r.squared),
  eq_x = max(us1$u, na.rm=TRUE), eq_y = max(us1$pi, na.rm=TRUE))

p_nz1 <- pc_panel(nz1, "u", "pi",
  title  = "New Zealand, 1960\u20131969",
  xlab   = "Unemployment rate (%)",
  ylab   = "Inflation rate (% pa)",
  eq_label = sprintf("hat(pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_nz1)[1], coef(fit_nz1)[2], summary(fit_nz1)$r.squared),
  eq_x = max(nz1$u, na.rm=TRUE), eq_y = max(nz1$pi, na.rm=TRUE))

fig1 <- p_us1 + p_nz1 +
  plot_annotation(
    title    = "Regime 1: The Original Phillips Curve",
    subtitle = "Assumption: \u03c0\u1d49 = 0 (price stability expected)",
    theme    = theme(
      plot.title    = element_text(size = 11, face = "bold", colour = col_primary),
      plot.subtitle = element_text(size = 9,  colour = "#555555")
    )
  )

ggsave(file.path(out_dir, "fig_pc_regime1.pdf"), fig1,
       width = 10, height = 4.5, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_pc_regime1.png"), fig1,
       width = 10, height = 4.5, dpi = 150)
cat("Saved fig_pc_regime1\n")

# ============================================================
# REGIME 2: Accelerationist PC (1970-1995)
# ============================================================
us2 <- us %>% filter(year >= 1970, year <= 1986, !is.na(delta_pi))
nz2 <- nz %>% filter(year >= 1970, year <= 1986, !is.na(delta_pi))
fit_us2 <- lm(delta_pi ~ u, data = us2); s <- summary(fit_us2)
un_us2  <- -coef(fit_us2)[1] / coef(fit_us2)[2]
cat(sprintf("\nUS 1970-86: Dpi = %.2f %+.2f*u  R2=%.2f  un=%.1f%%\n",
            coef(fit_us2)[1], coef(fit_us2)[2], s$r.squared, un_us2))
fit_nz2 <- lm(delta_pi ~ u, data = nz2); s <- summary(fit_nz2)
un_nz2  <- -coef(fit_nz2)[1] / coef(fit_nz2)[2]
cat(sprintf("NZ 1970-86: Dpi = %.2f %+.2f*u  R2=%.2f  un=%.1f%%\n",
            coef(fit_nz2)[1], coef(fit_nz2)[2], s$r.squared, un_nz2))

p_us2 <- pc_panel(us2, "u", "delta_pi",
  title  = "United States, 1970\u20131986",
  xlab   = "Unemployment rate (%)",
  ylab   = "\u0394Inflation (pp)",
  hline  = 0,
  vline  = un_us2,
  eq_label = sprintf("hat(Delta*pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_us2)[1], coef(fit_us2)[2], summary(fit_us2)$r.squared),
  eq_x = max(us2$u, na.rm=TRUE), eq_y = max(us2$delta_pi, na.rm=TRUE)*0.9)

p_nz2 <- pc_panel(nz2, "u", "delta_pi",
  title  = "New Zealand, 1970\u20131986",
  xlab   = "Unemployment rate (%)",
  ylab   = "\u0394Inflation (pp)",
  hline  = 0,
  vline  = un_nz2,
  eq_label = sprintf("hat(Delta*pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_nz2)[1], coef(fit_nz2)[2], summary(fit_nz2)$r.squared),
  eq_x = max(nz2$u, na.rm=TRUE), eq_y = max(nz2$delta_pi, na.rm=TRUE)*0.9)

fig2 <- p_us2 + p_nz2 +
  plot_annotation(
    title    = "Regime 2: The Accelerationist Phillips Curve",
    subtitle = "Assumption: \u03c0\u1d49 = \u03c0\u209c\u208b\u2081 (adaptive expectations) \u2014 1970\u20131986",
    theme    = theme(
      plot.title    = element_text(size = 11, face = "bold", colour = col_primary),
      plot.subtitle = element_text(size = 9,  colour = "#555555")
    )
  )

ggsave(file.path(out_dir, "fig_pc_regime2.pdf"), fig2,
       width = 10, height = 4.5, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_pc_regime2.png"), fig2,
       width = 10, height = 4.5, dpi = 150)
cat("Saved fig_pc_regime2\n")

# ============================================================
# REGIME 3: Re-anchored PC (1996-2019)
# ============================================================
us3 <- us %>% filter(year >= 1996, year <= 2024)
nz3 <- nz %>% filter(year >= 1996, year <= 2024)
fit_us3 <- lm(pi ~ u, data = us3); s <- summary(fit_us3)
cat(sprintf("\nUS 1996-2024: pi = %.2f %+.2f*u  R2=%.2f\n",
            coef(fit_us3)[1], coef(fit_us3)[2], s$r.squared))
fit_nz3 <- lm(pi ~ u, data = nz3); s <- summary(fit_nz3)
cat(sprintf("NZ 1996-2024: pi = %.2f %+.2f*u  R2=%.2f\n",
            coef(fit_nz3)[1], coef(fit_nz3)[2], s$r.squared))

p_us3 <- pc_panel(us3, "u", "pi",
  title  = "United States, 1996\u20132024",
  xlab   = "Unemployment rate (%)",
  ylab   = "Inflation rate (% pa)",
  hline  = 2,
  eq_label = sprintf("hat(pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_us3)[1], coef(fit_us3)[2], summary(fit_us3)$r.squared),
  eq_x = max(us3$u, na.rm=TRUE), eq_y = max(us3$pi, na.rm=TRUE)*0.95)

p_nz3 <- pc_panel(nz3, "u", "pi",
  title  = "New Zealand, 1996\u20132024",
  xlab   = "Unemployment rate (%)",
  ylab   = "Inflation rate (% pa)",
  hline  = 2,
  eq_label = sprintf("hat(pi)==%.2f%+.2f*u~(R^2==%.2f)",
                     coef(fit_nz3)[1], coef(fit_nz3)[2], summary(fit_nz3)$r.squared),
  eq_x = max(nz3$u, na.rm=TRUE), eq_y = max(nz3$pi, na.rm=TRUE)*0.95)

fig3 <- p_us3 + p_nz3 +
  plot_annotation(
    title    = "Regime 3: Re-anchored Phillips Curve",
    subtitle = "Assumption: \u03c0\u1d49 = \u03c0* (anchored at central bank target) \u2014 includes 2020\u20132024",
    theme    = theme(
      plot.title    = element_text(size = 11, face = "bold", colour = col_primary),
      plot.subtitle = element_text(size = 9,  colour = "#555555")
    )
  )

ggsave(file.path(out_dir, "fig_pc_regime3.pdf"), fig3,
       width = 10, height = 4.5, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_pc_regime3.png"), fig3,
       width = 10, height = 4.5, dpi = 150)
cat("Saved fig_pc_regime3\n")

# ============================================================
# FIGURE 4: Level PC breakdown (1970-1995) — pi vs u (no clear pattern)
# ============================================================
us4 <- us %>% filter(year >= 1970, year <= 1986)
nz4 <- nz %>% filter(year >= 1970, year <= 1986)

p_us4 <- ggplot(us4, aes(x = u, y = pi)) +
  geom_point(colour = col_secondary, size = 1.8, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = col_fit, fill = col_fit, alpha = 0.12,
              linewidth = 0.9, se = TRUE) +
  labs(title = "United States, 1970\u20131986",
       x = "Unemployment rate (%)",
       y = "Inflation rate (% pa)") +
  theme_econs301(base_size = 9)

p_nz4 <- ggplot(nz4, aes(x = u, y = pi)) +
  geom_point(colour = col_secondary, size = 1.8, alpha = 0.8) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = col_fit, fill = col_fit, alpha = 0.12,
              linewidth = 0.9, se = TRUE) +
  labs(title = "New Zealand, 1970\u20131986",
       x = "Unemployment rate (%)",
       y = "Inflation rate (% pa)") +
  theme_econs301(base_size = 9)

fig4 <- p_us4 + p_nz4 +
  plot_annotation(
    title    = "Level Inflation vs Unemployment: The Trade-off Breaks Down",
    subtitle = "No stable negative relationship \u2014 level Phillips curve fails 1970\u20131986",
    theme    = theme(
      plot.title    = element_text(size = 11, face = "bold", colour = col_primary),
      plot.subtitle = element_text(size = 9,  colour = "#555555")
    )
  )

ggsave(file.path(out_dir, "fig_pc_level_breakdown.pdf"), fig4,
       width = 10, height = 4.5, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_pc_level_breakdown.png"), fig4,
       width = 10, height = 4.5, dpi = 150)
cat("Saved fig_pc_level_breakdown\n")

cat("\nAll combined figures saved.\n")
