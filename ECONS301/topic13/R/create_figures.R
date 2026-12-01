# ==============================================================================
# create_figures.R
# Lecture 13 -- The Challenges of Growth
# Generates: Fig13_TFP_growth.jpg
#
# Data: us_tfp.csv  (MFPNFBS -- nonfarm business MFP level, annual, 1948-2025)
# Run from topic_13 folder:
#   Rscript R/create_figures.R
# ==============================================================================

library(readr)
library(dplyr)
library(ggplot2)
library(scales)

# ── Style constants ────────────────────────────────────────────────────────────
col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_accent    <- "#E74C3C"
col_mutedtext <- "#7F8C8D"
col_success   <- "#27AE60"

theme_lecture <- theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(colour = col_primary,   face = "bold", size = 14),
    plot.subtitle = element_text(colour = col_mutedtext, size = 11),
    plot.caption  = element_text(colour = col_mutedtext, size = 9, hjust = 0),
    axis.title    = element_text(colour = col_primary,   size = 11),
    axis.text     = element_text(colour = col_primary,   size = 10),
    panel.grid.minor  = element_blank(),
    panel.grid.major  = element_line(colour = "#ECF0F1", linewidth = 0.5),
    plot.background   = element_rect(fill = "white", colour = NA),
    panel.background  = element_rect(fill = "white", colour = NA)
  )

# ── Load data ──────────────────────────────────────────────────────────────────
tfp <- read_csv("us_tfp.csv",
                col_types = cols(
                  observation_date = col_character(),
                  MFPNFBS          = col_double()
                )) %>%
  mutate(
    year = as.integer(sub(".*/", "", observation_date))   # extract year from date
  ) %>%
  arrange(year) %>%
  mutate(
    tfp_growth = (MFPNFBS / lag(MFPNFBS) - 1) * 100
  ) %>%
  filter(!is.na(tfp_growth))   # drop first row (no lag)

# ── 5-year rolling average for trend line ─────────────────────────────────────
tfp <- tfp %>%
  mutate(
    roll5 = stats::filter(tfp_growth, rep(1/5, 5), sides = 2) %>% as.numeric()
  )

# ── Shade post-2005 slowdown period ───────────────────────────────────────────
slowdown_start <- 2005

# ── Plot ───────────────────────────────────────────────────────────────────────
p <- ggplot(tfp, aes(x = year, y = tfp_growth)) +

  # Shade slowdown era
  annotate("rect",
           xmin = slowdown_start, xmax = max(tfp$year) + 0.5,
           ymin = -Inf, ymax = Inf,
           fill = col_secondary, alpha = 0.08) +

  # Zero line
  geom_hline(yintercept = 0, colour = col_mutedtext, linewidth = 0.4,
             linetype = "dashed") +

  # Annual bars
  geom_col(aes(fill = tfp_growth >= 0), width = 0.7, show.legend = FALSE) +
  scale_fill_manual(values = c("TRUE" = col_secondary, "FALSE" = col_accent)) +

  # 5-year rolling average
  geom_line(aes(y = roll5), colour = col_primary, linewidth = 1.1,
            na.rm = TRUE) +

  # Label slowdown region
  annotate("text",
           x = slowdown_start + 1, y = max(tfp$tfp_growth, na.rm = TRUE) * 0.92,
           label = "Productivity\nslowdown",
           colour = col_secondary, size = 3.5, hjust = 0, fontface = "italic") +

  scale_x_continuous(breaks = seq(1950, 2025, by = 10), expand = c(0.01, 0)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +

  labs(
    title    = "US Total Factor Productivity Growth, 1949–2025",
    subtitle = "Nonfarm business sector (MFPNFBS); bars = annual growth, line = 5-year rolling average",
    x        = NULL,
    y        = "Annual TFP growth (%)",
    caption  = "Source: US Bureau of Labor Statistics."
  ) +
  theme_lecture

# ── Save ───────────────────────────────────────────────────────────────────────
ggsave("Fig13_TFP_growth.jpg", plot = p,
       width = 10, height = 5.625, dpi = 300, units = "in")

cat("Saved: Fig13_TFP_growth.jpg\n")
