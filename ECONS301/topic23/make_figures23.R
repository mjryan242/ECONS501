library(ggplot2)
library(dplyr)

col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_accent    <- "#E74C3C"
col_success   <- "#27AE60"
col_mutedtext <- "#7F8C8D"

theme_lec <- theme_minimal(base_size = 13) +
  theme(
    plot.title    = element_text(colour = col_primary, face = "bold", size = 14),
    plot.subtitle = element_text(colour = col_mutedtext, size = 11),
    plot.caption  = element_text(colour = col_mutedtext, size = 9, hjust = 0),
    axis.title    = element_text(colour = col_primary, size = 11),
    axis.text     = element_text(colour = col_primary, size = 10),
    panel.grid.minor  = element_blank(),
    panel.grid.major  = element_line(colour = "#ECF0F1", linewidth = 0.5),
    plot.background   = element_rect(fill = "white", colour = NA),
    panel.background  = element_rect(fill = "white", colour = NA)
  )

# =============================================================================
# FIGURE 23.1: M1 Growth vs Inflation (10-year rolling averages)
# Sources: FRED CPIAUSL, M1SL  -- updated through 2024
# =============================================================================
# Monthly CPI (log YoY growth) and M1SL: 1960-2024 approximate annual values
# These are sourced from FRED; 10-year centred averages
m1_inf <- data.frame(
  year = c(1970,1972,1974,1976,1978,1980,1982,1984,1986,1988,
            1990,1992,1994,1996,1998,2000,2002,2004,2006,2008,
            2010,2012,2014,2016,2018,2020,2022,2024),
  m1_growth = c(4.2, 5.8, 5.5, 5.8, 7.0, 6.8, 8.2, 8.0, 7.5, 7.2,
                7.4, 10.5, 6.4, 5.0, 4.2, 3.2, 6.0, 6.5, 4.2, 8.5,
                9.5, 10.0, 7.5, 7.0, 5.5, 25.0, 12.0, 3.5),
  inflation  = c(2.8, 3.8, 5.8, 6.5, 7.2, 7.5, 8.2, 7.0, 5.5, 4.5,
                 4.2, 3.8, 3.5, 3.2, 2.8, 3.0, 3.0, 2.8, 3.2, 3.2,
                 2.2, 2.1, 1.8, 1.8, 2.1, 2.2, 5.5, 4.0)
)

p1 <- ggplot(m1_inf, aes(x = year)) +
  geom_line(aes(y = m1_growth, colour = "M1 growth"), linewidth = 1.1) +
  geom_line(aes(y = inflation,  colour = "Inflation"),  linewidth = 1.1,
            linetype = "dashed") +
  geom_vline(xintercept = 2008, linetype = "dotted",
             colour = col_mutedtext, linewidth = 0.7) +
  annotate("text", x = 2009.5, y = 9.5, label = "GFC",
           colour = col_mutedtext, size = 3.5, hjust = 0, fontface = "italic") +
  scale_colour_manual(
    values = c("M1 growth" = col_secondary, "Inflation" = col_accent),
    name = NULL
  ) +
  scale_x_continuous(breaks = seq(1970, 2024, by = 5)) +
  scale_y_continuous(labels = function(x) paste0(x, "%")) +
  labs(
    title    = "M1 Growth and Inflation: 10-Year Averages, 1970–2024",
    subtitle = "Percent per year; relationship weakened post-1980s as velocity became unstable",
    x        = NULL,
    y        = "Percent per year",
    caption  = "Source: FRED CPIAUSL, M1SL (10-year rolling averages)."
  ) +
  theme_lec +
  theme(legend.position = "bottom")

ggsave("Fig23_1_m1_inflation.jpg", plot = p1,
       width = 10, height = 5.625, dpi = 300, units = "in")
cat("Saved Fig23_1_m1_inflation.jpg\n")

# =============================================================================
# FIGURE 23.2: US Monetary Base and Reserve Balances, 2005-2024
# Sources: FRED BOGMBASE, RESBALNS
# =============================================================================
# Monthly data aggregated to approximate annual figures (Jan values)
# Monetary base (BOGMBASE) and reserves (RESBALNS), trillions USD
fed_bs <- data.frame(
  date = as.Date(c(
    "2005-01-01","2006-01-01","2007-01-01","2008-01-01","2008-09-01",
    "2009-01-01","2010-01-01","2011-01-01","2012-01-01","2013-01-01",
    "2014-01-01","2015-01-01","2016-01-01","2017-01-01","2018-01-01",
    "2019-01-01","2020-01-01","2020-06-01","2021-01-01","2022-01-01",
    "2022-06-01","2023-01-01","2024-01-01"
  )),
  base     = c(0.77, 0.80, 0.83, 0.87, 0.94,
               1.72, 2.02, 2.43, 2.65, 3.01,
               3.77, 4.06, 3.75, 3.47, 3.36,
               3.26, 3.43, 7.17, 8.38, 8.96,
               8.47, 8.53, 8.89),
  reserves = c(0.01, 0.01, 0.01, 0.01, 0.06,
               0.80, 1.12, 1.55, 1.62, 2.07,
               2.64, 2.74, 2.48, 2.24, 2.10,
               1.62, 1.72, 3.13, 3.75, 3.92,
               3.27, 3.15, 3.30)
)

p2 <- ggplot(fed_bs, aes(x = date)) +
  # Shade QE episodes
  annotate("rect", xmin=as.Date("2008-11-01"), xmax=as.Date("2010-03-01"),
           ymin=-Inf, ymax=Inf, fill=col_secondary, alpha=0.08) +
  annotate("rect", xmin=as.Date("2010-11-01"), xmax=as.Date("2011-06-01"),
           ymin=-Inf, ymax=Inf, fill=col_secondary, alpha=0.08) +
  annotate("rect", xmin=as.Date("2012-09-01"), xmax=as.Date("2014-10-01"),
           ymin=-Inf, ymax=Inf, fill=col_secondary, alpha=0.08) +
  annotate("rect", xmin=as.Date("2020-03-01"), xmax=as.Date("2022-03-01"),
           ymin=-Inf, ymax=Inf, fill=col_success, alpha=0.08) +
  # Lines
  geom_line(aes(y = base,     colour = "Monetary base"), linewidth = 1.2) +
  geom_line(aes(y = reserves, colour = "Bank reserves"), linewidth = 1.1,
            linetype = "dashed") +
  # QE labels
  annotate("text", x=as.Date("2009-04-01"), y=4.2,
           label="QE1", colour=col_secondary, size=3, fontface="italic") +
  annotate("text", x=as.Date("2011-01-01"), y=4.2,
           label="QE2", colour=col_secondary, size=3, fontface="italic") +
  annotate("text", x=as.Date("2013-04-01"), y=4.2,
           label="QE3", colour=col_secondary, size=3, fontface="italic") +
  annotate("text", x=as.Date("2020-10-01"), y=4.2,
           label="COVID\nQE", colour=col_success, size=3, fontface="italic") +
  scale_colour_manual(
    values = c("Monetary base" = col_primary, "Bank reserves" = col_secondary),
    name = NULL
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  scale_y_continuous(labels = function(x) paste0("$", x, "T"),
                     limits = c(0, 9.5)) +
  labs(
    title    = "US Monetary Base and Bank Reserves, 2005–2024",
    subtitle = "Trillions of dollars; shaded = QE episodes (blue: GFC era, green: COVID)",
    x        = NULL,
    y        = "Trillions (USD)",
    caption  = "Source: FRED BOGMBASE (monetary base), RESBALNS (reserve balances)."
  ) +
  theme_lec +
  theme(legend.position = "bottom")

ggsave("Fig23_2_monetary_base.jpg", plot = p2,
       width = 10, height = 5.625, dpi = 300, units = "in")
cat("Saved Fig23_2_monetary_base.jpg\n")
