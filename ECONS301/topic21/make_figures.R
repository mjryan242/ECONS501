library(ggplot2)
library(dplyr)

col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_accent    <- "#E74C3C"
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

# ── Figure 1: US Federal Debt / GDP since 1900 ──────────────────────────────
# Data: Historical Statistics of the United States + FRED GFDGDPA188S
us <- data.frame(
  year = c(1900,1905,1910,1915,1916,1917,1918,1919,1920,1921,1922,1923,
            1924,1925,1926,1927,1928,1929,1930,1931,1932,1933,1934,1935,
            1936,1937,1938,1939,1940,1941,1942,1943,1944,1945,1946,1947,
            1948,1949,1950,1955,1960,1965,1970,1975,1980,1985,1990,1995,
            2000,2005,2007,2008,2009,2010,2011,2012,2013,2014,2015,2016,
            2017,2018,2019,2020,2021,2022,2023),
  debt = c(15, 9, 7, 5, 4, 14, 30, 33, 29, 25, 20, 17,
           16, 15, 13, 13, 12, 16, 20, 27, 34, 40, 42, 42,
           45, 38, 40, 43, 52, 65, 92, 104, 109, 119, 109, 88,
           74, 78, 94, 67, 56, 46, 37, 35, 32, 43, 55, 66,
           55, 62, 64, 69, 83, 91, 98, 100, 101, 103, 100, 106,
           105, 107, 107, 129, 125, 119, 122)
)

# Shaded regions
depression <- data.frame(xmin=1929, xmax=1933, ymin=-Inf, ymax=Inf)
ww1        <- data.frame(xmin=1917, xmax=1919, ymin=-Inf, ymax=Inf)
ww2        <- data.frame(xmin=1941, xmax=1945, ymin=-Inf, ymax=Inf)

p1 <- ggplot(us, aes(x=year, y=debt)) +
  geom_rect(data=ww1, aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
            inherit.aes=FALSE, fill=col_accent, alpha=0.12) +
  geom_rect(data=depression, aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
            inherit.aes=FALSE, fill=col_secondary, alpha=0.15) +
  geom_rect(data=ww2, aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax),
            inherit.aes=FALSE, fill=col_accent, alpha=0.12) +
  geom_line(colour=col_primary, linewidth=1.2) +
  geom_point(colour=col_primary, size=1.2) +
  annotate("text", x=1918, y=112, label="World\nWar I",
           colour=col_accent, size=3, fontface="italic") +
  annotate("text", x=1931, y=112, label="Great\nDepression",
           colour=col_secondary, size=3, fontface="italic") +
  annotate("text", x=1943, y=30, label="World\nWar II",
           colour=col_accent, size=3, fontface="italic") +
  scale_x_continuous(breaks=seq(1900,2025,by=10), expand=c(0.01,0)) +
  scale_y_continuous(labels=function(x) paste0(x,"%"), limits=c(0,135)) +
  labs(
    title    = "US Federal Debt as a Share of GDP, 1900--2023",
    subtitle = "Debt held by the public; shaded regions = World War I, Great Depression, World War II",
    x        = NULL,
    y        = "Debt / GDP (%)",
    caption  = "Sources: Historical Statistics of the United States (pre-1940); FRED GFDGDPA188S (1940 onward)."
  ) +
  theme_lec

ggsave("Fig21_4_debt_new.jpg", plot=p1,
       width=10, height=5.625, dpi=300, units="in")
cat("Saved Fig21_4_debt_new.jpg\n")

# ── Figure 2: Euro Area Budget Deficit/Surplus, 1995--2024 ──────────────────
# Sources: ECB, Eurostat, IMF WEO Oct 2024
ea <- data.frame(
  year    = c(1995,1997,1999,2001,2003,2005,2007,2009,2011,2013,
              2015,2016,2017,2018,2019,2020,2021,2022,2023,2024),
  deficit = c(5.3, 2.7, 1.5, 2.0, 3.1, 2.7, 0.7, 6.3, 4.2, 3.1,
              2.1, 1.5, 1.0, 0.5, 0.6, 7.3, 5.3, 3.5, 3.6, 3.0)
)

p2 <- ggplot(ea, aes(x=year, y=deficit)) +
  geom_rect(aes(xmin=2019.5, xmax=2021.5, ymin=-Inf, ymax=Inf),
            fill=col_secondary, alpha=0.10, inherit.aes=FALSE) +
  annotate("text", x=2020.5, y=6.8, label="COVID-19",
           colour=col_secondary, size=3, fontface="italic") +
  geom_hline(yintercept=3, linetype="dashed",
             colour=col_accent, linewidth=0.8) +
  geom_line(colour=col_primary, linewidth=1.2) +
  geom_point(colour=col_primary, size=2) +
  annotate("text", x=1997.5, y=3.4, label="3% ceiling\n(SGP)",
           colour=col_accent, size=3, hjust=0) +
  scale_x_continuous(breaks=seq(1995,2025,by=5), expand=c(0.02,0)) +
  scale_y_continuous(labels=function(x) paste0(x,"%"),
                     limits=c(0,8.5)) +
  labs(
    title    = "Euro Area General Government Deficit, 1995--2024",
    subtitle = "Budget deficit as % of GDP; dashed line = Stability and Growth Pact 3% ceiling",
    x        = NULL,
    y        = "Deficit / GDP (%)",
    caption  = "Sources: ECB; Eurostat; IMF World Economic Outlook, October 2024 (2024 = estimate)."
  ) +
  theme_lec

ggsave("Fig21_euro_deficit.jpg", plot=p2,
       width=10, height=5.625, dpi=300, units="in")
cat("Saved Fig21_euro_deficit.jpg\n")
