# NZ Phillips Curve Figures for Chapter 8
# Creates figures for three historical periods using NZ data

library(ggplot2)
library(dplyr)
library(readr)
library(stringr)

# ============================================================
# Helper: ECONS301 theme
# ============================================================
theme_econs301 <- function() {
  theme_minimal(base_size = 12) +
    theme(
      panel.grid.minor   = element_blank(),
      panel.grid.major   = element_line(colour = "grey90", linewidth = 0.4),
      axis.title         = element_text(size = 11, colour = "#2D3E50"),
      axis.text          = element_text(size = 9,  colour = "#2D3E50"),
      plot.title         = element_text(size = 13, face = "bold", colour = "#2D3E50"),
      plot.subtitle      = element_text(size = 9,  colour = "#666666"),
      legend.position    = "none",
      plot.background    = element_rect(fill = "white", colour = NA),
      panel.background   = element_rect(fill = "white", colour = NA)
    )
}

col_primary   <- "#2D3E50"
col_secondary <- "#3498DB"
col_accent    <- "#E74C3C"
col_fit       <- "#E74C3C"

out_dir <- here::here("topic08", "figures")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ============================================================
# 1. LOAD AND CLEAN DATA
# ============================================================

# --- Inflation ---
inf_raw <- readLines(here::here("topic08", "Annual_inflation.csv"))
# Keep lines that start with "YYYYQN",value
inf_lines <- inf_raw[grepl('^"[0-9]{4}Q[1-4]"', inf_raw)]
inf_df <- data.frame(
  qtr = str_extract(inf_lines, "[0-9]{4}Q[1-4]"),
  pi  = as.numeric(str_extract(inf_lines, '(?<=,)[\\-0-9\\.]+$'))
) %>%
  filter(!is.na(pi)) %>%
  mutate(
    year = as.integer(str_extract(qtr, "^[0-9]{4}")),
    q    = as.integer(str_extract(qtr, "[0-9]$"))
  )

# --- Unemployment ---
ur_raw <- read_csv(here::here("topic08", "UR_1850.csv"), skip = 0, col_names = TRUE,
                   show_col_types = FALSE)
# Column names: Year, Female %, Male %, Total %
names(ur_raw) <- c("qtr", "female", "male", "total")
ur_df <- ur_raw %>%
  filter(grepl("^[0-9]{4}Q", qtr)) %>%
  mutate(
    u    = as.numeric(total),
    year = as.integer(str_extract(qtr, "^[0-9]{4}")),
    q    = as.integer(str_extract(qtr, "[0-9]$"))
  ) %>%
  filter(!is.na(u))

# --- Merge ---
nz <- inner_join(inf_df, ur_df, by = c("qtr", "year", "q")) %>%
  arrange(year, q) %>%
  mutate(delta_pi = pi - lag(pi, 4))  # change in inflation vs same quarter last year

cat("Merged NZ data: ", nrow(nz), "quarters, from", min(nz$year), "to", max(nz$year), "\n")

# ============================================================
# Helper: plot_pc()  --  standard scatter + OLS line
# ============================================================
plot_pc <- function(df, xvar, yvar, title, subtitle,
                    xlab = "Unemployment rate (%)",
                    ylab = "Inflation rate (% pa)",
                    xlim = NULL, ylim = NULL,
                    label_years = NULL) {

  p <- ggplot(df, aes(x = .data[[xvar]], y = .data[[yvar]])) +
    geom_point(colour = col_secondary, size = 2, alpha = 0.8) +
    geom_smooth(method = "lm", formula = y ~ x,
                colour = col_fit, fill = col_fit, alpha = 0.15,
                linewidth = 1.0, se = TRUE) +
    labs(title = title, subtitle = subtitle,
         x = xlab, y = ylab) +
    theme_econs301()

  if (!is.null(xlim)) p <- p + coord_cartesian(xlim = xlim, ylim = ylim)
  if (!is.null(label_years)) {
    lab_df <- df %>% filter(year %in% label_years & q == 4)
    p <- p + ggrepel::geom_text_repel(
      data = lab_df,
      aes(label = year), size = 3, colour = col_primary
    )
  }
  p
}

# ============================================================
# FIGURE 1: Original Phillips Curve (pre-1970, using NZ data)
# Approximate NZ period: 1960–1969 (quarterly)
# ============================================================
df1 <- nz %>% filter(year >= 1960, year <= 1969, !is.na(u), !is.na(pi))

fit1 <- lm(pi ~ u, data = df1)
cat("\n--- Original PC (NZ 1960-69) ---\n")
print(summary(fit1))
eq1 <- sprintf("pi == %.2f %+.2f * u  (R^2 = %.2f)",
               coef(fit1)[1], coef(fit1)[2], summary(fit1)$r.squared)
cat(eq1, "\n")

p1 <- ggplot(df1, aes(x = u, y = pi)) +
  geom_point(colour = col_secondary, size = 2.5, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = col_fit, linewidth = 1.0, se = TRUE,
              fill = col_fit, alpha = 0.12) +
  annotate("text", x = max(df1$u, na.rm = TRUE) * 0.95,
           y = max(df1$pi, na.rm = TRUE) * 0.9,
           label = sprintf("hat(pi) == %.2f %+.2f*u",
                           coef(fit1)[1], coef(fit1)[2]),
           parse = TRUE, hjust = 1, size = 3.5, colour = col_fit) +
  labs(title = "NZ Phillips Curve, 1960–1969",
       subtitle = "Original level trade-off: low unemployment associated with high inflation",
       x = "Unemployment rate (%)", y = "Inflation rate (% pa)") +
  theme_econs301()

ggsave(file.path(out_dir, "fig_nz_pc_original.pdf"), p1,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_nz_pc_original.png"), p1,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig_nz_pc_original\n")

# ============================================================
# FIGURE 2: Accelerationist PC (NZ 1970–1995)
# Plot delta_pi vs u
# ============================================================
df2 <- nz %>% filter(year >= 1970, year <= 1995, !is.na(u), !is.na(delta_pi))

fit2 <- lm(delta_pi ~ u, data = df2)
cat("\n--- Accelerationist PC (NZ 1970-95) ---\n")
print(summary(fit2))
cat(sprintf("delta_pi == %.2f %+.2f * u  (R^2 = %.2f)\n",
            coef(fit2)[1], coef(fit2)[2], summary(fit2)$r.squared))
un_est2 <- -coef(fit2)[1] / coef(fit2)[2]
cat(sprintf("Implied natural rate: %.1f%%\n", un_est2))

p2 <- ggplot(df2, aes(x = u, y = delta_pi)) +
  geom_hline(yintercept = 0, colour = "grey60", linetype = "dashed") +
  geom_point(colour = col_secondary, size = 2.5, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = col_fit, linewidth = 1.0, se = TRUE,
              fill = col_fit, alpha = 0.12) +
  annotate("text",
           x = max(df2$u, na.rm = TRUE) * 0.95,
           y = max(df2$delta_pi, na.rm = TRUE) * 0.9,
           label = sprintf("hat(Delta*pi) == %.2f %+.2f*u",
                           coef(fit2)[1], coef(fit2)[2]),
           parse = TRUE, hjust = 1, size = 3.5, colour = col_fit) +
  annotate("text",
           x = un_est2, y = min(df2$delta_pi, na.rm = TRUE) * 0.85,
           label = paste0("u[n] %~~% ", round(un_est2, 1), "*'%'"),
           parse = TRUE, size = 3.2, colour = col_primary, hjust = 0.5) +
  geom_vline(xintercept = un_est2, colour = col_primary,
             linetype = "dotted", linewidth = 0.7) +
  labs(title = "NZ Accelerationist Phillips Curve, 1970–1995",
       subtitle = "Change in inflation vs unemployment — no level trade-off",
       x = "Unemployment rate (%)", y = "Change in inflation rate (pp)") +
  theme_econs301()

ggsave(file.path(out_dir, "fig_nz_pc_accel.pdf"), p2,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_nz_pc_accel.png"), p2,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig_nz_pc_accel\n")

# ============================================================
# FIGURE 3: Re-anchored PC (NZ 1996–2019, excl. COVID)
# Level pi vs u
# ============================================================
df3 <- nz %>% filter(year >= 1996, year <= 2019, !is.na(u), !is.na(pi))

fit3 <- lm(pi ~ u, data = df3)
cat("\n--- Re-anchored PC (NZ 1996-2019) ---\n")
print(summary(fit3))
cat(sprintf("pi == %.2f %+.2f * u  (R^2 = %.2f)\n",
            coef(fit3)[1], coef(fit3)[2], summary(fit3)$r.squared))

p3 <- ggplot(df3, aes(x = u, y = pi)) +
  geom_hline(yintercept = 2, colour = "grey60", linetype = "dashed",
             linewidth = 0.7) +
  annotate("text", x = max(df3$u, na.rm=TRUE),
           y = 2.25, label = "2% target", size = 3, colour = "grey50", hjust = 1) +
  geom_point(colour = col_secondary, size = 2.5, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x,
              colour = col_fit, linewidth = 1.0, se = TRUE,
              fill = col_fit, alpha = 0.12) +
  annotate("text",
           x = max(df3$u, na.rm = TRUE) * 0.95,
           y = max(df3$pi, na.rm = TRUE) * 0.9,
           label = sprintf("hat(pi) == %.2f %+.2f*u",
                           coef(fit3)[1], coef(fit3)[2]),
           parse = TRUE, hjust = 1, size = 3.5, colour = col_fit) +
  labs(title = "NZ Re-anchored Phillips Curve, 1996–2019",
       subtitle = "Level trade-off returns under RBNZ inflation targeting",
       x = "Unemployment rate (%)", y = "Inflation rate (% pa)") +
  theme_econs301()

ggsave(file.path(out_dir, "fig_nz_pc_reanchored.pdf"), p3,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_nz_pc_reanchored.png"), p3,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig_nz_pc_reanchored\n")

# ============================================================
# FIGURE 4: Full NZ history (2020–2025 highlighted)
# ============================================================
df_all <- nz %>%
  filter(!is.na(u), !is.na(pi)) %>%
  mutate(period = case_when(
    year < 1970                    ~ "Pre-1970",
    year >= 1970 & year <= 1995    ~ "1970–1995",
    year >= 1996 & year <= 2019    ~ "1996–2019",
    year >= 2020                   ~ "2020–present",
    TRUE ~ NA_character_
  ))

period_colours <- c(
  "Pre-1970"     = "#95a5a6",
  "1970–1995"    = "#e67e22",
  "1996–2019"    = "#3498DB",
  "2020–present" = "#E74C3C"
)

p_all <- ggplot(df_all, aes(x = u, y = pi, colour = period)) +
  geom_point(size = 1.8, alpha = 0.75) +
  scale_colour_manual(values = period_colours, name = "Period") +
  labs(title = "NZ Inflation vs Unemployment: Full History",
       subtitle = "Colour-coded by regime period",
       x = "Unemployment rate (%)", y = "Inflation rate (% pa)") +
  theme_econs301() +
  theme(legend.position = "right",
        legend.title = element_text(size = 9),
        legend.text  = element_text(size = 8))

ggsave(file.path(out_dir, "fig_nz_pc_all.pdf"), p_all,
       width = 10, height = 5.625, device = cairo_pdf)
ggsave(file.path(out_dir, "fig_nz_pc_all.png"), p_all,
       width = 10, height = 5.625, dpi = 150)
cat("Saved fig_nz_pc_all\n")

cat("\nAll figures saved to", out_dir, "\n")
