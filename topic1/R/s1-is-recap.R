# ===================================================================
#  ECONS501 Topic 1, Section 1 — The demand side (IS recap)
#  Figures:
#    fig_s1_ad_components   : real AD components for NZ over time
#    fig_s1_investment_vol  : volatility of quarterly growth, by component
#  Data: OECD quarterly national accounts for NZ via FRED (chained
#        volume, seasonally adjusted, NZD million). 1987Q2-2023Q3.
#        (OECD MEI series discontinued end-2023; for a live course a
#         Stats NZ Infoshare pull would extend to the present.)
# ===================================================================

source("00-setup.R")

# ---- Series ids -------------------------------------------------
ids <- c(
  C = "NZLPFCEQDSMEI",   # private final consumption expenditure
  I = "NZLGFCFQDSMEI",   # gross fixed capital formation (investment)
  G = "NZLGFCEQDSMEI",   # government final consumption expenditure
  X = "NAEXKP06NZQ652S", # exports
  M = "NAEXKP07NZQ652S"  # imports
)

# ---- Download + merge ------------------------------------------
series <- lapply(names(ids), function(nm) {
  fred_csv(ids[[nm]]) |> rename(!!nm := !!ids[[nm]])
})
dat <- Reduce(function(a, b) full_join(a, b, by = "date"), series) |>
  arrange(date) |>
  filter(if_all(c(C, I, G, X, M), ~ !is.na(.))) |>
  mutate(NX  = X - M,
         GDP = C + I + G + X - M)

write_csv(dat, file.path(DIR_PROC, "s1_nz_expenditure.csv"))
message("sample: ", format(min(dat$date)), " to ", format(max(dat$date)),
        "  (", nrow(dat), " quarters)")

# ===================================================================
#  Figure 1: AD components over time (real levels)
# ===================================================================
comp_levels <- dat |>
  select(date, Consumption = C, Investment = I, Government = G, `Net exports` = NX) |>
  pivot_longer(-date, names_to = "component", values_to = "value") |>
  mutate(component = factor(component,
           levels = c("Consumption", "Investment", "Government", "Net exports")))

pal_comp <- c(Consumption = oi[["blue"]], Investment = oi[["vermillion"]],
              Government  = oi[["green"]], `Net exports` = oi[["purple"]])

p1 <- ggplot(comp_levels, aes(date, value, colour = component)) +
  geom_hline(yintercept = 0, colour = "#B9C2C0", linewidth = 0.3) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_comp) +
  scale_y_continuous(labels = label_number(scale = 1e-9)) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(title = "New Zealand aggregate demand components",
       subtitle = "Real quarterly flows, NZD billion (chained volume, SA)",
       x = NULL, y = NULL,
       caption = "Source: OECD Quarterly National Accounts via FRED.") +
  theme_econs501()

save_fig(p1, "fig_s1_ad_components", w = 6.4, h = 3.7)

# ===================================================================
#  Figure 2: investment is more volatile
#  SD of quarterly log-growth (annualised, %) by component
# ===================================================================
g <- dat |>
  transmute(date,
            Consumption = 100 * (log(C)   - log(lag(C))),
            Investment  = 100 * (log(I)   - log(lag(I))),
            GDP         = 100 * (log(GDP)  - log(lag(GDP))),
            Exports     = 100 * (log(X)   - log(lag(X)))) |>
  slice(-1)

vol <- g |>
  pivot_longer(-date, names_to = "series", values_to = "growth") |>
  group_by(series) |>
  summarise(sd = sd(growth, na.rm = TRUE), .groups = "drop") |>
  mutate(series = reorder(series, sd))

pal_vol <- ifelse(levels(vol$series) == "Investment", oi[["vermillion"]], oi[["grey"]])

p2 <- ggplot(vol, aes(sd, series, fill = series)) +
  geom_col(width = 0.68) +
  geom_text(aes(label = sprintf("%.1f", sd)), hjust = -0.18,
            size = 3.5, colour = "#1A2B2B") +
  scale_fill_manual(values = pal_vol, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Investment is far more volatile than consumption",
       subtitle = "Std. dev. of quarterly log-growth, % (1987–2023)",
       x = NULL, y = NULL,
       caption = "Source: OECD QNA via FRED.") +
  theme_econs501() +
  theme(panel.grid.major.y = element_blank())

save_fig(p2, "fig_s1_investment_vol", w = 6.0, h = 3.3)

message("Section 1 figures done.")
