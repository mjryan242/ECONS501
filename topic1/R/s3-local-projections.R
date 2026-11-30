# ===================================================================
#  ECONS501 Topic 1, Section 3 — Validating the model with data
#  Local projections (Jorda 2005) of output, prices and the policy
#  rate to an identified monetary policy shock. We check the SHAPE of
#  the empirical IRFs against the 3-equation model's predictions.
#
#  Identification (teaching baseline): recursive / Cholesky with the
#  policy rate ordered last — the shock is the part of the funds rate
#  not explained by the CB's systematic response to current & lagged
#  output and inflation. For NZ, swap `shock` for the user's
#  high-frequency OCR-surprise series (one-line change, see NOTE).
#
#  Data: US quarterly, 1960-2007 (pre-ZLB). GDPC1, CPIAUCSL, FEDFUNDS.
#  Output: figures/fig_s3_lp_irf.pdf
# ===================================================================

source("00-setup.R")
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })

# ---- Monthly -> quarterly (average within quarter) --------------
to_q <- function(df, nm) {
  df |>
    mutate(q = as.Date(cut(date, "quarter"))) |>
    group_by(q) |>
    summarise(v = mean(.data[[nm]], na.rm = TRUE), .groups = "drop") |>
    rename(date = q, !!nm := v)
}

gdp <- fred_csv("GDPC1")                         # real GDP, quarterly
cpi <- fred_csv("CPIAUCSL") |> to_q("CPIAUCSL")  # CPI, monthly -> quarterly
ff  <- fred_csv("FEDFUNDS") |> to_q("FEDFUNDS")  # fed funds, monthly -> quarterly

d <- gdp |>
  full_join(cpi, by = "date") |>
  full_join(ff,  by = "date") |>
  arrange(date) |>
  filter(date >= as.Date("1960-01-01"), date <= as.Date("2007-10-01")) |>
  transmute(date,
            lgdp = 100 * log(GDPC1),
            lcpi = 100 * log(CPIAUCSL),
            ff   = FEDFUNDS) |>
  mutate(dy = lgdp - lag(lgdp),          # output growth (%)
         pi = lcpi - lag(lcpi))          # inflation (%)

# ---- Identify the monetary policy shock (recursive) -------------
# Funds rate responds to its own lags and to current+lagged output & inflation.
shock_fit <- lm(ff ~ lag(ff, 1) + lag(ff, 2) + dy + lag(dy, 1) + pi + lag(pi, 1), data = d)
d$shock <- NA_real_
d$shock[as.integer(names(residuals(shock_fit)))] <- residuals(shock_fit)
# NOTE (NZ): replace the two lines above with
#   d <- left_join(d, read_csv("data/raw/nz_mp_surprises.csv"), by="date")
# where the file holds a high-frequency OCR surprise column named `shock`.

# ---- Local projections -----------------------------------------
# For horizon h: (z_{t+h} - z_{t-1}) = b_h * shock_t + controls + u.
# Controls: 2 lags of dy, pi, ff, shock. Newey-West SEs (lag h+1).
H <- 16
ctrl <- d |>
  transmute(date, dy, pi, ff, shock,
            L1dy = lag(dy), L2dy = lag(dy, 2),
            L1pi = lag(pi), L2pi = lag(pi, 2),
            L1ff = lag(ff), L2ff = lag(ff, 2),
            L1sh = lag(shock), L2sh = lag(shock, 2))

lp_irf <- function(zvar) {
  z <- d[[zvar]]
  out <- lapply(0:H, function(h) {
    dep <- dplyr::lead(z, h) - dplyr::lag(z, 1)
    df  <- cbind(dep = dep, ctrl[, c("shock","L1dy","L2dy","L1pi","L2pi","L1ff","L2ff","L1sh","L2sh")])
    df  <- df[stats::complete.cases(df), ]
    m   <- lm(dep ~ shock + L1dy + L2dy + L1pi + L2pi + L1ff + L2ff + L1sh + L2sh, data = df)
    ct  <- coeftest(m, vcov. = NeweyWest(m, lag = h + 1, prewhite = FALSE))
    tibble(h = h, b = ct["shock", 1], se = ct["shock", 2])
  })
  bind_rows(out)
}

irf_gdp <- lp_irf("lgdp");  irf_cpi <- lp_irf("lcpi");  irf_ff <- lp_irf("ff")

# ---- Normalise to a +100bp funds-rate shock on impact ----------
scale <- 1 / irf_ff$b[irf_ff$h == 0]
mk <- function(df, lab) df |>
  mutate(b = b * scale, se = se * scale,
         lo = b - 1.645 * se, hi = b + 1.645 * se, var = lab)

irf <- bind_rows(
  mk(irf_gdp, "Real GDP (%)"),
  mk(irf_cpi, "Price level, CPI (%)"),
  mk(irf_ff,  "Fed funds rate (pp)")
) |>
  mutate(var = factor(var, levels = c("Real GDP (%)", "Price level, CPI (%)", "Fed funds rate (pp)")))

write_csv(irf, file.path(DIR_PROC, "s3_lp_irf.csv"))
message(sprintf("Output trough: %.2f%% at h=%d",
                min(irf$b[irf$var=="Real GDP (%)"]),
                irf$h[irf$var=="Real GDP (%)"][which.min(irf$b[irf$var=="Real GDP (%)"])]))

# ---- Plot -------------------------------------------------------
p <- ggplot(irf, aes(h, b)) +
  geom_hline(yintercept = 0, colour = oi[["grey"]], linewidth = 0.4) +
  geom_ribbon(aes(ymin = lo, ymax = hi), fill = wk_accent, alpha = 0.18) +
  geom_line(colour = wk_accent, linewidth = 0.9) +
  facet_wrap(~var, scales = "free_y") +
  labs(title = "Empirical check: responses to a +100bp monetary policy shock",
       subtitle = "US local projections (Jordà), 1960–2007; shaded 90% bands",
       x = "Quarters after shock", y = NULL,
       caption = "Recursive (Cholesky) shock from FRED data. Output and prices fall — the model's recessionary disinflation, in the data.") +
  theme_econs501() +
  theme(strip.text = element_text(face = "bold", colour = "#1A2B2B"))

save_fig(p, "fig_s3_lp_irf", w = 7.4, h = 3.0)
message("Section 3 local projections done.")
