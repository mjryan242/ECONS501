# ===================================================================
#  ECONS501 Topic 1, Section 2 — Forward-looking consumption
#  Tests the PIH/Euler restriction against US data:
#    (1) Hall predictability test: is consumption growth forecastable?
#    (2) Campbell-Mankiw (1989): dc = lambda*dy + ..., OLS vs IV.
#  Outputs:
#    figures/fig_s2_cm_scatter.pdf  — dc vs dy with OLS & IV fits
#    figures/tab_s2_cm.tex          — results table (\input by slides+notes)
#  Data: US real PCE (PCECC96) and real disposable income (DPIC96),
#        quarterly, 1960Q1-2019Q4 (pre-COVID, to avoid 2020 outliers).
# ===================================================================

source("00-setup.R")
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })

# ---- Manual 2SLS with Newey-West (HAC) standard errors ----------
nw_meat <- function(scores, L) {
  n <- nrow(scores)
  S <- crossprod(scores) / n
  if (L > 0) for (l in 1:L) {
    w <- 1 - l / (L + 1)
    G <- crossprod(scores[(l + 1):n, , drop = FALSE], scores[1:(n - l), , drop = FALSE]) / n
    S <- S + w * (G + t(G))
  }
  S
}
tsls_hac <- function(y, X, Z, L = 4) {
  # X: n x p regressors (incl. intercept); Z: n x q instruments (q >= p)
  ZtZi <- solve(crossprod(Z))
  Xhat <- Z %*% (ZtZi %*% crossprod(Z, X))
  beta <- solve(crossprod(Xhat), crossprod(Xhat, y))
  u    <- as.numeric(y - X %*% beta)
  n    <- nrow(X)
  bread <- solve(crossprod(Xhat) / n)
  meat  <- nw_meat(Xhat * u, L)
  V  <- bread %*% meat %*% bread / n
  se <- sqrt(diag(V))
  list(beta = as.numeric(beta), se = se)
}

# ---- Data -------------------------------------------------------
cons <- fred_csv("PCECC96")   # real personal consumption expenditure
inc  <- fred_csv("DPIC96")    # real disposable personal income

d <- full_join(cons, inc, by = "date") |>
  arrange(date) |>
  filter(date >= as.Date("1960-01-01"), date <= as.Date("2019-12-31")) |>
  mutate(dc = 100 * (log(PCECC96) - log(lag(PCECC96))),
         dy = 100 * (log(DPIC96)  - log(lag(DPIC96))))

reg <- d |>
  transmute(date, dc, dy,
            dc2 = lag(dc, 2), dc3 = lag(dc, 3), dc4 = lag(dc, 4),
            dy2 = lag(dy, 2), dy3 = lag(dy, 3), dy4 = lag(dy, 4)) |>
  filter(if_all(c(dc, dy, dc2, dc3, dc4, dy2, dy3, dy4), ~ !is.na(.)))

N <- nrow(reg)
message("Estimation sample: ", format(min(reg$date)), " to ", format(max(reg$date)),
        "  (N = ", N, ")")

# ---- (1) Hall predictability (Euler) test -----------------------
# Under the PIH, consumption growth is unforecastable from lagged info.
pre  <- lm(dc ~ dc2 + dc3 + dy2 + dy3, data = reg)
fst  <- summary(pre)$fstatistic
pval <- unname(pf(fst[1], fst[2], fst[3], lower.tail = FALSE))

# ---- (2) Campbell-Mankiw: dc = a + lambda*dy + u ----------------
ols   <- lm(dc ~ dy, data = reg)
ctols <- coeftest(ols, vcov. = NeweyWest(ols, lag = 4, prewhite = FALSE))
lam_ols <- coef(ols)[["dy"]];  se_ols <- ctols["dy", "Std. Error"]
a_ols   <- coef(ols)[["(Intercept)"]]

y  <- reg$dc
X  <- cbind(1, reg$dy)
Z  <- cbind(1, reg$dc2, reg$dc3, reg$dc4, reg$dy2, reg$dy3, reg$dy4)
iv <- tsls_hac(y, X, Z, L = 4)
a_iv <- iv$beta[1]; lam_iv <- iv$beta[2]; se_iv <- iv$se[2]

message(sprintf("lambda  OLS = %.3f (%.3f)   IV = %.3f (%.3f)   pred. p = %.4f",
                lam_ols, se_ols, lam_iv, se_iv, pval))

# ---- Results table (LaTeX fragment) -----------------------------
star <- function(b, se) { t <- abs(b / se); if (t > 2.58) "^{***}" else if (t > 1.96) "^{**}" else if (t > 1.64) "^{*}" else "" }
qlab <- function(dt) paste0(format(dt, "%Y"), "Q", (as.integer(format(dt, "%m")) + 2) %/% 3)
samp <- paste0(qlab(min(reg$date)), "--", qlab(max(reg$date)))
pv <- if (pval < 0.001) "<0.001" else sprintf("%.3f", pval)
tab <- c(
  "\\begin{tabular}{lcc}",
  "\\toprule",
  " & OLS & IV \\\\",
  "\\midrule",
  sprintf("$\\lambda$: response to $\\Delta y$ & $%.2f%s$ & $%.2f%s$ \\\\",
          lam_ols, star(lam_ols, se_ols), lam_iv, star(lam_iv, se_iv)),
  sprintf("\\quad(Newey--West SE) & $(%.2f)$ & $(%.2f)$ \\\\", se_ols, se_iv),
  "\\midrule",
  sprintf("Pure-PIH test, $p$ & \\multicolumn{2}{c}{$%s$} \\\\", pv),
  sprintf("Sample, $N$ & \\multicolumn{2}{c}{%s, %d} \\\\", samp, N),
  "\\bottomrule",
  "\\end{tabular}"
)
writeLines(tab, file.path(DIR_FIG, "tab_s2_cm.tex"))
message("wrote ", file.path(DIR_FIG, "tab_s2_cm.tex"))

# ---- Scatter: dc vs dy with OLS and IV fits ---------------------
p <- ggplot(reg, aes(dy, dc)) +
  geom_hline(yintercept = 0, colour = "#D4DAD8", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "#D4DAD8", linewidth = 0.3) +
  geom_point(colour = oi[["grey"]], alpha = 0.45, size = 1.3) +
  geom_abline(aes(slope = 1, intercept = 0, linetype = "45°: no smoothing"),
              colour = "#B9C2C0", linewidth = 0.6) +
  geom_abline(aes(slope = lam_ols, intercept = a_ols, colour = "OLS"), linewidth = 1) +
  geom_abline(aes(slope = lam_iv,  intercept = a_iv,  colour = "IV (2SLS)"), linewidth = 1) +
  scale_colour_manual(values = c("OLS" = oi[["blue"]], "IV (2SLS)" = oi[["vermillion"]])) +
  scale_linetype_manual(values = c("45°: no smoothing" = "dashed")) +
  coord_cartesian(xlim = c(-3, 4), ylim = c(-2, 3)) +
  labs(title = "Predictable income still moves consumption",
       subtitle = sprintf("US quarterly growth, 1960–2019  ·  Campbell–Mankiw  λ(IV) = %.2f", lam_iv),
       x = "Disposable income growth, Δy (%)",
       y = "Consumption growth, Δc (%)",
       colour = NULL, linetype = NULL,
       caption = "Source: BEA via FRED. Pure PIH predicts λ = 0.") +
  theme_econs501() +
  theme(legend.box = "vertical", legend.spacing.y = unit(0, "pt"))

save_fig(p, "fig_s2_cm_scatter", w = 6.4, h = 3.9)
message("Section 2 consumption done.")
