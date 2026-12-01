# ===================================================================
#  ECONS501 Topic 1, Section 2 — Campbell-Mankiw excess sensitivity (NZ)
#  New Zealand version of the US test in s2-consumption-euler.R.
#
#  Data (Stats NZ Infoshare, "Excel"/HTML exports in
#        data/excess_sensitivity/):
#    SNE437501  Household FCE by type, chain volume, ACTUAL (NSA):
#               Non-durable goods + Services  ->  consumption C
#               (the standard Campbell-Mankiw consumption measure)
#    SNE449801  National disposable income, gross, chain volume, SA -> Y
#    DPE403901  Estimated resident population, total (for per-capita)
#
#  Consumption is NSA and income is SA, so C is seasonally adjusted
#  (STL) before taking quarter-on-quarter log changes.
#
#  Outputs:
#    figures/fig_s2_cm_scatter_nz.pdf   dc vs dy with OLS & IV fits
#    figures/tab_s2_cm_nz.tex           results table (\input-able)
# ===================================================================

source("00-setup.R")
suppressPackageStartupMessages({ library(sandwich); library(lmtest) })

DATA_DIR <- file.path("data", "excess_sensitivity")

# ---- Parse a Stats NZ Infoshare HTML ("xls") table --------------
# Each period token (e.g. "1994Q3") is followed by `k` numeric cells.
read_infoshare <- function(pattern, value_names) {
  path <- list.files(DATA_DIR, pattern = pattern, full.names = TRUE)[1]
  if (is.na(path)) stop("No file matching ", pattern, " in ", DATA_DIR)
  raw   <- paste(readLines(path, warn = FALSE), collapse = "\n")
  cells <- trimws(gsub("&nbsp;", " ", unlist(strsplit(gsub("<[^>]*>", "\n", raw), "\n"))))
  cells <- cells[nzchar(cells)]
  idx   <- which(grepl("^[0-9]{4}Q[1-4]$", cells))
  if (!length(idx)) stop("No period cells found in ", basename(path))
  num <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", x)))
  out <- data.frame(period = cells[idx], stringsAsFactors = FALSE)
  for (j in seq_along(value_names)) out[[value_names[j]]] <- num(cells[idx + j])
  # period -> quarter-end date
  yr <- as.integer(substr(out$period, 1, 4)); q <- as.integer(substr(out$period, 6, 6))
  out$date <- as.Date(sprintf("%d-%02d-01", yr, q * 3L - 2L))  # first month of quarter
  out[order(out$date), ]
}

cons_raw <- read_infoshare("^SNE437501", c("ndg", "services"))
inc_raw  <- read_infoshare("^SNE449801", c("ydisp"))
pop_raw  <- read_infoshare("^DPE403901", c("pop"))

# consumption = non-durable goods + services (chain volume, NSA)
cons_raw$C <- cons_raw$ndg + cons_raw$services

message(sprintf("Parsed: consumption %d obs (%s..%s), income %d obs, population %d obs",
                nrow(cons_raw), min(cons_raw$period), max(cons_raw$period),
                nrow(inc_raw), nrow(pop_raw)))
stopifnot(all(is.finite(cons_raw$C)), all(is.finite(inc_raw$ydisp)))

# ---- Seasonally adjust NSA consumption (STL on log level) -------
c_ts  <- ts(log(cons_raw$C),
            start = c(as.integer(substr(min(cons_raw$period), 1, 4)),
                      as.integer(substr(min(cons_raw$period), 6, 6))),
            frequency = 4)
c_sa  <- as.numeric(log(cons_raw$C) - stl(c_ts, s.window = "periodic")$time.series[, "seasonal"])
cons  <- data.frame(date = cons_raw$date, logC_sa = c_sa)

# ---- Assemble growth rates (q-o-q, %) ---------------------------
d <- cons |>
  dplyr::full_join(data.frame(date = inc_raw$date, logY = log(inc_raw$ydisp)), by = "date") |>
  dplyr::full_join(data.frame(date = pop_raw$date, pop = pop_raw$pop), by = "date") |>
  dplyr::arrange(date) |>
  dplyr::mutate(dc = 100 * (logC_sa - dplyr::lag(logC_sa)),
                dy = 100 * (logY   - dplyr::lag(logY)))

# ---- Campbell-Mankiw estimator (manual 2SLS + Newey-West) -------
nw_meat <- function(scores, L) {
  n <- nrow(scores); S <- crossprod(scores) / n
  if (L > 0) for (l in 1:L) {
    w <- 1 - l / (L + 1)
    G <- crossprod(scores[(l + 1):n, , drop = FALSE], scores[1:(n - l), , drop = FALSE]) / n
    S <- S + w * (G + t(G))
  }
  S
}
tsls_hac <- function(y, X, Z, L = 4) {
  ZtZi <- solve(crossprod(Z)); Xhat <- Z %*% (ZtZi %*% crossprod(Z, X))
  beta <- solve(crossprod(Xhat), crossprod(Xhat, y))
  u <- as.numeric(y - X %*% beta); n <- nrow(X)
  bread <- solve(crossprod(Xhat) / n); meat <- nw_meat(Xhat * u, L)
  se <- sqrt(diag(bread %*% meat %*% bread / n))
  list(beta = as.numeric(beta), se = se)
}

run_cm <- function(df) {
  reg <- df |>
    dplyr::transmute(date, dc, dy,
                     dc1 = dplyr::lag(dc, 1), dy1 = dplyr::lag(dy, 1), dy2 = dplyr::lag(dy, 2)) |>
    dplyr::filter(dplyr::if_all(c(dc, dy, dc1, dy1, dy2), ~ !is.na(.)))
  # OLS (biased upward under the PIH) with Newey-West SE
  ols   <- lm(dc ~ dy, data = reg)
  ctols <- coeftest(ols, vcov. = NeweyWest(ols, lag = 4, prewhite = FALSE))
  # IV: instrument income growth with its own lags (1-2). NZ income-growth
  # predictability sits at lag 1, so the textbook lag>=2 set is too weak here
  # (first-stage F < 1); lagged income growth gives a strong, stable first stage.
  iv    <- tsls_hac(reg$dc, cbind(1, reg$dy), cbind(1, reg$dy1, reg$dy2), L = 4)
  Fst   <- unname(summary(lm(dy ~ dy1 + dy2, data = reg))$fstatistic[1])  # instrument strength
  # Hall predictability (Euler) test: is dc forecastable from lagged info?
  fh    <- summary(lm(dc ~ dc1 + dy1, data = reg))$fstatistic
  list(reg = reg, N = nrow(reg),
       a_ols = coef(ols)[[1]], lam_ols = coef(ols)[["dy"]], se_ols = ctols["dy", "Std. Error"],
       a_iv = iv$beta[1], lam_iv = iv$beta[2], se_iv = iv$se[2], Fstage = Fst,
       pval = unname(pf(fh[1], fh[2], fh[3], lower.tail = FALSE)))
}

# Headline: full available sample (aggregate real C and Y)
m <- run_cm(d)

# Robustness: pre-COVID, and per-capita (population starts 1991)
m_precov <- run_cm(dplyr::filter(d, date <= as.Date("2019-12-31")))
dpc <- d |>
  dplyr::filter(!is.na(pop)) |>
  dplyr::mutate(dc = 100 * (log(exp(logC_sa) / pop) - dplyr::lag(log(exp(logC_sa) / pop))),
                dy = 100 * (log(exp(logY) / pop)    - dplyr::lag(log(exp(logY) / pop))))
m_pc <- run_cm(dpc)

qlab <- function(dt) paste0(format(dt, "%Y"), "Q", (as.integer(format(dt, "%m")) + 2) %/% 3)
samp <- paste0(qlab(min(m$reg$date)), "--", qlab(max(m$reg$date)))
message(sprintf("\nNZ Campbell-Mankiw  (%s, N=%d)", samp, m$N))
message(sprintf("  lambda  OLS = %.3f (%.3f)   IV = %.3f (%.3f)   first-stage F = %.1f   pure-PIH p = %.4f",
                m$lam_ols, m$se_ols, m$lam_iv, m$se_iv, m$Fstage, m$pval))
message(sprintf("  robustness  pre-2020 IV lambda = %.3f (%.3f), N=%d",
                m_precov$lam_iv, m_precov$se_iv, m_precov$N))
message(sprintf("  robustness  per-capita IV lambda = %.3f (%.3f), N=%d (from %s)",
                m_pc$lam_iv, m_pc$se_iv, m_pc$N, qlab(min(m_pc$reg$date))))

# ---- Results table (LaTeX fragment) -----------------------------
star <- function(b, se) { t <- abs(b/se); if (t > 2.58) "^{***}" else if (t > 1.96) "^{**}" else if (t > 1.64) "^{*}" else "" }
pv   <- if (m$pval < 0.001) "<0.001" else sprintf("%.3f", m$pval)
tab <- c(
  "\\begin{tabular}{lcc}", "\\toprule", " & OLS & IV \\\\", "\\midrule",
  sprintf("$\\lambda$: response to $\\Delta y$ & $%.2f%s$ & $%.2f%s$ \\\\",
          m$lam_ols, star(m$lam_ols, m$se_ols), m$lam_iv, star(m$lam_iv, m$se_iv)),
  sprintf("\\quad(Newey--West SE) & $(%.2f)$ & $(%.2f)$ \\\\", m$se_ols, m$se_iv),
  "\\midrule",
  sprintf("First-stage $F$ & \\multicolumn{2}{c}{$%.1f$} \\\\", m$Fstage),
  sprintf("Pure-PIH test, $p$ & \\multicolumn{2}{c}{$%s$} \\\\", pv),
  sprintf("Sample, $N$ & \\multicolumn{2}{c}{%s, %d} \\\\", samp, m$N),
  "\\bottomrule", "\\end{tabular}")
writeLines(tab, file.path(DIR_FIG, "tab_s2_cm_nz.tex"))
message("wrote ", file.path(DIR_FIG, "tab_s2_cm_nz.tex"))

# ---- Scatter: dc vs dy with OLS and IV fits ---------------------
p <- ggplot(m$reg, aes(dy, dc)) +
  geom_hline(yintercept = 0, colour = "#D4DAD8", linewidth = 0.3) +
  geom_vline(xintercept = 0, colour = "#D4DAD8", linewidth = 0.3) +
  geom_point(colour = oi[["grey"]], alpha = 0.45, size = 1.3) +
  geom_abline(aes(slope = 1, intercept = 0, linetype = "45°: no smoothing"),
              colour = "#B9C2C0", linewidth = 0.6) +
  geom_abline(aes(slope = m$lam_ols, intercept = m$a_ols, colour = "OLS"), linewidth = 1) +
  geom_abline(aes(slope = m$lam_iv,  intercept = m$a_iv,  colour = "IV (2SLS)"), linewidth = 1) +
  scale_colour_manual(values = c("OLS" = oi[["blue"]], "IV (2SLS)" = oi[["vermillion"]])) +
  scale_linetype_manual(values = c("45°: no smoothing" = "dashed")) +
  coord_cartesian(xlim = c(-4, 4), ylim = c(-3, 3)) +
  labs(title = "Predictable income still moves consumption (New Zealand)",
       subtitle = sprintf("NZ quarterly growth, %s  ·  Campbell–Mankiw  λ(IV) = %.2f", samp, m$lam_iv),
       x = "Disposable income growth, Δy (%)",
       y = "Consumption growth, Δc (%)",
       colour = NULL, linetype = NULL,
       caption = "Consumption = non-durables + services (STL-adjusted). IV instrument: lagged income growth. Source: Stats NZ Infoshare. Pure PIH predicts λ = 0.") +
  theme_econs501() +
  theme(legend.box = "vertical", legend.spacing.y = unit(0, "pt"))

save_fig(p, "fig_s2_cm_scatter_nz", w = 6.4, h = 3.9)
message("NZ Section 2 consumption done.")
