# ===================================================================
#  ECONS501 Topic 1 — Uncertainty and investment (New Zealand)
#  Local-projection (Jordà 2005) impulse response of private
#  investment to a one-standard-deviation economic-policy-uncertainty
#  (EPU) shock.
#
#  Identification (recursive, uncertainty ordered first):
#    - uncertainty enters CONTEMPORANEOUSLY;
#    - investment and unemployment enter only with lags.
#    Rationale (Bloom 2009): policy-uncertainty news is predetermined
#    within the quarter relative to real activity.
#
#  Specification, for each horizon h = 0,...,H:
#    inv_{t+h} = a_h + b_h * u_t
#                + sum_{l=1}^{4} ( g_l u_{t-l} + d_l inv_{t-l} + p_l n_{t-l} )
#                + e_{t+h}
#    inv = 100*log(real private GFCF)   -> responses read in %
#    u   = log(EPU-NEWS)                -> one-SD shock = sd(u)
#    n   = unemployment rate (%)
#  IRF_h = b_h * sd(u);  HAC (Newey-West, lag h+1) standard errors.
#
#  Data (topic1/uncertainty/raw/):
#    SNE442401  GFCF, private, chain volume, SA (quarterly)        -> investment
#    HLF481901  Unemployment rate, 15-64 (quarterly)               -> unemployment
#    New_Zealand_EPU_Data.xlsx  EPU-NEWS, monthly (BBD news-based) -> uncertainty
#
#  Outputs (topic1/uncertainty/figures/):
#    fig_lp_investment_uncertainty_nz.pdf / .png   IRF with 68%/90% bands
#    tab_lp_investment_uncertainty_nz.tex          IRF at selected horizons
# ===================================================================

suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(ggplot2); library(sandwich)
})

HERE    <- "C:/Users/mryan/OneDrive - The University of Waikato/Desktop/ECONS501/topic1/uncertainty"
RAW     <- file.path(HERE, "raw")
DIR_FIG <- file.path(HERE, "figures"); dir.create(DIR_FIG, showWarnings = FALSE)
H       <- 16L            # horizon (quarters)
P       <- 4L             # lags

# ---- Parse a Stats NZ Infoshare HTML ("xls") table (one value/period) ----
read_infoshare <- function(pattern, value_name) {
  path  <- list.files(RAW, pattern = pattern, full.names = TRUE)[1]
  raw   <- paste(readLines(path, warn = FALSE), collapse = "\n")
  cells <- trimws(gsub("&nbsp;", " ", unlist(strsplit(gsub("<[^>]*>", "\n", raw), "\n"))))
  cells <- cells[nzchar(cells)]
  idx   <- which(grepl("^[0-9]{4}Q[1-4]$", cells))
  num   <- function(x) suppressWarnings(as.numeric(gsub("[^0-9.-]", "", x)))
  yr <- as.integer(substr(cells[idx], 1, 4)); q <- as.integer(substr(cells[idx], 6, 6))
  data.frame(date = as.Date(sprintf("%d-%02d-01", yr, q * 3L - 2L)),
             value = num(cells[idx + 1L]))[order(yr * 4 + q), ] |>
    setNames(c("date", value_name))
}

inv_raw <- read_infoshare("^SNE442401", "gfcf")       # real private investment
une_raw <- read_infoshare("^HLF481901", "unemp")      # unemployment rate, %

# ---- EPU: monthly -> quarterly average (complete quarters only) ----
epu_m <- read_excel(list.files(RAW, "EPU", full.names = TRUE)[1], sheet = 1) |>
  transmute(year = as.integer(YEAR), month = as.integer(MONTH),
            epu = as.numeric(`EPU-NEWS`)) |>
  filter(!is.na(year), !is.na(epu))
epu_q <- epu_m |>
  mutate(q = (month + 2L) %/% 3L) |>
  group_by(year, q) |>
  summarise(epu = mean(epu), n = dplyr::n(), .groups = "drop") |>
  filter(n == 3L) |>                                   # drop partial quarters
  transmute(date = as.Date(sprintf("%d-%02d-01", year, q * 3L - 2L)), epu)

# ---- Assemble on a contiguous quarterly spine ----
rng   <- range(c(inv_raw$date, une_raw$date, epu_q$date))
spine <- data.frame(date = seq(rng[1], rng[2], by = "3 months"))
D <- spine |>
  left_join(inv_raw, "date") |>
  left_join(une_raw, "date") |>
  left_join(epu_q,   "date") |>
  arrange(date) |>
  mutate(u   = log(epu),              # uncertainty (log EPU)
         inv = 100 * log(gfcf),       # investment, 100*log  -> % responses
         n   = unemp)                 # unemployment rate, %

# estimation window = where all three overlap
est <- D |> filter(!is.na(u), !is.na(inv), !is.na(n))
sd_u <- sd(est$u)
qlab <- function(dt) paste0(format(dt, "%Y"), "Q", (as.integer(format(dt, "%m")) + 2) %/% 3)
message(sprintf("Overlap sample: %s..%s  (%d quarters);  sd(log EPU) = %.3f",
                qlab(min(est$date)), qlab(max(est$date)), nrow(est), sd_u))

# ---- Build regressor matrix: contemporaneous u + 4 lags of (u, inv, n) ----
L <- function(x, k) c(rep(NA, k), head(x, -k))
X <- D |>
  transmute(date, u, inv, n,
            u_1 = L(u,1),   u_2 = L(u,2),   u_3 = L(u,3),   u_4 = L(u,4),
            i_1 = L(inv,1), i_2 = L(inv,2), i_3 = L(inv,3), i_4 = L(inv,4),
            n_1 = L(n,1),   n_2 = L(n,2),   n_3 = L(n,3),   n_4 = L(n,4))
ctrl <- c("u_1","u_2","u_3","u_4","i_1","i_2","i_3","i_4","n_1","n_2","n_3","n_4")
rhs  <- paste(c("u", ctrl), collapse = " + ")

# ---- Local projections ----
irf <- data.frame(h = 0:H, beta = NA_real_, se = NA_real_, Nobs = NA_integer_)
for (h in 0:H) {
  df <- X
  df$dep <- dplyr::lead(X$inv, h)              # inv_{t+h}
  df <- df[stats::complete.cases(df[, c("dep", "u", ctrl)]), ]
  fit <- lm(stats::reformulate(c("u", ctrl), "dep"), data = df)
  V   <- sandwich::NeweyWest(fit, lag = h + 1L, prewhite = FALSE, adjust = TRUE)
  irf$beta[h + 1] <- coef(fit)[["u"]]
  irf$se[h + 1]   <- sqrt(V["u", "u"])
  irf$Nobs[h + 1] <- nrow(df)
}
# scale to a one-SD uncertainty shock; bands at 68% and 90%
irf <- irf |>
  mutate(resp = beta * sd_u, band = se * sd_u,
         lo68 = resp - band,        hi68 = resp + band,
         lo90 = resp - 1.645 * band, hi90 = resp + 1.645 * band)

pk <- irf[which.min(irf$resp), ]
message(sprintf("Investment response to a 1-SD EPU shock: trough %.2f%% at h=%d (SE %.2f)",
                pk$resp, pk$h, pk$band))
message(sprintf("Impact (h=0) = %.2f%%;  horizon-8 = %.2f%%", irf$resp[1], irf$resp[9]))

# ---- Figure ----
p <- ggplot(irf, aes(h, resp)) +
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.9) +
  geom_ribbon(aes(ymin = lo90, ymax = hi90), fill = "#0C6E5C", alpha = 0.12) +
  geom_ribbon(aes(ymin = lo68, ymax = hi68), fill = "#0C6E5C", alpha = 0.22) +
  geom_line(colour = "#0C6E5C", linewidth = 1) +
  geom_point(colour = "#0C6E5C", size = 1.2) +
  scale_x_continuous(breaks = seq(0, H, 4)) +
  labs(title = "Private investment falls after an uncertainty shock (New Zealand)",
       subtitle = sprintf("Local projection, response to a one-SD EPU-news shock  ·  %s–%s, N=%d",
                          format(min(est$date), "%Y"), format(max(est$date), "%Y"), nrow(est)),
       x = "Quarters after the shock",
       y = "Investment response (%)",
       caption = paste0("Jordà (2005) local projections: 4 lags of uncertainty, investment, unemployment; ",
                        "uncertainty ordered first (contemporaneous).\nShaded 68% / 90% Newey-West bands. ",
                        "EPU: Ali et al. (2022, news-based). Source: Stats NZ Infoshare.")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#E3E8E6", linewidth = 0.3),
        plot.title = element_text(face = "bold", colour = "#1A2B2B"),
        plot.caption = element_text(colour = "#5B6B6B", hjust = 0, size = 7))

ggsave(file.path(DIR_FIG, "fig_lp_investment_uncertainty_nz.pdf"), p,
       width = 6.6, height = 4.0, device = cairo_pdf)
ggsave(file.path(DIR_FIG, "fig_lp_investment_uncertainty_nz.png"), p,
       width = 6.6, height = 4.0, dpi = 160)

# ---- Results table (selected horizons) ----
sel <- irf[irf$h %in% c(0, 1, 2, 4, 8, 12, 16), ]
star <- function(b, s) { t <- abs(b/s); if (t>2.58) "^{***}" else if (t>1.96) "^{**}" else if (t>1.645) "^{*}" else "" }
tab <- c("\\begin{tabular}{lccc}", "\\toprule",
         "Horizon $h$ (qtrs) & Response (\\%) & Newey--West SE & $N$ \\\\", "\\midrule",
         apply(sel, 1, function(r)
           sprintf("%d & $%.2f%s$ & $(%.2f)$ & %d \\\\",
                   r["h"], r["resp"], star(r["resp"], r["band"]), r["band"], r["Nobs"])),
         "\\bottomrule", "\\end{tabular}")
writeLines(tab, file.path(DIR_FIG, "tab_lp_investment_uncertainty_nz.tex"))

# ---- Console IRF ----
message("\nhorizon  response%   SE    [90% band]")
invisible(apply(irf, 1, function(r)
  message(sprintf("  %2d     %7.2f  %5.2f   [%6.2f, %6.2f]",
                  r["h"], r["resp"], r["band"], r["lo90"], r["hi90"]))))
message("\nDone: ", file.path(DIR_FIG, "fig_lp_investment_uncertainty_nz.pdf"))
