# ===================================================================
#  ECONS501 Topic 1 — Does uncertainty blunt monetary pass-through?
#  State-dependent local projections (Auerbach-Gorodnichenko style):
#  the response of private investment to an OCR (monetary-policy) shock,
#  estimated separately for HIGH- and LOW-uncertainty quarters.
#
#  Regime split: D_t = 1{ uncertainty_t > median }.
#  For each horizon h = 0,...,H:
#    inv_{t+h} = a_h + theta_h D_t
#                + bL_h [ m_t (1-D_t) ] + bH_h [ m_t D_t ]   <- pass-through by regime
#                + g_h u_t
#                + sum_{l=1}^{4} lags( m, u, inv, n )          <- common controls
#                + e_{t+h}
#    m   = Delta OCR (pp, quarterly change)   tightening = +
#    inv = 100*log(real private GFCF)         -> responses in %
#    u   = log(EPU-NEWS);  n = unemployment rate (%)
#  Recursive identification: uncertainty and policy dated t, real
#  activity (inv, n) only lagged.  HAC (Newey-West, lag h+1) SEs.
#
#  bL_h, bH_h are the % response of investment to a +1pp OCR tightening
#  in low- / high-uncertainty regimes.  Weaker pass-through under high
#  uncertainty  <=>  bH_h attenuated (closer to zero) relative to bL_h.
#
#  Data (topic1/uncertainty/raw/):
#    SNE442401  GFCF private, chain vol, SA            -> investment
#    HLF481901  Unemployment rate 15-64                -> unemployment
#    New_Zealand_EPU_Data.xlsx  EPU-NEWS monthly (BBD) -> uncertainty
#    Daily wholesale interest rates (% pa) - B2.csv    -> OCR (RBNZ)
#
#  Outputs (topic1/uncertainty/figures/):
#    fig_lp_mp_passthrough_uncertainty_nz.pdf / .png
#    tab_lp_mp_passthrough_uncertainty_nz.tex
# ===================================================================

suppressPackageStartupMessages({
  library(readxl); library(dplyr); library(ggplot2); library(sandwich)
})

HERE    <- "C:/Users/mryan/OneDrive - The University of Waikato/Desktop/ECONS501/topic1/uncertainty"
RAW     <- file.path(HERE, "raw")
DIR_FIG <- file.path(HERE, "figures"); dir.create(DIR_FIG, showWarnings = FALSE)
H       <- 16L

# ---- Stats NZ Infoshare HTML ("xls") parser (one value/period) ----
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

inv_raw <- read_infoshare("^SNE442401", "gfcf")
une_raw <- read_infoshare("^HLF481901", "unemp")

# ---- EPU monthly -> quarterly average (complete quarters) ----
epu_q <- read_excel(list.files(RAW, "EPU", full.names = TRUE)[1], sheet = 1) |>
  transmute(year = as.integer(YEAR), month = as.integer(MONTH), epu = as.numeric(`EPU-NEWS`)) |>
  filter(!is.na(year), !is.na(epu)) |>
  mutate(q = (month + 2L) %/% 3L) |>
  group_by(year, q) |>
  summarise(epu = mean(epu), nmo = dplyr::n(), .groups = "drop") |>
  filter(nmo == 3L) |>
  transmute(date = as.Date(sprintf("%d-%02d-01", year, q * 3L - 2L)), epu)

# ---- OCR daily -> end-of-quarter level, then quarterly change ----
ocr_raw <- read.csv(file.path(RAW, "Daily wholesale interest rates (% pa) - B2.csv"),
                    check.names = FALSE, fileEncoding = "UTF-8-BOM")
names(ocr_raw)[1:2] <- c("d", "ocr")
ocr_q <- ocr_raw |>
  mutate(d = as.Date(d, "%d-%m-%Y"),
         year = as.integer(format(d, "%Y")),
         q = (as.integer(format(d, "%m")) + 2L) %/% 3L) |>
  filter(!is.na(d), !is.na(ocr)) |>
  group_by(year, q) |>
  slice_max(d, n = 1, with_ties = FALSE) |>     # end-of-quarter OCR level
  ungroup() |>
  transmute(date = as.Date(sprintf("%d-%02d-01", year, q * 3L - 2L)), ocr)

# ---- Assemble on a contiguous quarterly spine ----
rng   <- range(c(inv_raw$date, une_raw$date, epu_q$date, ocr_q$date))
spine <- data.frame(date = seq(rng[1], rng[2], by = "3 months"))
D <- spine |>
  left_join(inv_raw, "date") |> left_join(une_raw, "date") |>
  left_join(epu_q, "date")   |> left_join(ocr_q, "date") |>
  arrange(date) |>
  mutate(u    = log(epu),
         inv  = 100 * log(gfcf),
         dinv = 100 * (log(gfcf) - dplyr::lag(log(gfcf))),   # investment growth, %
         n    = unemp,
         m    = ocr - dplyr::lag(ocr))            # Delta OCR (pp), tightening +

L <- function(x, k) c(rep(NA, k), head(x, -k))

# ---- Identify a monetary-policy shock: residual of an OCR reaction fn ----
# Project Delta OCR on CURRENT and lagged activity, so the shock is orthogonal
# to within-quarter conditions. This removes the reverse causality (RBNZ raising
# rates in booms) that otherwise produces a positive, price-puzzle response.
RF <- D |>
  transmute(m, n, u, dinv,
            m1=L(m,1), m2=L(m,2), m3=L(m,3), m4=L(m,4),
            d1=L(dinv,1), d2=L(dinv,2), d3=L(dinv,3), d4=L(dinv,4),
            n1=L(n,1), n2=L(n,2), n3=L(n,3), n4=L(n,4),
            u1=L(u,1), u2=L(u,2), u3=L(u,3), u4=L(u,4))
rf_fit   <- lm(m ~ ., data = RF, na.action = na.exclude)
D$mshock <- as.numeric(residuals(rf_fit))         # NA-aligned to D rows
message(sprintf("OCR reaction-function R^2 = %.2f  (shock = residual, in pp)",
                summary(rf_fit)$r.squared))

est <- D |> filter(!is.na(u), !is.na(inv), !is.na(n), !is.na(mshock))
umed <- median(est$u)
qlab <- function(dt) paste0(format(dt, "%Y"), "Q", (as.integer(format(dt, "%m")) + 2) %/% 3)
message(sprintf("Overlap: %s..%s (%d qtrs). Median log EPU = %.3f (EPU=%.0f). High-unc quarters: %d/%d",
                qlab(min(est$date)), qlab(max(est$date)), nrow(est),
                umed, exp(umed), sum(est$u > umed), nrow(est)))

# ---- Regressors: regime dummy, regime-split MP shock, controls ----
X <- D |>
  mutate(Dhi = as.integer(u > umed),
         mL  = mshock * (1 - Dhi), mH = mshock * Dhi) |>
  transmute(date, inv, Dhi, mL, mH, u,
            m_1 = L(mshock,1), m_2 = L(mshock,2), m_3 = L(mshock,3), m_4 = L(mshock,4),
            u_1 = L(u,1), u_2 = L(u,2), u_3 = L(u,3), u_4 = L(u,4),
            i_1 = L(inv,1), i_2 = L(inv,2), i_3 = L(inv,3), i_4 = L(inv,4),
            n_1 = L(n,1), n_2 = L(n,2), n_3 = L(n,3), n_4 = L(n,4))
rhs <- c("Dhi","mL","mH","u",
         "m_1","m_2","m_3","m_4","u_1","u_2","u_3","u_4",
         "i_1","i_2","i_3","i_4","n_1","n_2","n_3","n_4")

# ---- State-dependent local projections ----
res <- data.frame(h = 0:H, bL = NA, seL = NA, bH = NA, seH = NA, diff = NA, se_diff = NA, N = NA)
for (h in 0:H) {
  df <- X; df$dep <- dplyr::lead(X$inv, h)
  df <- df[stats::complete.cases(df[, c("dep", rhs)]), ]
  fit <- lm(stats::reformulate(rhs, "dep"), data = df)
  V   <- sandwich::NeweyWest(fit, lag = h + 1L, prewhite = FALSE, adjust = TRUE)
  bL <- coef(fit)[["mL"]]; bH <- coef(fit)[["mH"]]
  res[h+1, c("bL","seL")] <- c(bL, sqrt(V["mL","mL"]))
  res[h+1, c("bH","seH")] <- c(bH, sqrt(V["mH","mH"]))
  res$diff[h+1]    <- bL - bH
  res$se_diff[h+1] <- sqrt(V["mL","mL"] + V["mH","mH"] - 2*V["mL","mH"])
  res$N[h+1]       <- nrow(df)
}
z <- 1.645
mk <- function(b, se) data.frame(resp = b, lo68 = b-se, hi68 = b+se, lo90 = b-z*se, hi90 = b+z*se)
lo <- cbind(h = 0:H, regime = "Low uncertainty (EPU < median)",  mk(res$bL, res$seL))
hi <- cbind(h = 0:H, regime = "High uncertainty (EPU > median)", mk(res$bH, res$seH))
irf <- rbind(lo, hi)

message(sprintf("\nImpact (h=0):  low = %+.2f%%  high = %+.2f%%", res$bL[1], res$bH[1]))
tr <- function(b) { i <- which.min(b); sprintf("%+.2f%% at h=%d", b[i], i-1) }
message(sprintf("Trough:        low = %s ;  high = %s", tr(res$bL), tr(res$bH)))
sig <- res$h[abs(res$diff/res$se_diff) > 1.645]
message(sprintf("Regime diff (low-high) |t|>1.645 at horizons: %s",
                if (length(sig)) paste(sig, collapse = ", ") else "none"))

# ---- Figure: two IRFs ----
cols <- c("Low uncertainty (EPU < median)" = "#0072B2",
          "High uncertainty (EPU > median)" = "#D55E00")
p <- ggplot(irf, aes(h, resp, colour = regime, fill = regime)) +
  geom_hline(yintercept = 0, colour = "black", linewidth = 0.9) +
  geom_ribbon(aes(ymin = lo90, ymax = hi90), colour = NA, alpha = 0.10) +
  geom_ribbon(aes(ymin = lo68, ymax = hi68), colour = NA, alpha = 0.20) +
  geom_line(linewidth = 1) + geom_point(size = 1.1) +
  scale_colour_manual(values = cols) + scale_fill_manual(values = cols) +
  scale_x_continuous(breaks = seq(0, H, 4)) +
  labs(title = "Monetary pass-through to investment, by uncertainty regime (New Zealand)",
       subtitle = sprintf("Response of private investment to a +1pp OCR tightening shock  ·  %s-%s, N=%d",
                          format(min(est$date), "%Y"), format(max(est$date), "%Y"), nrow(est)),
       x = "Quarters after the shock", y = "Investment response (%)",
       colour = NULL, fill = NULL,
       caption = paste0("State-dependent local projections (Jorda 2005): quarters split at the median of log EPU. ",
                        "Shock = residual of an OCR reaction function;\n4 lags of shock, uncertainty, investment, unemployment. ",
                        "Shaded 68% / 90% Newey-West bands. OCR: RBNZ (B2). EPU: Ali et al. (2022). Source: Stats NZ.")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "#E3E8E6", linewidth = 0.3),
        plot.title = element_text(face = "bold", colour = "#1A2B2B"),
        plot.caption = element_text(colour = "#5B6B6B", hjust = 0, size = 7),
        legend.position = "bottom")

ggsave(file.path(DIR_FIG, "fig_lp_mp_passthrough_uncertainty_nz.pdf"), p, width = 6.8, height = 4.2, device = cairo_pdf)
ggsave(file.path(DIR_FIG, "fig_lp_mp_passthrough_uncertainty_nz.png"), p, width = 6.8, height = 4.2, dpi = 160)

# ---- Table (selected horizons) ----
sel <- res[res$h %in% c(0,2,4,8,12,16), ]
st  <- function(b,s){t<-abs(b/s); if(t>2.58)"^{***}" else if(t>1.96)"^{**}" else if(t>1.645)"^{*}" else ""}
tab <- c("\\begin{tabular}{lcccc}", "\\toprule",
         "$h$ & Low unc.\\ & High unc.\\ & Low$-$High & $N$ \\\\", "\\midrule",
         apply(sel, 1, function(r) sprintf("%d & $%.2f%s$ & $%.2f%s$ & $%.2f%s$ & %d \\\\",
                r["h"], r["bL"], st(r["bL"],r["seL"]), r["bH"], st(r["bH"],r["seH"]),
                r["diff"], st(r["diff"],r["se_diff"]), r["N"])),
         "\\midrule", "\\multicolumn{5}{l}{\\footnotesize Response of investment (\\%) to a $+1$pp OCR tightening. Newey--West SEs.} \\\\",
         "\\bottomrule", "\\end{tabular}")
writeLines(tab, file.path(DIR_FIG, "tab_lp_mp_passthrough_uncertainty_nz.tex"))

message("\nhoriz   low%     high%    (low-high)")
invisible(apply(res, 1, function(r) message(sprintf(
  "  %2d   %+6.2f   %+6.2f    %+6.2f", r["h"], r["bL"], r["bH"], r["diff"]))))
message("\nDone: ", file.path(DIR_FIG, "fig_lp_mp_passthrough_uncertainty_nz.pdf"))
