# ===================================================================
#  ECONS501 Topic 1, Section 3 — Simulating the 3-equation model
#  IS  :  x_t   = -a (r_{t-1} - r_s)          (output gap, policy lag)
#  PC  :  pi_t  =  pi_{t-1} + alpha * x_t      (inherited from Blanchard)
#  MR  :  x_t   = -alpha*beta (pi_t - piT)     (CB best response)
#  Combining MR & PC gives the law of motion for inflation:
#     pi_t - piT = (pi_{t-1} - piT) / (1 + alpha^2 beta).
#  Outputs:
#    figures/fig_s3_irf.pdf          — IRFs to a cost-push shock
#    figures/fig_s3_adjustment.pdf   — (x, pi) plane: MR, PC lines, path
# ===================================================================

source("00-setup.R")

# ---- Calibration (teaching values) ------------------------------
a     <- 0.5    # IS interest sensitivity
alpha <- 1.0    # Phillips-curve slope
beta  <- 1.0    # CB weight on inflation vs output
r_s   <- 2.0    # stabilising real rate
piT   <- 2.0    # inflation target
rho   <- 1 / (1 + alpha^2 * beta)   # inflation convergence factor

# ---- Simulate adjustment to a cost-push (inflation) shock -------
simulate_infl_shock <- function(S = 2, H = 8) {
  pi <- numeric(H + 1); x <- numeric(H + 1)
  pi[1] <- piT + S          # t = 0: inflation jumps; output predetermined
  x[1]  <- 0
  for (t in 2:(H + 1)) {
    pi[t] <- piT + (pi[t - 1] - piT) * rho
    x[t]  <- -alpha * beta * (pi[t] - piT)
  }
  # real rate set in period t implements the gap in t+1 via the IS lag
  r <- r_s - c(x[-1], 0) / a
  tibble(t = 0:H, pi = pi, x = x, r = r)
}

sim <- simulate_infl_shock(S = 2, H = 8)
write_csv(sim, file.path(DIR_PROC, "s3_sim_inflation_shock.csv"))
message("peak output-gap cost: ", sprintf("%.2f", min(sim$x)),
        " pp;  rate peak: ", sprintf("%.2f", max(sim$r)), "%")

# ===================================================================
#  Figure 1: impulse responses (3 panels)
# ===================================================================
irf <- sim |>
  transmute(t,
            `Inflation, π`      = pi,
            `Output gap, x`          = x,
            `Real rate, r`           = r) |>
  pivot_longer(-t, names_to = "var", values_to = "value") |>
  mutate(var = factor(var, levels = c("Inflation, π", "Output gap, x", "Real rate, r")))

hlines <- tibble(var = factor(c("Inflation, π", "Output gap, x", "Real rate, r"),
                              levels = levels(irf$var)),
                 y = c(piT, 0, r_s))

p_irf <- ggplot(irf, aes(t, value)) +
  geom_hline(data = hlines, aes(yintercept = y), linetype = "dashed",
             colour = oi[["grey"]], linewidth = 0.4) +
  geom_line(colour = wk_accent, linewidth = 0.9) +
  geom_point(colour = wk_accent, size = 1.6) +
  facet_wrap(~var, scales = "free_y") +
  scale_x_continuous(breaks = seq(0, 8, 2)) +
  labs(title = "The 3-equation model responds to a cost-push shock",
       subtitle = "A +2pp inflation shock at t = 0; dashed lines mark targets (π = 2, x = 0, r = r_s)",
       x = "Quarters after shock", y = NULL,
       caption = sprintf("Simulation: a = %.2f, α = %.1f, β = %.1f. The CB engineers a recession to walk inflation back to target.", a, alpha, beta)) +
  theme_econs501() +
  theme(panel.grid.major.x = element_blank(),
        strip.text = element_text(face = "bold", colour = "#1A2B2B"))

save_fig(p_irf, "fig_s3_irf", w = 7.2, h = 2.9)

# ===================================================================
#  Figure 2: adjustment in the (output gap, inflation) plane
# ===================================================================
xr <- seq(-2.4, 0.6, length.out = 50)
mr_line <- tibble(x = xr, pi = piT - xr / (alpha * beta))          # MR: pi = piT - x/(alpha*beta)
pc_df <- lapply(0:2, function(k) {                                 # PC_t: pi = pi_{t-1} + alpha*x
  tibble(x = xr, pi = sim$pi[k + 1] + alpha * xr, lab = paste0("PC(π_{", k - 1, "})"))
}) |> bind_rows()

path <- sim |> mutate(lab = LETTERS[1:nrow(sim)])

p_adj <- ggplot() +
  geom_hline(yintercept = piT, colour = "#D4DAD8", linewidth = 0.3) +
  geom_vline(xintercept = 0,  colour = "#D4DAD8", linewidth = 0.3) +
  geom_line(data = pc_df, aes(x, pi, group = lab), colour = oi[["sky"]],
            linewidth = 0.5, linetype = "22") +
  geom_line(data = mr_line, aes(x, pi), colour = oi[["vermillion"]], linewidth = 1) +
  geom_path(data = path, aes(x, pi), colour = wk_accent, linewidth = 0.7,
            arrow = arrow(length = unit(5, "pt"), type = "closed")) +
  geom_point(data = path, aes(x, pi), colour = wk_accent, size = 2) +
  annotate("text", x = 0.12, y = piT - 0.12, label = "Z: bliss\n(0, π=2)",
           hjust = 0, vjust = 1, size = 3, colour = "#1A2B2B") +
  annotate("text", x = sim$x[1] + 0.06, y = sim$pi[1], label = "A (shock)",
           hjust = 0, size = 3, colour = "#1A2B2B") +
  annotate("text", x = -2.25, y = piT - 2.25 / (alpha * beta) + 0.18, label = "MR",
           colour = oi[["vermillion"]], size = 3.4, fontface = "bold", hjust = 0) +
  coord_cartesian(xlim = c(-2.4, 0.9), ylim = c(1.6, 4.3)) +
  labs(title = "Adjustment back to target: IS–PC–MR",
       subtitle = "The CB rides the economy down the MR line; each period a lower PC applies",
       x = "Output gap, x = y − y_e", y = "Inflation, π (%)",
       caption = "Dashed: Phillips curves; red: monetary rule; teal: path A→Z.") +
  theme_econs501()

save_fig(p_adj, "fig_s3_adjustment", w = 6.4, h = 4.0)
message("Section 3 simulation done.")
