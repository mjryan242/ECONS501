# A simple RBC model: impulse responses to a technology shock
# install.packages("nleqslv")  # Run once if needed
library(nleqslv)

# 1. Parameters
alpha <- 0.33
delta <- 0.025
rho   <- 0.01
eta   <- 2
xi    <- 0.90
shock <- 0.01
H     <- 100

# 2. Steady state (B = 1)
Lbar <- 1/3
ellbar <- 1 - Lbar
Kbar <- (alpha / (rho + delta))^(1 / (1 - alpha)) * Lbar
Ybar <- Kbar^alpha * Lbar^(1 - alpha)
Ibar <- delta * Kbar
Cbar <- Ybar - Ibar
wbar <- (1 - alpha) * Ybar / Lbar
theta <- wbar * ellbar^eta / Cbar

# 3. Technology shock (RBC11, expressed around B = 1)
B <- 1 + shock * xi^(0:(H - 1))

# 4. Calculate all variables from candidate labour and capital paths
paths <- function(x) {
  L <- Lbar + x[1:H]
  K <- Kbar * c(1, 1 + x[(H + 1):(2 * H - 1)], 1)
  Ktoday <- K[1:H]
  Knext  <- K[2:(H + 1)]

  ell <- 1 - L                                     # RBC3
  Y <- B * Ktoday^alpha * L^(1 - alpha)             # RBC4
  w <- (1 - alpha) * Y / L                          # RBC7, RBC9
  r <- alpha * Y / Ktoday - delta                   # RBC8, RBC10 (net)
  I <- Knext - (1 - delta) * Ktoday                 # RBC5
  C <- w * ell^eta / theta                          # Intratemporal FOC

  list(B = B, Y = Y, C = C, I = I, L = L,
       ell = ell, K = Ktoday, w = w, r = r)
}

# 5. Equilibrium conditions: each residual must equal zero
# RBC2 (leisure Euler) is implied by RBC1 and the intratemporal FOC.
equations <- function(x) {
  p <- paths(x)
  goods <- (p$Y - p$C - p$I) / Ybar                 # RBC6
  euler <- (p$C[-1] - p$C[-H] *
              (1 + p$r[-1]) / (1 + rho)) / Cbar   # RBC1 (timing adjusted)
  c(goods, euler)
}

# Solve jointly, starting from the steady-state paths
sol <- nleqslv(rep(0, 2 * H - 1), equations, method = "Newton")
stopifnot(max(abs(equations(sol$x))) < 1e-7)
p <- paths(sol$x)

# 6. Impulse responses: percentage deviations from steady state
irf <- data.frame(
  Technology  = 100 * (p$B - 1),
  Output      = 100 * (p$Y / Ybar - 1),
  Consumption = 100 * (p$C / Cbar - 1),
  Investment  = 100 * (p$I / Ibar - 1),
  Labour      = 100 * (p$L / Lbar - 1),
  Leisure     = 100 * (p$ell / ellbar - 1),
  Capital     = 100 * (p$K / Kbar - 1),
  Wage        = 100 * (p$w / wbar - 1),
  Interest    = 100 * (p$r - rho)                 # Percentage points
)

# 7. Plot the first 40 quarters (solve over 100 quarters)
show <- 1:40
par(mfrow = c(3, 3), mar = c(3, 3.5, 2, 1))
for (v in names(irf)) {
  plot(show - 1, irf[show, v], type = "l", lwd = 2,
       col = "steelblue", main = v, xlab = "Quarter",
       ylab = if (v == "Interest") "pp" else "% from steady state")
  abline(h = 0, lty = 2, col = "grey60")
}
par(mfrow = c(1, 1))
