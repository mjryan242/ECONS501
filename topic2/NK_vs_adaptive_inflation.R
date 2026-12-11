# Carlin and Soskice: Chapter 3 versus Chapter 16
# Inflation following a temporary output gap
# All rates and gaps are in percentage points (log approximation).

# 1. Parameters
alpha <- 0.5
kappa <- alpha
psi <- 1
shock <- 1
D <- 4
H <- 20

# 2. Identical output gap in both models
# Surprise at t = 0; entire future path known thereafter.
time <- -1:H
ygap <- ifelse(time >= 0 & time < D, shock, 0)

# 3. Adaptive expectations: solve forwards
pi_AE <- alpha * cumsum(ygap)

# 4. New Keynesian: solve backwards
# Terminal inflation = 0; shock not anticipated before t = 0.
n <- length(time)
pi_NK <- rep(0, n)
for (i in (n - 1):2) {
  pi_NK[i] <- psi * pi_NK[i + 1] + kappa * ygap[i]
}

# 5. Plot the results
oldpar <- par(mfrow = c(2, 1), mar = c(4, 4, 2.5, 1))
plot(time, ygap, type = "s", lwd = 2, col = "black",
     xlab = "Quarter", ylab = "Output gap (%)",
     main = "Temporary output gap", ylim = range(0, ygap))
abline(h = 0, lty = 3, col = "grey60")

plot(time, pi_AE, type = "o", pch = 16, lwd = 2, col = "firebrick",
     ylim = range(0, pi_AE, pi_NK),
     xlab = "Quarter", ylab = "Inflation (pp from baseline)",
     main = "Inflation: Chapter 3 versus Chapter 16")
lines(time, pi_NK, type = "o", pch = 17, lwd = 2, col = "steelblue")
abline(h = 0, lty = 3, col = "grey60")
legend("right", legend = c("Adaptive expectations (Ch. 3)", "New Keynesian (Ch. 16)"),
       col = c("firebrick", "steelblue"), lty = 1, pch = c(16, 17),
       lwd = 2, bty = "n", cex = 0.8)
par(oldpar)

# 6. Display numerical results
print(data.frame(time, ygap, pi_AE, pi_NK))
