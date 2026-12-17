# Continuous-time Erlang SEIR (two groups) solved with deSolve: the textbook
# model, used to check how close the discrete-time simulator is.
ode_seir2 <- function(p, infectious = c(3, 0), days = 300) {
  kE <- p$latent_shape; kI <- p$infectious_shape
  rE <- kE / p$latent_mean; rI <- kI / p$infectious_mean
  m <- kE + kI + 2                                   # S, E1..kE, I1..kI, R per group
  y0 <- numeric(2 * m)
  for (g in 1:2) {
    o <- (g - 1) * m
    y0[o + 1] <- p$n[[g]] - infectious[g]
    y0[o + 1 + kE + 1] <- infectious[g]
  }
  iI <- function(g) (g - 1) * m + 1 + kE + seq_len(kI)
  f <- function(t, y, parms) {
    dy <- numeric(length(y))
    Itot <- c(sum(y[iI(1)]), sum(y[iI(2)])); N <- sum(y)
    for (g in 1:2) {
      o <- (g - 1) * m
      inf <- sum(p$beta[g, ] * Itot) / N * y[o + 1]
      E <- y[o + 1 + seq_len(kE)]; I <- y[iI(g)]
      dy[o + 1] <- -inf
      dy[o + 1 + seq_len(kE)] <- c(inf, rE * E[-kE]) - rE * E
      dy[iI(g)] <- c(rE * E[kE], rI * I[-kI]) - rI * I
      dy[o + m] <- rI * I[kI]
    }
    list(dy)
  }
  out <- deSolve::ode(y0, 0:days, f, NULL, method = "lsoda", rtol = 1e-9, atol = 1e-6)[, -1, drop = FALSE]
  prev <- rowSums(out[, c(iI(1), iI(2)), drop = FALSE])
  list(prevalence = unname(prev[-1]),
       final_size = unname(1 - (out[days + 1, 1] + out[days + 1, m + 1]) / p$N))
}
