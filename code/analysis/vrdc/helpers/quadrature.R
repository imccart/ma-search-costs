# ------------------------------------------------------------------
# Title:        Quadrature
# Description:  Integration grids for choice probabilities and the random effect
# Author:       Ian McCarthy
# Date Created: 10/30/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

# h = 0.3 keeps the weight-mass error below the toy suite's 1e-10 tolerance
# (about 3e-14); h = 0.4 leaves about 4e-10 of discretization error.
choice_grid <- function(h = 0.3, x_lo = -30, x_hi = 3.6) {
  x <- seq(x_lo, x_hi, by = h)
  tau <- exp(x)
  list(x = x, tau = tau, w = h * exp(x - tau), wv = h * exp(-tau), h = h)
}

gauss_hermite <- function(n) {
  if (n == 1) return(list(nodes = 0, weights = 1))
  off <- sqrt(seq_len(n - 1))
  jm <- matrix(0, n, n)
  jm[cbind(1:(n - 1), 2:n)] <- off
  jm[cbind(2:n, 1:(n - 1))] <- off
  ev <- eigen(jm, symmetric = TRUE)
  o <- order(ev$values)
  list(nodes = ev$values[o], weights = ev$vectors[1, o]^2)
}
