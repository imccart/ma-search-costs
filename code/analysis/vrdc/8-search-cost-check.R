# ------------------------------------------------------------------
# Title:        Search Cost Check
# Description:  Search cost paid against perceived benefit, by decile of cost paid
# Author:       Ian McCarthy
# Date Created: 11/17/26
# Date Updated: 11/17/26
# ------------------------------------------------------------------

th_hat <- fread("results/vrdc/theta_hat.csv")
phi_hat <- th_hat[, setNames(free_estimate, free_parameter)][free_names]
th <- to_struct(phi_hat)
base <- loglik(phi_hat, md, components = TRUE)$parts

N <- md$n_iy
w_iy <- md$src$iy[, w]
post_iy <- base$post_nu[md$b_of_iy, , drop = FALSE]
Vh <- base$Vhat - base$L0
k_p <- base$k_p
dollars <- 1000 / th[["alpha_prem"]]

# Posterior-weighted profile shares, cost paid, and cost of one information action
mubar <- matrix(0, N, length(k_p))
cost <- c_i <- numeric(N)
for (m in seq_len(ncol(base$c_nu))) {
  z <- (Vh - outer(base$c_nu[, m], k_p)) / th[["sigma_p"]]
  ez <- exp(z - z[cbind(seq_len(N), max.col(z, "first"))])
  mu <- ez / rowSums(ez)
  mubar <- mubar + post_iy[, m] * mu
  cost <- cost + post_iy[, m] * base$c_nu[, m] * drop(mu %*% k_p)
  c_i <- c_i + post_iy[, m] * base$c_nu[, m]
}

# Profile 1 is no search; gain is perceived benefit over no search
chk <- data.table(
  w = w_iy,
  cost_paid = cost * dollars,
  perceived_gain = rowSums(mubar * (Vh - Vh[, 1])) * dollars,
  info_cost = c_i * dollars,
  any_search = 1 - mubar[, 1])
setorder(chk, cost_paid)
chk[, decile := pmin(floor(10 * (cumsum(w) - w / 2) / sum(w)) + 1, 10)]

summ <- function(d) d[, .(
  bene_years = .N,
  cost_paid = sum(w * cost_paid) / sum(w),
  perceived_gain = sum(w * perceived_gain) / sum(w),
  info_cost = sum(w * info_cost) / sum(w),
  any_search = sum(w * any_search) / sum(w),
  share_of_total_cost = sum(w * cost_paid) / chk[, sum(w * cost_paid)])]

fwrite(rbind(
  cbind(group = "all", summ(chk)),
  cbind(group = paste0("decile_", 1:10),
        rbindlist(lapply(1:10, function(d) summ(chk[decile == d]))))),
  "results/vrdc/search_cost_check.csv")
