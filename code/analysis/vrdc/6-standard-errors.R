# ------------------------------------------------------------------
# Title:        Standard errors
# Description:  Sandwich standard errors clustered by MCBS stratum and PSU
# Author:       Ian McCarthy
# Date Created: 6/23/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

hess_path <- "results/vrdc/hessian_columns.csv"
h_step <- 1e-4

th_hat <- fread("results/vrdc/theta_hat.csv")
phi_hat <- th_hat[, setNames(free_estimate, free_parameter)][free_names]
at_hat <- loglik(phi_hat, md)

# Hessian by differences of the analytic gradient
done <- if (file.exists(hess_path)) fread(hess_path) else NULL
done_cols <- integer(0)
if (!is.null(done)) {
  stopifnot(done[, all(abs(objective - at_hat$value) < 1e-12)])
  done_cols <- done[, unique(column)]
}
for (k in setdiff(seq_len(n_theta), done_cols)) {
  e_k <- replace(numeric(n_theta), k, h_step)
  g_plus <- loglik(phi_hat + e_k, md)$gradient
  g_minus <- loglik(phi_hat - e_k, md)$gradient
  fwrite(data.table(column = k, objective = at_hat$value,
                    row = seq_len(n_theta), value = (g_plus - g_minus) / (2 * h_step)),
         hess_path, append = file.exists(hess_path))
  cat(sprintf("Hessian column %d of %d\n", k, n_theta))
  flush.console()
}

hc <- fread(hess_path)
H <- matrix(0, n_theta, n_theta, dimnames = list(free_names, free_names))
H[hc[, cbind(row, column)]] <- hc[, value] * md$W_SUM
H <- (H + t(H)) / 2

# Clustered meat
ws <- md$w_b * at_hat$scores
psu <- md$cluster_b
stratum <- sub("_.*$", "", psu)
psu_tot <- rowsum(ws, psu)
psu_stratum <- stratum[match(rownames(psu_tot), psu)]
n_h <- table(psu_stratum)[psu_stratum]
grand_mean <- colMeans(psu_tot)
centered <- psu_tot
for (s in unique(psu_stratum)) {
  idx <- which(psu_stratum == s)
  ctr <- if (length(idx) > 1) colMeans(psu_tot[idx, , drop = FALSE]) else grand_mean
  centered[idx, ] <- sweep(psu_tot[idx, , drop = FALSE], 2, ctr)
}
fpc <- ifelse(n_h > 1, n_h / (n_h - 1), 1)
J <- crossprod(centered * sqrt(as.numeric(fpc)))
J_iid <- crossprod(ws)

# Sandwich
H_inv <- solve(H)
V_free <- H_inv %*% J %*% H_inv
V_free_iid <- H_inv %*% J_iid %*% H_inv
G <- theta_jacobian(phi_hat)
V_struct <- G %*% V_free %*% t(G)
V_struct_iid <- G %*% V_free_iid %*% t(G)
est <- to_struct(phi_hat)

fwrite(data.table(parameter = theta_names, estimate = est, se = sqrt(diag(V_struct)),
                  z = est / sqrt(diag(V_struct)), se_iid = sqrt(diag(V_struct_iid)),
                  free_parameter = free_names, free_estimate = phi_hat,
                  se_free = sqrt(diag(V_free)), bound_hit = th_hat[, bound_hit]),
       "results/vrdc/standard_errors.csv")
fwrite(data.table(psus = nrow(psu_tot), strata = uniqueN(psu_stratum),
                  singleton_strata = sum(table(psu_stratum) == 1),
                  df = nrow(psu_tot) - uniqueN(psu_stratum),
                  rank_J = qr(J)$rank, min_eigen_H = min(eigen(H, symmetric = TRUE,
                                                              only.values = TRUE)$values)),
       "results/vrdc/se_status.csv")

# Weakest directions
d <- 1 / sqrt(diag(H))
eg <- eigen(H * outer(d, d), symmetric = TRUE)
weak <- order(eg$values)[1:3]
fwrite(rbindlist(lapply(seq_along(weak), function(r) {
  data.table(rank = r, eigenvalue = eg$values[weak[r]], parameter = free_names,
             loading = eg$vectors[, weak[r]])[order(-abs(loading))]
})), "results/vrdc/eigen.csv")
