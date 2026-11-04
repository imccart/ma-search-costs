# ------------------------------------------------------------------
# Title:        Fit diagnostics
# Description:  Observed versus predicted search and plan choice
# Author:       Ian McCarthy
# Date Created: 5/3/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

th_hat <- fread("results/vrdc/theta_hat.csv")
phi_hat <- th_hat[, setNames(free_estimate, free_parameter)][free_names]
fit <- loglik(phi_hat, md, components = TRUE)$parts
w_iy <- md$src$iy[, w]
act <- md$prof$act

# Search actions
obs_act <- act[md$iy$p_obs, , drop = FALSE]
pred_act <- fit$mu_prior %*% act
fit_search <- data.table(
  moment    = c(colnames(act), "any_search"),
  observed  = c(colSums(w_iy * obs_act), sum(w_iy * (md$iy$p_obs != 1L))) / sum(w_iy),
  predicted = c(colSums(w_iy * pred_act), sum(w_iy * (1 - fit$mu_prior[, 1]))) / sum(w_iy),
  bene_years = md$n_iy)
fwrite(fit_search, "results/vrdc/fit_search.csv")

# Plan choice at the observed search profile
pr <- md$src$pair
rho_all <- rep(1, nrow(pr))
rho_all[md$placed] <- fit$rho
p_all <- numeric(nrow(pr))
is_def <- pr[, is_default]
rows_by_iy <- split(seq_len(nrow(pr)), pr[, iy])
for (i in seq_len(md$n_iy)) {
  r <- rows_by_iy[[i]]
  d <- r[is_def[r]]
  pl <- r[!is_def[r]]
  cp <- choice_probs_one(fit$et[d], fit$et[pl], rho_all[pl], md$grid)
  p_all[d] <- cp$default
  p_all[pl] <- cp$placed
  if (i %% 5000 == 0) {
    cat(sprintf("choice probabilities: %d of %d\n", i, md$n_iy))
    flush.console()
  }
}

opt <- pr[, .(iy, is_tm, inc_ma = is_inc & !is_tm, placed = !is_default, pf, chosen = is_chosen)]
opt[, p := p_all]
opt[, top_pf := FALSE]
opt[placed == TRUE, top_pf := seq_len(.N) == which.max(pf), by = iy]

by_iy <- opt[, .(total = sum(p),
                 obs_tm = any(chosen & is_tm), pred_tm = sum(p[is_tm]),
                 obs_pl = any(chosen & placed), pred_pl = sum(p[placed]),
                 has_inc = any(inc_ma), obs_inc = any(chosen & inc_ma), pred_inc = sum(p[inc_ma]),
                 has_pl = any(placed), obs_top = any(chosen & top_pf), pred_top = sum(p[top_pf])),
             by = iy]
stopifnot(by_iy[, max(abs(total - 1))] < 1e-6)
by_iy[, `:=`(w = w_iy[iy], web = md$prof$R[md$iy$p_obs][iy])]

fit_choice <- rbindlist(list(
  by_iy[, .(moment = "traditional_medicare", observed = sum(w * obs_tm) / sum(w),
            predicted = sum(w * pred_tm) / sum(w), bene_years = .N)],
  by_iy[, .(moment = "plan_outside_default_set", observed = sum(w * obs_pl) / sum(w),
            predicted = sum(w * pred_pl) / sum(w), bene_years = .N)],
  by_iy[has_inc == TRUE, .(moment = "kept_ma_incumbent_plan", observed = sum(w * obs_inc) / sum(w),
                           predicted = sum(w * pred_inc) / sum(w), bene_years = .N)],
  by_iy[has_pl == TRUE & web == 1, .(moment = "top_plan_finder_plan_web",
            observed = sum(w * obs_top) / sum(w), predicted = sum(w * pred_top) / sum(w),
            bene_years = .N)],
  by_iy[has_pl == TRUE & web == 0, .(moment = "top_plan_finder_plan_no_web",
            observed = sum(w * obs_top) / sum(w), predicted = sum(w * pred_top) / sum(w),
            bene_years = .N)]
))
fwrite(fit_choice, "results/vrdc/fit_choice.csv")
