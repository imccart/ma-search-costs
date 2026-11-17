# ------------------------------------------------------------------
# Title:        Counterfactuals
# Description:  Decision support, curation, placement ban, and steering ratios
# Author:       Ian McCarthy
# Date Created: 7/24/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

cf_path <- "results/vrdc/counterfactual.csv"
done <- if (file.exists(cf_path)) fread(cf_path)$scenario else character()

th_hat <- fread("results/vrdc/theta_hat.csv")
phi_hat <- th_hat[, setNames(free_estimate, free_parameter)][free_names]
th <- to_struct(phi_hat)
base <- loglik(phi_hat, md, components = TRUE)$parts

pr <- md$src$pair
N <- md$n_iy
w_iy <- md$src$iy[, w]
iy_year <- md$src$iy[, year]
Rp <- md$prof$R
P <- length(Rp)
s_p <- base$s_p
k_p <- base$k_p
n_p <- base$n_p
et <- base$et
dollars <- 1000 / th[["alpha_prem"]]
rows_by_iy <- split(seq_len(nrow(pr)), pr[, iy])
is_def <- pr[, is_default]
is_tm_row <- pr[, is_tm]
mean_cost_row <- pr[, mean_cost]
var_cost_row <- pr[, var_cost]
b_score_row <- pr[, b_score]
pf_row_base <- pr[, pf]
oop_row <- pr[, oop]
prem_row <- pr[, prem]
post_iy <- base$post_nu[md$b_of_iy, , drop = FALSE]
Vh_base <- base$Vhat - base$L0
stopifnot(pr[is_tm == FALSE, !anyNA(mean_cost) && !anyNA(var_cost)])

# Dominated plans and personal Plan Finder scores
dominated <- logical(nrow(pr))
pf_personal <- numeric(nrow(pr))
grp <- pr[, paste(category, has_pd, dental, eyewear, hearing)]
for (i in seq_len(N)) {
  r <- rows_by_iy[[i]]
  m <- r[!is_tm_row[r]]
  if (length(m) == 0) next
  rk <- rank(mean_cost_row[m], ties.method = "average")
  pf_personal[m] <- exp(-(rk - 1) / max(length(m) - 1, 1))
  for (g in unique(grp[m])) {
    gi <- m[grp[m] == g]
    if (length(gi) < 2) next
    mc <- mean_cost_row[gi]
    vc <- var_cost_row[gi]
    weak <- outer(mc, mc, ">=") & outer(vc, vc, ">=")
    strict <- outer(mc, mc, ">") | outer(vc, vc, ">")
    dominated[gi] <- rowSums(weak & strict) > 0
  }
}

# Search profile shares and search cost paid
profile_mix <- function(Vh, x) {
  mubar <- matrix(0, N, P)
  cost <- numeric(N)
  for (m in seq_len(ncol(base$c_nu))) {
    z <- (Vh - outer(x * base$c_nu[, m], k_p)) / th[["sigma_p"]]
    ez <- exp(z - z[cbind(seq_len(N), max.col(z, "first"))])
    mu <- ez / rowSums(ez)
    mubar <- mubar + post_iy[, m] * mu
    cost <- cost + post_iy[, m] * x * base$c_nu[, m] * drop(mu %*% k_p)
  }
  list(mubar = mubar, cost = cost)
}

# Perceived benefit of each search profile
perceived <- function(pf_bar, b_bar) {
  qR <- th[["lambda_PF"]] * pf_bar
  qB <- th[["lambda_B"]] * b_bar
  rh <- 1 - (1 - qB) * sweep(1 - outer(qR, Rp), 2, 1 - s_p, "*")
  Vh <- matrix(0, N, P)
  for (i in seq_len(N)) {
    r <- rows_by_iy[[i]]
    Vh[i, ] <- perceived_value_one(et[r[!is_def[r]]], rh[i, ], md$grid)$value
  }
  Vh
}

# Realized value and choice outcomes by search profile
profile_outcomes <- function(pf_row, b_mult, mubar = NULL) {
  V <- dom <- oop <- prem <- tm <- size <- matrix(0, N, P)
  phi_w <- numeric(nrow(pr))
  for (i in seq_len(N)) {
    r <- rows_by_iy[[i]]
    d <- r[is_def[r]]
    pl <- r[!is_def[r]]
    rr <- c(d, pl)
    qR <- th[["lambda_PF"]] * pf_row[pl]
    qB <- b_mult * th[["lambda_B"]] * b_score_row[pl]
    for (p in seq_len(P)) {
      chi <- (1 - s_p[p]) * (1 - qR * Rp[p])
      rho <- 1 - chi * (1 - qB)
      cp <- choice_probs_one(et[d], et[pl], rho, md$grid)
      pp <- c(cp$default, cp$placed)
      V[i, p] <- realized_value_one(et[d], et[pl], rho, md$grid)
      dom[i, p] <- sum(pp * dominated[rr])
      oop[i, p] <- sum(pp * oop_row[rr])
      prem[i, p] <- sum(pp * prem_row[rr])
      tm[i, p] <- sum(pp * is_tm_row[rr])
      size[i, p] <- length(d) + sum(rho)
      if (!is.null(mubar))
        phi_w[pl] <- phi_w[pl] + w_iy[i] * mubar[i, p] * chi * cp$placed / rho
    }
    if (i %% 2000 == 0) {
      cat(sprintf("profile outcomes: %d of %d\n", i, N))
      flush.console()
    }
  }
  list(V = V, dom = dom, oop = oop, prem = prem, tm = tm, size = size, phi_w = phi_w)
}

# Share of bene-years meeting the condition of the decision-support proposition
monotone_share <- function(mu0, mu1) {
  thr <- sort(unique(n_p))
  dmu <- mu1 - mu0
  D1 <- D0 <- matrix(0, N, length(thr) + 1L)
  for (t in seq_along(thr)) {
    up <- n_p >= thr[t]
    D1[, t] <- rowSums(dmu[, up & Rp == 1, drop = FALSE])
    D0[, t] <- rowSums(dmu[, up & Rp == 0, drop = FALSE])
  }
  m1 <- t(apply(D1, 1, cummin))
  ok <- apply(m1 + D0, 1, min) >= -1e-10
  sum(w_iy * ok) / sum(w_iy)
}

wm <- function(x) sum(w_iy * x) / sum(w_iy)
scenario_row <- function(name, po, mix, ref = NULL, mono = NA_real_) {
  row <- data.table(
    scenario = name,
    traditional_medicare = wm(rowSums(mix$mubar * po$tm)),
    dominated_share = wm(rowSums(mix$mubar * po$dom)),
    oop = wm(rowSums(mix$mubar * po$oop)),
    premium = wm(rowSums(mix$mubar * po$prem)),
    consider_size = wm(rowSums(mix$mubar * po$size)),
    any_search = wm(1 - mix$mubar[, 1]),
    plan_value_usd = wm(rowSums(mix$mubar * po$V)) * dollars,
    search_cost_usd = wm(mix$cost) * dollars,
    monotone_share = mono,
    bene_years = N)
  row[, welfare_usd := plan_value_usd - search_cost_usd]
  if (is.null(ref)) ref <- row
  row[, `:=`(welfare_change_usd = welfare_usd - ref$welfare_usd,
             plan_value_change_usd = plan_value_usd - ref$plan_value_usd,
             search_cost_change_usd = search_cost_usd - ref$search_cost_usd)]
  row
}
write_row <- function(row) fwrite(row, cf_path, append = file.exists(cf_path))

# Baseline
mix_base <- profile_mix(Vh_base, 1)
po_base <- profile_outcomes(pf_row_base, 1, mix_base$mubar)
ref <- scenario_row("baseline", po_base, mix_base)
if (!"baseline" %in% done) write_row(ref)

# Steering ratios
plans <- pr[, .(county_fips, year = iy_year[iy], plan_id, category, has_pd,
                dental, eyewear, hearing, w = w_iy[iy],
                mc = mean_cost, vc = var_cost, placed = !is_default)]
plans[, phi_w := po_base$phi_w]
plans <- plans[placed == TRUE]
plans <- plans[, .(Phi = sum(phi_w), mc = sum(w * mc) / sum(w), vc = sum(w * vc) / sum(w),
                   bene_years = .N),
               by = .(county_fips, year, plan_id, category, has_pd, dental, eyewear, hearing)]
plans <- plans[bene_years >= 11]
pairs <- plans[plans, on = .(county_fips, year, category, has_pd, dental, eyewear, hearing),
               allow.cartesian = TRUE,
               nomatch = NULL]
pairs <- pairs[plan_id != i.plan_id & mc <= i.mc & vc <= i.vc & (mc < i.mc | vc < i.vc)]
pairs[, ratio := Phi / i.Phi]
fwrite(pairs[, .(
  pairs = .N, markets = uniqueN(paste(county_fips, year)),
  share_dominated_higher_Phi = mean(ratio < 1),
  p10 = quantile(ratio, .10), p25 = quantile(ratio, .25),
  p50 = quantile(ratio, .50), p75 = quantile(ratio, .75),
  p90 = quantile(ratio, .90))],
  "results/vrdc/steering_summary.csv")

# Decision support
for (cut in c(25, 50, 100)) {
  name <- paste0("decision_support_", cut)
  if (name %in% done) next
  mix <- profile_mix(Vh_base, 1 - cut / 100)
  write_row(scenario_row(name, po_base, mix, ref, monotone_share(mix_base$mubar, mix$mubar)))
}

# Curation
if (!all(c("curation_fixed", "curation_resolve") %in% done)) {
  po <- profile_outcomes(pf_personal, 1)
  pf_bar_new <- numeric(N)
  pl_rows <- which(!is_def)
  iy_row <- pr[, iy]
  pf_bar_new[sort(unique(iy_row[pl_rows]))] <- rowsum(pf_personal[pl_rows], iy_row[pl_rows])[, 1] /
    md$iy$J[md$iy$J > 0]
  if (!"curation_fixed" %in% done) write_row(scenario_row("curation_fixed", po, mix_base, ref))
  if (!"curation_resolve" %in% done)
    write_row(scenario_row("curation_resolve", po,
                           profile_mix(perceived(pf_bar_new, md$iy$b_bar), 1), ref))
}

# Placement ban
for (share in c(0, 25, 50, 75)) {
  names_s <- paste0("placement_ban_", share, c("_fixed", "_resolve"))
  if (all(names_s %in% done)) next
  po <- profile_outcomes(pf_row_base, share / 100)
  if (!names_s[1] %in% done) write_row(scenario_row(names_s[1], po, mix_base, ref))
  if (!names_s[2] %in% done)
    write_row(scenario_row(names_s[2], po,
                           profile_mix(perceived(md$iy$pf_bar, share / 100 * md$iy$b_bar), 1), ref))
}
