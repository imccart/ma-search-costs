# ------------------------------------------------------------------
# Title:        Project bene cost sharing
# Description:  Expected premium, OOP, and cost variance for each bene in every plan
# Author:       Ian McCarthy
# Date Created: 5/6/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

# Allowed charges

allowed_pcp  <- 200
allowed_spec <- 350
allowed_op   <- 2000
allowed_er   <- 1500
allowed_ip_day <- 3000   # 15000 per stay / 5-day average LOS

# Enrollee cost per event

per_event <- function(copay, coins_pct, allowed) {
  cp <- ifelse(is.na(copay), 0, copay)
  co <- ifelse(is.na(coins_pct), 0, coins_pct / 100 * allowed)
  pmax(cp, co)
}

# Plan cost sharing

pbp <- fread(cmd = "unzip -p data/input/plan_county_benefits.zip", colClasses = c(county_fips = "character"))
pbp[, plan_id := paste0(contractid, "_", planid)]

pbp[, `:=`(
  pcp_per_event  = per_event(pcp_copay_min,        pcp_coins_min,        allowed_pcp),
  spec_per_event = per_event(specialist_copay_min, specialist_coins_min, allowed_spec),
  op_per_event   = per_event(outpatient_copay,     outpatient_coins,     allowed_op),
  er_per_event   = per_event(er_copay_min,         er_coins_min,         allowed_er),
  ip_per_day     = per_event(inpatient_copay,      inpatient_coins_pct,  allowed_ip_day),
  ded_total      = fifelse(is.na(deductible),      0, deductible) +
                   fifelse(is.na(drug_deductible), 0, drug_deductible),
  premium_annual = 12 * fifelse(is.na(premium), 0, premium),
  moop_eff       = fifelse(is.na(moop) | moop == 0, 6700, moop)
)]

pbp_sched <- pbp[, .(
  county_fips, year, plan_id,
  pcp_per_event, spec_per_event, op_per_event, er_per_event, ip_per_day,
  ded_total, premium_annual, moop_eff
)]

# Bene panel and utilization

bene <- read_sas_table("bene_panel", select = c(
  "BASEID", "BENE_ID", "year", "state_cnty_fips", "is_ffs_mbsf",
  "link_status", "full_year_partAB", "not_esrd", "active_shopper"
))
bene <- bene[link_status == "ok" & full_year_partAB == 1 & not_esrd == 1
             & active_shopper == 1 & !is.na(state_cnty_fips)]
bene[, county_fips := str_pad(state_cnty_fips, 5, side = "left", pad = "0")]

count_cols <- c("n_car_pcp_lines", "n_car_spec_lines",
                "n_op_visits", "n_op_er_visits", "n_ip_days")

# Utilization for the sample's beneficiaries (the MA panel covers all enrollees)
ids <- bene[, unique(BENE_ID)]
ma_util  <- read_sas_table("ma_util_panel", select = c("BENE_ID", "year", count_cols), keep_ids = ids)
ffs_util <- read_sas_table("ffs_util_panel", select = c("BENE_ID", "year", count_cols), keep_ids = ids)
util_hist <- rbindlist(list(ma_util, ffs_util), use.names = TRUE)
rm(ma_util, ffs_util)

# Expected use from the prior three years
hist_long <- util_hist[rep(seq_len(.N), each = 3L)]
hist_long[, year := year + rep(1:3, times = nrow(util_hist))]
hist_long <- hist_long[year %between% c(2015L, 2018L)]
draws_prior <- merge(hist_long, bene[, .(BENE_ID, year, county_fips)],
                     by = c("BENE_ID", "year"))

# Predicted use where there is no prior use
trait_cols <- c("age", "srh", "health_vs_year_ago", "dual_annual",
                "income_cat", "education_cat", "adi_raw")
traits <- read_sas_table("bene_panel", select = c("BENE_ID", "year", trait_cols))
for (tc in trait_cols) traits[, (tc) := as.numeric(get(tc))]
for (tc in trait_cols)
  traits[is.na(get(tc)), (tc) := traits[, median(get(tc), na.rm = TRUE)]]

fit_dt   <- merge(bene[, .(BENE_ID, year)], util_hist, by = c("BENE_ID", "year"))
fit_dt   <- merge(fit_dt, traits, by = c("BENE_ID", "year"))
no_prior <- fsetdiff(bene[, .(BENE_ID, year)], unique(draws_prior[, .(BENE_ID, year)]))
draws_fb <- merge(no_prior, bene[, .(BENE_ID, year, county_fips)], by = c("BENE_ID", "year"))
draws_fb <- merge(draws_fb, traits, by = c("BENE_ID", "year"))
for (col in count_cols) {
  m <- glm(reformulate(trait_cols, response = col), data = fit_dt, family = poisson())
  draws_fb[, (col) := predict(m, newdata = draws_fb, type = "response")]
}
draws_fb[, (trait_cols) := NULL]

draws <- rbindlist(list(draws_prior, draws_fb), use.names = TRUE)
draws[, n_op_other := pmax(n_op_visits - n_op_er_visits, 0)]

# Expected cost in every plan
setkey(draws, county_fips, year)
setkey(pbp_sched, county_fips, year)
priced <- draws[pbp_sched, on = .(county_fips, year), nomatch = NULL, allow.cartesian = TRUE]
priced[, oop  := n_car_pcp_lines * pcp_per_event + n_car_spec_lines * spec_per_event +
                 n_op_other * op_per_event + n_op_er_visits * er_per_event +
                 n_ip_days * ip_per_day]
priced[, oop_capped := pmin(ded_total + oop, moop_eff)]
bp <- priced[, .(premium = premium_annual[1], EC_oop = mean(oop_capped)),
             by = .(BENE_ID, year, county_fips, plan_id)]

# Risk cells
bene_use <- draws[, lapply(.SD, mean), by = .(BENE_ID, year, county_fips),
                  .SDcols = count_cols]
bene_use[, use_index := n_car_pcp_lines * allowed_pcp + n_car_spec_lines * allowed_spec +
                        n_op_visits * allowed_op + n_op_er_visits * allowed_er +
                        n_ip_days * allowed_ip_day]
bene_use[, cell := cut(frank(use_index, ties.method = "first"), breaks = 10,
                       labels = FALSE, include.lowest = TRUE)]

# Cost variance by risk cell and schedule
peers <- merge(util_hist, bene_use[, .(BENE_ID, year, cell)], by = c("BENE_ID", "year"))
peers[, n_op_other := pmax(n_op_visits - n_op_er_visits, 0)]
setkey(peers, NULL)
set.seed(1)
peers <- peers[, .SD[sample(.N, min(.N, 100L))], by = cell,
               .SDcols = c(count_cols, "n_op_other")]

sched_cols <- c("pcp_per_event", "spec_per_event", "op_per_event", "er_per_event",
                "ip_per_day", "ded_total", "moop_eff")
sched <- unique(pbp_sched[, ..sched_cols])
sched[, sched_id := .I]

peers[, jk := 1L]; sched[, jk := 1L]
pv <- peers[sched, on = "jk", allow.cartesian = TRUE]
pv[, cost := pmin(ded_total +
             n_car_pcp_lines * pcp_per_event + n_car_spec_lines * spec_per_event +
             n_op_other * op_per_event + n_op_er_visits * er_per_event +
             n_ip_days * ip_per_day, moop_eff)]
schedvar <- pv[, .(Var_C_ij = var(cost)), by = .(cell, sched_id)]

pbp_v <- merge(pbp_sched, sched, by = sched_cols)
bp <- merge(bp, bene_use[, .(BENE_ID, year, cell)], by = c("BENE_ID", "year"))
bp <- merge(bp, pbp_v[, .(plan_id, county_fips, year, sched_id)],
            by = c("plan_id", "county_fips", "year"))
bp <- merge(bp, schedvar, by = c("cell", "sched_id"), all.x = TRUE)
bp[is.na(Var_C_ij), Var_C_ij := schedvar[, median(Var_C_ij, na.rm = TRUE)]]
bp <- merge(bp, bene[, .(BENE_ID, year, BASEID)], by = c("BENE_ID", "year"))
bp[, EC := premium + EC_oop]
out_ma <- bp[, .(BENE_ID, BASEID, year, county_fips, plan_id, EC, premium, EC_oop, Var_C_ij, cell)]

# Traditional Medicare (Parts A and B, no premium), with OOP capped at the MA
# in-network maximum
ffs_series <- data.table(
  year              = 2012:2018,
  part_a_deductible = c(1156, 1184, 1216, 1260, 1288, 1316, 1340),
  part_b_deductible = c(140, 147, 147, 147, 166, 183, 183)
)

ffs_cost <- function(dt) {
  dt[, oop := pmin(part_b_deductible +
                     0.20 * (n_car_pcp_lines * allowed_pcp + n_car_spec_lines * allowed_spec +
                             n_op_other * allowed_op + n_op_er_visits * allowed_er) +
                     n_ip_days * part_a_deductible / 5,
                   6700)]
  dt[]
}

ffs_ec <- ffs_cost(merge(draws, ffs_series, by = "year"))[
  , .(premium = 0, EC_oop = mean(oop)), by = .(BENE_ID, year, county_fips)]
ffs_ec[, plan_id := "FFS"]

ffs_sched <- copy(ffs_series)[, jk := 1L]
pff <- ffs_cost(peers[ffs_sched, on = "jk", allow.cartesian = TRUE])
ffs_var <- pff[, .(Var_C_ij = var(oop)), by = .(cell, year)]

ffs_out <- merge(ffs_ec, bene_use[, .(BENE_ID, year, cell)], by = c("BENE_ID", "year"))
ffs_out <- merge(ffs_out, ffs_var[, .(cell, year, Var_C_ij)],
                 by = c("cell", "year"), all.x = TRUE)
ffs_out[is.na(Var_C_ij), Var_C_ij := ffs_var[, median(Var_C_ij, na.rm = TRUE)]]
ffs_out <- merge(ffs_out, bene[, .(BENE_ID, year, BASEID)], by = c("BENE_ID", "year"))
ffs_out[, EC := premium + EC_oop]
ffs_out <- ffs_out[, .(BENE_ID, BASEID, year, county_fips, plan_id, EC, premium, EC_oop, Var_C_ij, cell)]

out <- rbind(out_ma, ffs_out)
fwrite(out, "data/output/bene_cost_sharing.csv")
