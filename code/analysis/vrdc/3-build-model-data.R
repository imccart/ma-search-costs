# ------------------------------------------------------------------
# Title:        Build model data
# Description:  Option and bene-year tables for the likelihood
# Author:       Ian McCarthy
# Date Created: 11/2/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

est <- copy(bene)
for (col in c(model_xc_cols, "act_info", "act_web", "act_phone", "book_read"))
  est[is.na(get(col)), (col) := 0]
setorder(est, BASEID, year)
est[, iy := .I]

# Weight and cluster from each beneficiary's first wave
first_wave <- est[est[, .I[which.min(year)], by = BASEID][, V1],
                  .(BASEID, w = wgt_full_sample,
                    cluster_id = paste(variance_stratum, variance_psu, sep = "_"))]
stopifnot(first_wave[, !anyDuplicated(BASEID)])
est[first_wave, on = "BASEID", `:=`(w = i.w, cluster_id = i.cluster_id)]

# Bene-year table
iy <- est[, c("iy", "BASEID", "year", "w", "cluster_id",
              "act_info", "act_web", "act_phone", "book_read", model_xc_cols), with = FALSE]
setnames(iy, c("BASEID", "act_info", "act_web", "act_phone", "book_read"),
         c("bene_id", "info", "web", "phone", "book"))
stopifnot(iy[, all(w > 0) && !anyNA(cluster_id) && all(book %in% 0:2) &&
             all(info %in% 0:1) && all(web %in% 0:1) && all(phone %in% 0:1)])

# Option table
pair <- est[, .(BASEID, year, iy, prior_plan_id, has_prior_year)][
  bcp[, .(BASEID, year, county_fips, plan_id, plan_kind, premium, oop_cost, mean_cost, var_cost, Star_Rating,
          has_partd, plan_category, parent_org, pf_rank_score, parent_org_loo_national,
          broker_density_per_k, dental_comp, eyewear, hearing_aids, is_chosen)],
  on = c("BASEID", "year"), nomatch = NULL]

# Agent exposure, scaled to (0, 1]
pair[, is_tm := plan_kind == "FFS"]
pair[, b_raw := parent_org_loo_national * broker_density_per_k]
b_floor <- pair[!is_tm & b_raw > 0, min(b_raw)]
pair[!is_tm & (is.na(b_raw) | b_raw <= 0), b_raw := b_floor]
pair[, b_score := fifelse(is_tm, 0, b_raw / max(b_raw[!is_tm]))]

pair[, `:=`(
  prem       = premium,
  oop        = fifelse(is_tm, 0, oop_cost),
  star       = Star_Rating,
  has_pd     = has_partd,
  category   = plan_category,
  parent     = parent_org,
  is_inc    = has_prior_year == 1L & plan_id == prior_plan_id,
  pf         = fifelse(is_tm, 0, fcoalesce(pf_rank_score, 0)),
  dental     = fifelse(is_tm, 0, as.numeric(dental_comp)),
  eyewear    = fifelse(is_tm, 0, as.numeric(eyewear)),
  hearing    = fifelse(is_tm, 0, as.numeric(hearing_aids)),
  is_chosen  = is_chosen == 1L
)]
pair[, is_default := is_tm | is_inc]
setorder(pair, iy, plan_id)
pair <- pair[, .(iy, prem, oop, star, has_pd, category, parent, is_tm, is_inc, is_default,
                 is_chosen, pf, b_score, county_fips, plan_id, mean_cost, var_cost,
                 dental, eyewear, hearing)]
stopifnot(pair[, !anyNA(prem) && !anyNA(oop) && !anyNA(dental) && !anyNA(eyewear) && !anyNA(hearing)])

md <- make_model_data(pair, iy)
