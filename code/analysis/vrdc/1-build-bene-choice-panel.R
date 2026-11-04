# ------------------------------------------------------------------
# Title:        Build bene choice panel
# Description:  Bene x plan panel with bene covariates, plan attributes, and costs
# Author:       Ian McCarthy
# Date Created: 5/4/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

# Bene panel and sample restrictions
bene <- read_sas_table("bene_panel")
fwrite(data.table(step = "bene_panel", bene_years = nrow(bene)),
       "results/vrdc/sample_flow.csv")

bene <- bene %>%
  filter(
    link_status == "ok",
    full_year_partAB == 1,
    not_esrd == 1,
    active_shopper == 1,
    !is.na(state_cnty_fips),
    !is.na(income_cat),
    !is.na(education_cat)
  )
fwrite(data.table(step = "eligibility_filters", bene_years = nrow(bene)),
       "results/vrdc/sample_flow.csv", append = TRUE)


# Bene covariates and search actions

income_midpoints <- c(
  `1`  = 2500,    `2`  = 7500,    `3`  = 12500,   `4`  = 17500,
  `5`  = 22500,   `6`  = 27500,   `7`  = 35000,   `8`  = 45000,
  `9`  = 55000,   `10` = 70000,   `11` = 90000,   `12` = 110000,
  `13` = 130000,  `14` = 175000
)

educ_years <- c(
  `1` = 0,  `2` = 6,  `3` = 11, `4` = 12, `5` = 13,
  `6` = 14, `7` = 14, `8` = 16, `9` = 19
)

bene <- bene %>%
  mutate(
    county_fips = str_pad(state_cnty_fips, 5, side = "left", pad = "0"),
    state_fips  = substr(county_fips, 1, 2),

    income_mid = income_midpoints[as.character(income_cat)],
    log_inc    = log(pmax(income_mid, 1000)),

    educ_yrs   = educ_years[as.character(education_cat)],
    has_bach   = as.integer(education_cat %in% c(8L, 9L)),

    race_white = as.integer(race_cd == 1L),
    race_black = as.integer(race_cd == 2L),
    race_hisp  = as.integer(race_cd == 5L),
    race_other = as.integer(race_cd %in% c(0L, 3L, 4L, 6L)),

    is_dual         = as.integer(dual_annual %in% c(1L, 4L)),
    is_partial_dual = as.integer(dual_annual == 3L),

    has_inet = as.integer(uses_internet_for_info == 1),
    has_pc   = as.integer(has_personal_computer == 1),

    KVSITWEB_use      = as.integer(visited_medicare_site == 1),
    KCHIHELP_help     = as.integer(who_decides_insurance == 2L),
    KCHIHELP_delegate = as.integer(who_decides_insurance == 3L),

    searched_obs = as.integer(searched == 1L | searched == TRUE),

    act_info  = as.integer(tried_find_info      == 1),
    act_web   = as.integer(visited_medicare_site == 1),
    act_phone = as.integer(called_800_medicare   == 1),
    book_read = case_when(
      book_read_amount == 1 ~ 2L,    # read thoroughly
      book_read_amount == 2 ~ 1L,    # read parts
      TRUE                  ~ 0L     # not at all / missing
    ),
    review_level = case_when(
      review_options_freq == 1     ~ 2L,   # at least once a year
      review_options_freq %in% 2:3 ~ 1L,   # every few years / rarely
      TRUE                         ~ 0L
    ),
    easy_compare_dm = if_else(as.numeric(easy_compare_options)   == 5, NA_real_,
                              as.numeric(easy_compare_options)),
    enough_info_dm  = if_else(as.numeric(enough_info_to_compare) == 5, NA_real_,
                              as.numeric(enough_info_to_compare)),
    book_understood_dm = as.numeric(book_understood),
    tenure_dm          = as.numeric(madv_years_enrolled),

    age_dm      = age - 75,
    log_inc_dm  = log_inc - mean(log_inc, na.rm = TRUE),
    educ_yrs_dm = educ_yrs - mean(educ_yrs, na.rm = TRUE),
    adi_dm      = as.numeric(adi_raw) / 100,

    chosen_plan_id = if_else(
      is_ffs_mbsf == 1, "FFS",
      paste0(ann_contract, "_", ann_pbp)
    ),
    prior_plan_id = if_else(
      prior_was_ffs == 1, "FFS",
      paste0(prior_contract, "_", prior_pbp)
    )
  )

# Drop MA incumbents with no observed prior-year plan
bene <- bene %>%
  filter(!(coalesce(as.numeric(madv_years_enrolled), 0) > 1 &
           (is.na(prior_plan_id) | prior_plan_id %in% c("", "NA_NA"))))
fwrite(data.table(step = "unobserved_incumbent", bene_years = nrow(bene)),
       "results/vrdc/sample_flow.csv", append = TRUE)

# Demean and fill missing covariates
bene <- bene %>%
  mutate(
    educ_yrs_dm = if_else(is.na(educ_yrs_dm), 0, educ_yrs_dm),
    adi_dm      = if_else(is.na(adi_dm), mean(adi_dm, na.rm = TRUE), adi_dm),
    book_understood_dm = if_else(is.na(book_understood_dm), 0,
                          book_understood_dm - mean(book_understood_dm, na.rm = TRUE)),
    tenure_dm          = if_else(is.na(tenure_dm), 0,
                          tenure_dm - mean(tenure_dm, na.rm = TRUE)),
    easy_compare_dm    = if_else(is.na(easy_compare_dm), 0,
                          easy_compare_dm - mean(easy_compare_dm, na.rm = TRUE)),
    enough_info_dm     = if_else(is.na(enough_info_dm), 0,
                          enough_info_dm - mean(enough_info_dm, na.rm = TRUE)),
    book_read          = if_else(is.na(book_read), 0L, book_read),
    review_level       = if_else(is.na(review_level), 0L, review_level)
  )


# Plan attributes
panel <- fread("data/input/structural_panel.csv",
  colClasses = c(county_fips = "character"))

# One traditional Medicare row per county-year
omega_bare <- 0.25
ffs_one <- panel[plan_kind == "FFS", .(
  plan_id   = "FFS",
  plan_kind = "FFS",
  mean_cost = omega_bare * mean_cost[!grepl("supp", plan_id)] +
              (1 - omega_bare) * mean_cost[grepl("supp", plan_id)],
  var_cost  = omega_bare * var_cost[!grepl("supp", plan_id)] +
              (1 - omega_bare) * var_cost[grepl("supp", plan_id)]
), by = .(county_fips, year)]
panel <- rbind(panel[plan_kind != "FFS"], ffs_one, fill = TRUE)

setnames(panel, c("mean_cost", "var_cost"), c("mean_cost_pop", "var_cost_pop"))
if ("sd_cost" %in% names(panel)) panel[, sd_cost := NULL]


# Bene x plans in the bene's county-year

bene_dt <- as.data.table(bene)
panel_dt <- as.data.table(panel)

common_cols <- intersect(names(bene_dt), names(panel_dt))
common_cols <- setdiff(common_cols, c("county_fips", "year"))
if (length(common_cols) > 0) {
  setnames(bene_dt, common_cols, paste0(common_cols, "_bene"))
}

bcp <- bene_dt[panel_dt, on = c("county_fips", "year"), nomatch = NULL,
               allow.cartesian = TRUE]


# Bene-specific costs

ec <- fread("data/output/bene_cost_sharing.csv", select = c("BENE_ID", "year", "plan_id",
                                "EC", "premium", "EC_oop", "Var_C_ij"))
setnames(ec, c("EC", "EC_oop", "Var_C_ij"), c("mean_cost", "oop_cost", "var_cost"))

bcp <- merge(bcp, ec, by = c("BENE_ID", "year", "plan_id"), all.x = TRUE)

bcp[, mean_cost := fifelse(is.na(mean_cost), mean_cost_pop, mean_cost)]
bcp[, var_cost  := fifelse(is.na(var_cost),  var_cost_pop,  var_cost)]
# Traditional Medicare has no premium; unpriced MA plans get the county-year mean premium
bcp[plan_kind == "FFS", `:=`(premium = 0, oop_cost = mean_cost)]
prem_fill <- bcp[plan_kind != "FFS" & !is.na(premium),.(pf = mean(premium)), by = .(county_fips, year)]
bcp[prem_fill, on = c("county_fips", "year"), pf := i.pf]
bcp[is.na(premium),  premium  := pf]
bcp[is.na(oop_cost), oop_cost := pmax(mean_cost - premium, 0)]
bcp[, c("mean_cost_pop", "var_cost_pop", "pf") := NULL]


# Bene x plan variables

bcp[, `:=`(
  is_chosen      = as.integer(plan_id == chosen_plan_id),
  incumbent_bene = as.integer(!prior_plan_id %in% c(NA, "", "NA_NA") & plan_id == prior_plan_id),
  sd_cost        = sqrt(pmax(var_cost, 0)),
  broker_density_per_k = ins_brokers_estab / pmax(total_eligibles, 1) * 1000
)]

# Keep bene-years whose chosen plan is in the choice set
n_chosen <- bcp[, .(n_chosen = sum(is_chosen)), by = .(BASEID, year)]
n_zero   <- n_chosen[n_chosen == 0L, .N]
n_multi  <- n_chosen[n_chosen >  1L, .N]

if (n_zero > 0) {
  bcp <- bcp[n_chosen[n_chosen == 1L, .(BASEID, year)], on = c("BASEID", "year"), nomatch = NULL]
}
fwrite(data.table(step = "chosen_plan_in_panel", bene_years = uniqueN(bcp[, .(BASEID, year)])),
       "results/vrdc/sample_flow.csv", append = TRUE)
if (n_multi > 0) {
  stop(sprintf("%d benes have multiple chosen-plan matches. Investigate.", n_multi))
}


fwrite(bcp, "data/output/bene_choice_panel.csv")
