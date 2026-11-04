# ------------------------------------------------------------------
# Title:        Load estimation panel
# Description:  Read the bene x plan panel and build the bene-year table
# Author:       Ian McCarthy
# Date Created: 5/4/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

bcp <- fread("data/output/bene_choice_panel.csv", colClasses = c(county_fips = "character"))
bcp <- unique(bcp, by = c("BASEID", "year", "plan_id"))

bene_cols <- c(
  "BASEID", "year", "county_fips",
  "log_inc_dm", "educ_yrs_dm", "age_dm", "is_dual", "adi_dm",
  "book_understood_dm", "tenure_dm", "easy_compare_dm", "enough_info_dm",
  "act_info", "act_web", "act_phone", "book_read",
  "prior_plan_id",
  "wgt_full_sample", "variance_stratum", "variance_psu"
)
bene <- unique(bcp[, ..bene_cols])
stopifnot(!anyDuplicated(bene[, .(BASEID, year)]))

# Sample restrictions
valid_by <- bcp[, .(nch = sum(is_chosen)), by = .(BASEID, year)][nch == 1L, .(BASEID, year)]
bene <- bene[valid_by, on = c("BASEID", "year"), nomatch = NULL]
fwrite(data.table(step = "one_chosen_plan", bene_years = nrow(bene)),
       "results/vrdc/sample_flow.csv", append = TRUE)

bene <- bene[!is.na(wgt_full_sample) & wgt_full_sample > 0]
fwrite(data.table(step = "positive_weight", bene_years = nrow(bene)),
       "results/vrdc/sample_flow.csv", append = TRUE)

bene[, has_prior_year := as.integer(!prior_plan_id %in% c(NA, "", "NA_NA"))]
