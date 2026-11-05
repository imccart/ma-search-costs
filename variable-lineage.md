# Variable lineage

One entry per variable that reaches the paper, whether through a table, a
figure, a summary statistic, an estimate or a counterfactual. Each entry gives
the raw file and field the variable starts from, each transformation in order
with the script that does it, its level and units in final form, and the code
files it appears in. Scripts are named without line numbers; functions are named
where the work happens inside one. Variables built by one rule from a set of
inputs (a family of interactions, a set of indicators) are documented as one
entry listing every member.

This document covers the structural model (Table 1, fit, and the
counterfactuals). The pipeline has three stages. SAS steps 1-5
(`code/data-build/vrdc/`) run on the VRDC seat and write `PL027710.*` datasets
that the R steps read in place from the library folder (`helpers/read-sas.R`). The local data-build
(`code/data-build/1`-`14`) builds the public plan-attribute panel
`structural_panel.csv` and the PBP cost-sharing file `plan_county_benefits.csv`,
which are uploaded to the seat. R steps 0-7 (`code/analysis/vrdc/`) run on
the seat, with the model in `code/analysis/vrdc/helpers/`, and their result CSVs
are exported back to `results/`.

Raw inputs referred to below:

| File | Contents |
|---|---|
| `MBSF.MBSF_ABCD_<yr>` (seat, 2014-2018) | Master Beneficiary Summary File: demographics, coverage months, monthly Part C contract/PBP, monthly county FIPS |
| `MCBS<yr>.SURVEY_*_<yr>` (seat, 2015-2018) | MCBS Survey File segments DEMO, HISUMRY, MAPLANQX, MCREPLNQ, HITLINE, GENHLTH, CENWGTS |
| `MCBSXWLK.MCBSXWLK` (seat) | MCBS `BASE_ID` to Medicare `BENE_ID` crosswalk |
| `ENRFPL<yr>.*_ENC` (seat) | MA encounter records (IP, OP, carrier; SNF/HHA pulled but unused) |
| `RIF<yyyy>.*_CLAIMS_<MM>` (seat, 2012-2018) | FFS claims (inpatient, outpatient, carrier; SNF/HHA pulled but unused) |
| `data/input/ma-repo/ma_data_<yr>.txt` | Plan-county-year MA landscape from `research-data-repo/medicare-advantage`: enrollment, plan type, Part D flag, parent org, star rating |
| `D:/research-data/medicare-advantage/plan-benefits/` | CMS PBP benefit files (premium, deductible, MOOP, service copays and coinsurance) |
| CMS State/County Penetration files (June) | County-year Medicare eligibles |
| Census County Business Patterns API | County-year establishments in NAICS 524210 (insurance agencies and brokerages) |

---

## 1. Identifiers, sample and weights

### `BASEID`, `BENE_ID`
- Paper: unit of observation; the beneficiary count in the Table 1 note (13,667 in the earlier specification's sample).
- Raw: MCBS DEMO `BASEID`; `MCBSXWLK.MCBSXWLK` maps `BASE_ID` to `BENE_ID`.
- Chain: `2-extract-mcbs.sas` keeps community-dwelling respondents aged 65+ (`INT_TYPE` in C/B, `H_AGE >= 65`) and inner-joins the segments on `BASEID` by year. `3-build-bene-panel.sas` attaches `BENE_ID` through the crosswalk and the MBSF year row, and sets `link_status`. `1-build-bene-choice-panel.R` keeps `link_status == "ok"`, `full_year_partAB == 1`, `not_esrd == 1`, `active_shopper == 1`, and non-missing county, income category and education category; drops bene-years with more than one year of MA tenure (`madv_years_enrolled > 1`) and no observed prior-year plan; and drops bene-years whose chosen plan is not in the public plan panel. `2-load-estimation-panel.R` drops duplicate bene-plan rows, bene-years without exactly one chosen plan, and bene-years with missing or zero weight. Each step's remaining count is appended to `sample_flow.csv`. `3-build-model-data.R` indexes bene-years as `iy` and passes `BASEID` as `bene_id`; `make_model_data` groups bene-years by beneficiary (`b_of_iy`).
- Level: beneficiary (`BASEID`); the estimation row is beneficiary-year.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### Sample-restriction flags: `full_year_partAB`, `not_esrd`, `active_shopper`
- Paper: define the estimation sample.
- Raw: MBSF `BENE_HI_CVRAGE_TOT_MONS`, `BENE_SMI_CVRAGE_TOT_MONS`; MCBS HISUMRY `H_MEDSTA`; MCBS HITLINE `PLANTYPE`.
- Chain: `1-extract-mbsf.sas` already keeps only 12 months of Part A and Part B (`%mbsf_age65_filter`), so `full_year_partAB` in `3-build-bene-panel.sas` is 1 for every linked row. `2-extract-mcbs.sas` sets `not_esrd = medstatus in ("10","20")` (aged, not ESRD) and `active_shopper = 1` when the respondent has no employer, VA, Tricare or retiree-drug-subsidy coverage (`PLANTYPE` 20/21, 40, 50, 60). The MA-via-institution term in `active_shopper` is zero by construction because `S_OBTNP` is inapplicable on Medicare rows.
- Level: beneficiary-year; 0/1.
- Files: `1-extract-mbsf.sas`, `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`.

### `wgt_full_sample`, `variance_stratum`, `variance_psu`
- Paper: weights every likelihood contribution and all fit and counterfactual shares; defines the clusters of the sandwich standard errors.
- Raw: MCBS CENWGTS `CS1YRWGT` (2015-2016) or `CEYRSWGT` (2017-2018); `SUDSTRAT`; `SUDUNIT`.
- Chain: `2-extract-mcbs.sas` resolves the year-specific weight name. `2-load-estimation-panel.R` drops missing or zero weights. `3-build-model-data.R` takes each beneficiary's first-wave weight as `w` and first-wave `paste(variance_stratum, variance_psu)` as `cluster_id` for all of that beneficiary's bene-years. `make_model_data` stores the beneficiary weight `w_b` and cluster `cluster_b`; `loglik` weights each beneficiary's log-likelihood by `w_b`. `6-standard-errors.R` sums weighted scores to PSUs within strata. `5-fit-diagnostics.R` and `7-counterfactual.R` weight bene-year outcomes by `w`.
- Level: beneficiary (first wave); persons represented.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`, `model-loglik.R`, `5-fit-diagnostics.R`, `6-standard-errors.R`, `7-counterfactual.R`.

## 2. Choice and choice set

### `chosen_plan_id`, `is_chosen`
- Paper: the dependent variable of the choice stage; the choice rows of the fit diagnostics.
- Raw: MBSF `PTC_CNTRCT_ID_01`-`_12`, `PTC_PBP_ID_01`-`_12`.
- Chain: `1-extract-mbsf.sas` (`%modal_partc` in `_config.sas`) takes the December contract and PBP, or the first non-blank month, as `ann_contract`/`ann_pbp`, and sets `is_ffs = 1` when no month has a contract. `3-build-bene-panel.sas` carries these as `is_ffs_mbsf`, `ann_contract`, `ann_pbp`. `1-build-bene-choice-panel.R` builds `chosen_plan_id` ("FFS" or `contract_pbp`) and `is_chosen = plan_id == chosen_plan_id` on each bene-plan row. `3-build-model-data.R` converts it to logical on the option table.
- Level: beneficiary-year; plan identifier.
- Files: `_config.sas`, `1-extract-mbsf.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`, `model-loglik.R`, `5-fit-diagnostics.R`.

### Market (`county_fips`, `year`), default options, and placed plans
- Paper: defines each beneficiary's options; traditional Medicare and the current plan form the default set, every other MA plan is placed.
- Raw: MBSF `STATE_CNTY_FIPS_CD_12`; plan rows from `ma_data_<yr>.txt`.
- Chain: `1-extract-mbsf.sas` takes the December county FIPS. `1-build-bene-choice-panel.R` zero-pads it to `county_fips` and inner-joins every plan in `structural_panel.csv` for that county-year. `13-assemble-structural-panel.R` builds that panel from MA plans with positive enrollment in the standard types (HMO, local/regional PPO, PFFS; filtered in `5-construct-dominance.R`) plus FFS rows; `1-build-bene-choice-panel.R` collapses the two FFS variants into one "FFS" row. `3-build-model-data.R` sets `is_default = is_tm | is_inc`; all other rows are placed.
- Level: county-year; option rows per bene-year.
- Files: `1-extract-mbsf.sas`, `1-build-enrollment.R`, `5-construct-dominance.R`, `13-assemble-structural-panel.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-data.R`, `7-counterfactual.R`.

### Incumbent plan: `prior_plan_id`, `is_inc`
- Paper: Table 1 Panel A, `psi`; the current plan is in the default set.
- Raw: MBSF prior-year `ann_contract`, `ann_pbp`, `is_ffs`.
- Chain: `3-build-bene-panel.sas` joins the MBSF row from year t-1 (`prior_contract`, `prior_pbp`, `prior_was_ffs`). `1-build-bene-choice-panel.R` builds `prior_plan_id` ("FFS" or `contract_pbp`). `2-load-estimation-panel.R` sets `has_prior_year` when it is observed. `3-build-model-data.R` sets `is_inc = has_prior_year == 1 & plan_id == prior_plan_id`, which marks traditional Medicare for a beneficiary in traditional Medicare the year before. `utility_design` adds `psi` to that row.
- Level: beneficiary-year; 0/1 per option.
- Files: `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-utility.R`, `5-fit-diagnostics.R`.

## 3. Plan utility regressors (Table 1, Panel A)

### `premium` (`prem`)
- Paper: `alpha_prem`; the dollar conversion of all welfare figures.
- Raw: PBP `pbp_d_mplusc_premium` (monthly MA plus Part D premium).
- Chain: `2-build-plan-benefits.R` reads the PBP premium; `4-merge-plan-county.R` merges it to plan-county-year in `plan_county_benefits.csv`. `0-project-bene-cost-sharing.R` sets `premium_annual = 12 * premium` for MA and 0 for traditional Medicare (the Part B premium is paid under every option). `1-build-bene-choice-panel.R` merges it onto bene-plan rows, sets traditional Medicare to 0, and fills an unpriced MA plan with the county-year mean priced MA premium. `3-build-model-data.R` carries it as `prem`; `utility_design` divides by 1,000.
- Level: beneficiary-plan-year; annual dollars, entered in thousands.
- Files: `2-build-plan-benefits.R`, `4-merge-plan-county.R`, `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-utility.R`, `7-counterfactual.R`.

### `oop_cost` (`oop`)
- Paper: `alpha_oop`; expected OOP in the counterfactuals.
- Raw: utilization from MA encounters (`ENRFPL`, script 4) and FFS claims (`RIF`, script 5); cost sharing from PBP service fields (`pbp_b7a` PCP, `pbp_b7b` specialist, `pbp_b9a` outpatient, `pbp_b4a` ER, inpatient, deductible, drug deductible, MOOP).
- Chain: `4-extract-ma-encounters.sas` and `5-extract-ffs-claims.sas` count per bene-year `n_ip_days`, `n_op_visits`, `n_op_er_visits` (revenue centers 0450-0459), `n_car_pcp_lines` (provider specialty 01, 08, 11, 38) and `n_car_spec_lines` (other non-blank specialties). `2-build-plan-benefits.R` builds the minimum in-network copay and coinsurance per service. `0-project-bene-cost-sharing.R` forms expected use as each realized prior year (up to three) or, with no prior use, a Poisson prediction from age, self-rated health, health change, dual status, income, education and ADI; prices each draw under every plan in the market at fixed allowed charges ($200 PCP, $350 specialist, $2,000 outpatient, $1,500 ER, $3,000 per inpatient day; `per_event` takes the larger of copay and coinsurance), adds deductibles, caps at MOOP ($6,700 when missing), and averages over draws (`EC_oop`). Traditional Medicare is priced as Parts A and B alone: the Part B deductible, 20% coinsurance on Part B services, and the Part A deductible per inpatient stay (at a 5-day stay), capped at $6,700, the MA in-network out-of-pocket maximum. `1-build-bene-choice-panel.R` renames it `oop_cost`, sets traditional Medicare to its whole expected cost, and fills an unpriced MA plan with `max(population cost - premium, 0)`. `3-build-model-data.R` carries it as `oop` for MA plans and sets it to zero for traditional Medicare, whose utility is normalized to `xi_TM` plus the current-plan term; `utility_design` divides by 1,000.
- Level: beneficiary-plan-year; annual dollars, entered in thousands.
- Files: `4-extract-ma-encounters.sas`, `5-extract-ffs-claims.sas`, `2-build-plan-benefits.R`, `4-merge-plan-county.R`, `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-utility.R`, `7-counterfactual.R`.

### `Star_Rating`
- Paper: `beta`; the star-rating dollar value (1000 `beta`/`alpha_prem`).
- Raw: `ma_data_<yr>.txt` field `Star_Rating`.
- Chain: `1-build-enrollment.R` reads it; it passes through `4-merge-plan-county.R` and `5-construct-dominance.R` to `13-assemble-structural-panel.R` (numeric; NA for FFS). `utility_design` enters `Star_Rating - 3.5`, with missing set to 0, for MA plans only.
- Level: plan-county-year; stars (1-5), centered at 3.5.
- Files: `1-build-enrollment.R`, `4-merge-plan-county.R`, `5-construct-dominance.R`, `13-assemble-structural-panel.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-utility.R`.

### `has_partd`
- Paper: `delta_PD` (Part D coverage).
- Raw: `ma_data_<yr>.txt` field `partd`.
- Chain: `5-construct-dominance.R` sets `has_partd = partd == "Yes"`. `13-assemble-structural-panel.R` carries it. `utility_design` enters it for MA plans, missing as 0. `7-counterfactual.R` uses it to group plans for the dominance flag.
- Level: plan-county-year; 0/1.
- Files: `1-build-enrollment.R`, `5-construct-dominance.R`, `13-assemble-structural-panel.R`, `3-build-model-data.R`, `model-utility.R`, `7-counterfactual.R`.

### `plan_category` (members: `cat_PPO`, `cat_PFFS`)
- Paper: PPO and PFFS rows of Panel A (HMO omitted).
- Raw: `ma_data_<yr>.txt` field `plan_type`.
- Chain: `5-construct-dominance.R` maps HMO/HMOPOS to HMO, local and regional PPO to PPO, PFFS and RFB PFFS to PFFS, and drops other types. `utility_design` adds `cat_PPO` or `cat_PFFS` to MA plans in those categories. `7-counterfactual.R` uses it to group plans for the dominance flag.
- Level: plan-county-year; category.
- Files: `1-build-enrollment.R`, `5-construct-dominance.R`, `13-assemble-structural-panel.R`, `3-build-model-data.R`, `model-utility.R`, `7-counterfactual.R`.

### Traditional Medicare indicator (`is_tm`)
- Paper: `xi_TM`.
- Raw: none; FFS rows are created in `13-assemble-structural-panel.R` for every county-year.
- Chain: `1-build-bene-choice-panel.R` collapses `FFS_bare` and `FFS_supp` into one "FFS" plan. `3-build-model-data.R` sets `is_tm = plan_kind == "FFS"`. `utility_design` adds `xi_TM` to it; it is always in the default set.
- Level: county-year; 0/1.
- Files: `13-assemble-structural-panel.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-utility.R`.

## 4. Search-cost covariates (Table 1, Panel B)

All enter the search cost `c = exp(Xc gamma + sigma_alpha nu)` in `loglik` through `md$iy$Xc` (a constant plus `model_xc_cols`); `3-build-model-data.R` sets any remaining NA to 0.

### `log_inc_dm`
- Paper: `gamma_inc` (log income).
- Raw: MCBS DEMO `INCOME`.
- Chain: `2-extract-mcbs.sas` pulls it as `income_cat`. `1-build-bene-choice-panel.R` maps the 14 categories to bracket midpoints ($2,500 to $175,000), takes `log(max(midpoint, 1000))`, and demeans over the filtered sample.
- Level: beneficiary-year; log dollars, demeaned.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `educ_yrs_dm`
- Paper: `gamma_educ` (education, years).
- Raw: MCBS DEMO `SPDEGRCV`.
- Chain: `2-extract-mcbs.sas` pulls it as `education_cat`. `1-build-bene-choice-panel.R` maps the nine codes to years (0, 6, 11, 12, 13, 14, 14, 16, 19), demeans, and sets codes outside the map to 0.
- Level: beneficiary-year; years, demeaned.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `age_dm`
- Paper: `gamma_age`.
- Raw: MCBS DEMO `H_AGE`.
- Chain: `2-extract-mcbs.sas` pulls it as `age`. `1-build-bene-choice-panel.R` sets `age_dm = age - 75`.
- Level: beneficiary-year; years, centered at 75.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `is_dual`
- Paper: `gamma_dual`.
- Raw: MCBS HISUMRY `H_OPMDCD`.
- Chain: `2-extract-mcbs.sas` pulls it as `dual_annual`. `1-build-bene-choice-panel.R` sets `is_dual = dual_annual in (1, 4)`.
- Level: beneficiary-year; 0/1.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `adi_dm`
- Paper: `gamma_adi` (area deprivation).
- Raw: MCBS DEMO `ADI` (2015), `CENSADI` (2016-2017), `ADINATNL` (2018).
- Chain: `2-extract-mcbs.sas` resolves the year-specific name to `adi_raw`. `1-build-bene-choice-panel.R` coerces to numeric (suppression codes become NA), divides by 100, and fills NA with the non-missing mean. The three source variables are on different scales across years.
- Level: beneficiary-year; national rank / 100.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `book_understood_dm`
- Paper: `gamma_hb` (handbook comprehension).
- Raw: MCBS MCREPLNQ `KBOKUNDR`.
- Chain: `2-extract-mcbs.sas` pulls it as `book_understood`. `1-build-bene-choice-panel.R` demeans the raw code (1 very easy to 4 very difficult) and sets missing (non-readers) to 0.
- Level: beneficiary-year; survey code, demeaned.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `tenure_dm`
- Paper: `gamma_exp` (years enrolled in MA).
- Raw: MCBS MAPLANQX `MADVYRS`.
- Chain: `2-extract-mcbs.sas` pulls it as `madv_years_enrolled`. `1-build-bene-choice-panel.R` uses the raw value for the unobserved-incumbent sample rule, then demeans it and sets missing (including FFS enrollees) to 0.
- Level: beneficiary-year; years, demeaned.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

### `easy_compare_dm`, `enough_info_dm`
- Paper: `gamma_easycmp`, `gamma_infcmp`.
- Raw: MCBS MCREPLNQ `KNCOVOPT`, `KNCOVINF`.
- Chain: `2-extract-mcbs.sas` pulls them as `easy_compare_options`, `enough_info_to_compare`. `1-build-bene-choice-panel.R` sets code 5 ("doesn't make decisions") to NA, demeans, and sets NA to 0. Higher codes mean harder to compare or less information.
- Level: beneficiary-year; survey code, demeaned.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-data.R`.

## 5. Search profile (Table 1, Panels C and D)

### `act_info`, `act_web`, `act_phone`, `book_read` (the 24 search profiles)
- Paper: `kappa_web`, `kappa_phone`, `kappa_book1`, `kappa_book2` (profile cost weights, `kappa_info = 1`); `omega_web`, `omega_phone`, `omega_book1`, `omega_book2` (search-intensity weights, `omega_info = 1`); `R(p)` is the web action; action shares in the fit diagnostics and `any_search` in the counterfactuals.
- Raw: MCBS MCREPLNQ `KNINFMCR`, `KVSITWEB`, `KCPHINFO`, `KBOKREAD`.
- Chain: `2-extract-mcbs.sas` pulls them as `tried_find_info`, `visited_medicare_site`, `called_800_medicare`, `book_read_amount`. `1-build-bene-choice-panel.R` sets each of the first three to 1 when the code equals 1, and maps `KBOKREAD` code 1 (read thoroughly) to 2, code 2 (read parts) to 1, and code 3 (not at all), missing, don't know and refused to 0, per the MCBS 2015-2018 MCREPLNQ codebooks in `background/codebooks/`. `3-build-model-data.R` sets NA to 0 and renames them `info`, `web`, `phone`, `book`. `profile_index` maps the four to one of 24 profiles; `search_profiles` codes the handbook as `book1 = 1{book == 1}` and `book2 = 1{book == 2}`.
- Level: beneficiary-year; profile 1-24.
- Files: `2-extract-mcbs.sas`, `3-build-bene-panel.sas`, `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R`, `3-build-model-data.R`, `model-search.R`, `model-data.R`, `model-loglik.R`, `5-fit-diagnostics.R`, `7-counterfactual.R`.

## 6. Exposure (Table 1, Panel E)

### `pf_rank_score` (`pf`)
- Paper: `lambda_PF`; public exposure `q_R = lambda_PF PF_j` for profiles with `R(p) = 1`.
- Raw: population expected cost `mean_cost` from `5-construct-dominance.R` (stylized utilization profiles priced through the PBP schedule).
- Chain: `14-build-prominence-vars.R` ranks MA plans by `mean_cost` within county-year, normalizes the rank to [0, 1], and sets `pf_rank_score = exp(-1 * rank_norm)`; FFS rows are NA. `3-build-model-data.R` sets NA to 0 for MA plans and 0 for traditional Medicare; `make_model_data` zeroes it on default rows and stores each bene-year's mean over placed plans (`pf_bar`). In the curation counterfactual, `7-counterfactual.R` replaces it with the beneficiary's own rank, `exp(-(rank - 1) / (K - 1))` by her own `mean_cost` over the MA plans in her market.
- Level: plan-county-year; score in [0.37, 1].
- Files: `5-construct-dominance.R`, `14-build-prominence-vars.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-data.R`, `model-loglik.R`, `7-counterfactual.R`.

### Agent exposure (`b_score`)
- Paper: `lambda_B`; agent exposure `q_B = lambda_B B_j`.
- Raw: `ma_data_<yr>.txt` fields `parent_org`, `avg_enrollment`; CBP `ESTAB` for NAICS 524210; penetration-file county eligibles.
- Chain: `14-build-prominence-vars.R` computes the parent organization's share of national MA enrollment excluding the focal county (`parent_org_loo_national`). `12-pull-cbp-broker.R` pulls `ins_brokers_estab`; `11-pull-penetration.R` pulls June `total_eligibles`; `13-assemble-structural-panel.R` joins both (missing establishments set to 0). `1-build-bene-choice-panel.R` sets `broker_density_per_k = ins_brokers_estab / max(total_eligibles, 1) * 1000`. `3-build-model-data.R` multiplies the two for MA plans, sets zero or missing products to the smallest positive value, and divides by the maximum over the estimation sample (`b_score`, 0 for traditional Medicare); `make_model_data` zeroes it on default rows and stores the mean over placed plans (`b_bar`). The placement-ban counterfactual scales it by the assumed baseline share.
- Level: plan-county-year; (0, 1].
- Files: `1-build-enrollment.R`, `11-pull-penetration.R`, `12-pull-cbp-broker.R`, `13-assemble-structural-panel.R`, `14-build-prominence-vars.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `model-data.R`, `model-loglik.R`, `7-counterfactual.R`.

### Insurer effects (`ins_*`)
- Paper: `ins_j` in the utility equation.
- Raw: `ma_data_<yr>.txt` field `parent_org`.
- Chain: `13-assemble-structural-panel.R` carries `parent_org` into `structural_panel.csv` ("FFS" on traditional Medicare rows); `1-build-bene-choice-panel.R` joins it onto each bene-plan row; `3-build-model-data.R` carries it as `parent`; `utility_design` sets one indicator per entry of `insurer_dummies` in `theta.R` (UnitedHealth, Humana, Aetna, Kaiser, Anthem, Cigna, WellCare), matched on the exact `parent_org` string, zero for traditional Medicare and all other insurers.
- Level: plan-county-year; binary.
- Files: `13-assemble-structural-panel.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `theta.R`, `model-utility.R`, `model-data.R`.

## 7. Counterfactual quantities

### `mean_cost`, `var_cost` (`Var_C_ij`)
- Paper: do not enter utility; used for the dominance flag, the personal Plan Finder rank, and the steering pairs.
- Raw: same utilization and PBP inputs as `oop_cost`.
- Chain: `0-project-bene-cost-sharing.R` sets `EC = premium + EC_oop`, assigns each bene-year to a decile of expected annual cost, samples up to 100 cell-mates' realized same-year use, prices it under each distinct cost-sharing schedule (and under traditional Medicare's Parts A and B cost sharing), and takes the variance. `1-build-bene-choice-panel.R` renames them `mean_cost`, `var_cost`. `3-build-model-data.R` carries both on the option table.
- Level: beneficiary-plan-year; dollars and dollars squared.
- Files: `0-project-bene-cost-sharing.R`, `1-build-bene-choice-panel.R`, `3-build-model-data.R`, `7-counterfactual.R`.

### Dominated flag (`dominated`)
- Paper: `dominated_share` in `counterfactual.csv`; the dominance pairs in `steering_summary.csv`.
- Raw: the beneficiary's own `mean_cost` and `var_cost` in each plan.
- Chain: `7-counterfactual.R` flags an MA option row as dominated for that beneficiary when another MA plan in the same `plan_category` by `has_partd` group has weakly lower `mean_cost` and `var_cost`, strictly lower on one. For steering pairs, plans are compared on the weighted mean of beneficiaries' own `mean_cost` and `var_cost` within the market.
- Level: beneficiary-plan-year; 0/1.
- Files: `7-counterfactual.R`.

### Counterfactual outputs
- Paper: Section 6.
- Raw: model quantities at `theta_hat`.
- Chain: `7-counterfactual.R` averages profile probabilities over the posterior of `nu` given observed actions (`post_nu` from `loglik`); computes, at each of the 24 profiles, choice probabilities (`choice_probs_one`) and realized value (`realized_value_one`); and weights by profile probabilities. Scenarios are the baseline, search-cost cuts of 25, 50 and 100 percent, curation, and agent exposure at assumed baseline shares of 0, 25, 50 and 75 percent, the last two with perceived rates held fixed and re-solved (`perceived_value_one`). Outcomes: `traditional_medicare`, `dominated_share`, `oop`, `premium`, `consider_size`, `any_search`, and welfare `plan_value_usd - search_cost_usd` in dollars at `1000 / alpha_prem`, each with its change from baseline; `monotone_share` for the decision-support rows. `steering_summary.csv` reports `Phi_dominator / Phi_dominated` over dominance pairs, with `Phi_j` the weighted sum of `mu_p chi_pj phi_j(p)` over beneficiaries offered plan `j`.
- Level: survey-weighted means per beneficiary-year; shares, plans, dollars.
- Files: `model-loglik.R`, `model-choice.R`, `7-counterfactual.R`.

## 8. Outputs

| Output | Written by | Feeds |
|---|---|---|
| `results/sample_flow.csv` | `1-build-bene-choice-panel.R`, `2-load-estimation-panel.R` | sample description |
| `results/theta_hat.csv` | `4-estimate-mle.R` | reloaded by `5`, `6`, `7` |
| `results/standard_errors.csv` | `6-standard-errors.R` | Table 1 (`tab:estimates`), hand-entered in `paper/paper.qmd` and checked in `notes/review-numbers.yaml` |
| `results/se_status.csv`, `results/eigen.csv` | `6-standard-errors.R` | inference diagnostics |
| `results/fit_search.csv`, `results/fit_choice.csv` | `5-fit-diagnostics.R` | model fit |
| `results/counterfactual.csv`, `results/steering_summary.csv` | `7-counterfactual.R` | Section 6 |

The seat writes these to `results/vrdc/`; the exported copies are in `results/`.
