# VRDC analysis (`code/analysis/vrdc/` locally, `analysis/` on the seat)

Individual-level structural estimation on the VRDC seat. Runs in the Jupyter analytic container (separate from SAS Enterprise Guide) under an RStudio project rooted at `ma-search/`. Reads the bene panel and utilization panels directly from the project's SAS library, prices each beneficiary's expected utilization through every plan's cost sharing, and estimates the 32-parameter search, consideration, and choice model of the paper's Section 4 by maximum likelihood. The model itself lives in `helpers/`, which the local simulation study (`code/simulation/`) also uses.

## Run order

On the seat these files sit in `ma-search/analysis/` (helpers in `analysis/helpers/`), and the driver sources them from there. Source `analysis/_analyze-vrdc.R` from `ma-search/`. It runs every step once, top to bottom. After an interruption, sourcing it again resumes the long steps from their progress files.

```
_analyze-vrdc.R                driver: packages, helpers, steps 0-7
helpers/                       read-sas.R, theta.R, quadrature.R, model-utility.R, model-search.R,
                               model-choice.R, model-data.R, model-loglik.R
0-project-bene-cost-sharing.R  bene-specific expected premium, OOP, and cost variance
                               for every MA plan and traditional Medicare (Parts A/B)
1-build-bene-choice-panel.R    bene x plan panel, sample restrictions, checkpoint
2-load-estimation-panel.R      bcp and the bene-year table
3-build-model-data.R           option and bene-year tables -> md (make_model_data)
4-estimate-mle.R               starting values, gradient check, L-BFGS-B -> theta_hat
5-fit-diagnostics.R            observed vs predicted search and choice
6-standard-errors.R            stratified PSU sandwich SEs, weakest directions
7-counterfactual.R             decision support, curation, placement ban, steering
```

## Inputs

- `bene_panel`, `ma_util_panel`, `ffs_util_panel` — SAS tables written to `PL027710` by data-build scripts 3-5, read in place from `/sas/vrdc/data/dua/dua_027710/files/Users/imc969/libs/` by `helpers/read-sas.R` (haven); no export step
- `data/input/structural_panel.csv` — uploaded; plan attributes, Plan Finder rank, parent footprint, agency counts
- `data/input/plan_county_benefits.zip` — uploaded; PBP cost sharing per (plan, county, year), read without unzipping

## Checkpoints (`data/output/`)

- `bene_cost_sharing.csv` — script 0
- `bene_choice_panel.csv` — script 1

## Outputs (`results/vrdc/`)

```
sample_flow.csv          bene-years remaining after each sample restriction (scripts 1-2)
start_utility.csv        full-consideration conditional logit used as the utility start
gradient_check.csv       analytic vs numerical gradient on 200 beneficiaries
theta_progress.csv       optimizer progress (resume file)
theta_hat.csv            estimates, free coordinates, bounds, bound flags
theta_hat_status.csv     convergence, gradient norms, evaluations, minutes
fit_search.csv           action shares, observed vs predicted
fit_choice.csv           choice shares at the observed profile, observed vs predicted
hessian_columns.csv      Hessian columns (resume file)
standard_errors.csv      estimates with clustered and iid sandwich SEs
se_status.csv            PSUs, strata, singleton strata, df, rank of J, min eigenvalue of H
eigen.csv                three weakest directions of the scaled Hessian
counterfactual.csv       one row per scenario (resume file)
steering_summary.csv     distribution of Phi ratios over dominance pairs
```

Every exported table is an aggregate over at least 11 beneficiary-years.

## Resume files

Delete `theta_progress.csv`, `hessian_columns.csv`, and `counterfactual.csv` whenever the sample or the model data change. Script 6 stops if the objective stored in `hessian_columns.csv` no longer matches `theta_hat.csv`.

## Sample restrictions

Script 1: linked MCBS-MBSF record, full-year Parts A and B, no ESRD, active shopper, non-missing county, income, and education; drop bene-years with more than one year of MA tenure and no observed prior-year plan; chosen plan in the public choice set. Script 2: exactly one chosen plan, positive full-sample weight.

## Variable provenance

MCBS variable names are verified against the 2015-2018 LDS codebooks (`background/codebooks/`); year-conditional renames are resolved in `code/data-build/vrdc/2-extract-mcbs.sas`. Full mapping in `notes/data.md`.
