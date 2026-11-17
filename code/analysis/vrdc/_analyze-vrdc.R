# ------------------------------------------------------------------
# Title:        Analyze VRDC
# Description:  Run the structural estimation on the VRDC seat
# Author:       Ian McCarthy
# Date Created: 5/3/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

# Preliminaries
library(tidyverse)
library(haven)
library(data.table)
library(numDeriv)
dir.create("results/vrdc", recursive = TRUE, showWarnings = FALSE)


# Helpers
source("analysis/helpers/read-sas.R")
source("analysis/helpers/theta.R")
source("analysis/helpers/quadrature.R")
source("analysis/helpers/model-utility.R")
source("analysis/helpers/model-search.R")
source("analysis/helpers/model-choice.R")
source("analysis/helpers/model-data.R")
source("analysis/helpers/model-loglik.R")


# Steps
source("analysis/0-project-bene-cost-sharing.R")   # bene-specific expected cost
source("analysis/1-build-bene-choice-panel.R")     # bene x plan checkpoint
source("analysis/2-load-estimation-panel.R")       # bcp, bene
source("analysis/3-build-model-data.R")            # md
source("analysis/4-estimate-mle.R")                # theta_hat
source("analysis/5-fit-diagnostics.R")             # observed vs predicted
source("analysis/6-standard-errors.R")             # clustered sandwich SEs
source("analysis/7-counterfactual.R")              # counterfactuals, steering
source("analysis/8-search-cost-check.R")           # search cost paid vs perceived gain
