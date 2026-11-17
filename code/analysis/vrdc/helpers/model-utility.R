# ------------------------------------------------------------------
# Title:        Model utility
# Description:  Utility regressors for each option
# Author:       Ian McCarthy
# Date Created: 10/30/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

utility_design <- function(prem, oop, star, has_pd, category, parent, is_tm, is_inc,
                           dental, eyewear, hearing) {
  ma <- as.numeric(!is_tm)
  star0 <- ifelse(is.na(star), 0, star - 3.5)
  pd <- ifelse(is.na(has_pd), 0, as.numeric(has_pd))
  cat <- as.character(category)
  ins <- sapply(insurer_dummies, function(org) ma * (!is.na(parent) & parent == org))
  ins <- matrix(ins, ncol = length(insurer_dummies), dimnames = list(NULL, names(insurer_dummies)))
  cbind(
    alpha_prem = -prem / 1000,
    alpha_oop  = -oop / 1000,
    beta       = ma * star0,
    xi_TM      = as.numeric(is_tm),
    psi        = as.numeric(is_inc),
    delta_PD   = ma * pd,
    cat_PPO    = ma * (!is.na(cat) & cat == "PPO"),
    cat_PFFS   = ma * (!is.na(cat) & cat == "PFFS"),
    dental     = ma * dental,
    eyewear    = ma * eyewear,
    hearing    = ma * hearing,
    ins
  )
}
