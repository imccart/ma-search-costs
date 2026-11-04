# ------------------------------------------------------------------
# Title:        Model search
# Description:  Search profiles and inclusion probabilities
# Author:       Ian McCarthy
# Date Created: 10/30/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

search_profiles <- function() {
  g <- expand.grid(info = 0:1, web = 0:1, phone = 0:1, book = 0:2)
  act <- cbind(
    info  = g$info,
    web   = g$web,
    phone = g$phone,
    book1 = as.numeric(g$book == 1),
    book2 = as.numeric(g$book == 2)
  )
  list(levels = g, act = act, R = g$web)
}

profile_index <- function(info, web, phone, book) {
  as.integer(1 + info + 2 * web + 4 * phone + 8 * book)
}

# Probability that a plan enters the consideration set (product form).
inclusion_prob <- function(s, R, pf, b, lambda_PF, lambda_B) {
  1 - (1 - s) * (1 - lambda_PF * pf * R) * (1 - lambda_B * b)
}
