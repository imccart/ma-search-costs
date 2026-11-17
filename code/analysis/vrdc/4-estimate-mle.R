# ------------------------------------------------------------------
# Title:        Estimate MLE
# Description:  Maximum likelihood estimates of the search and choice model
# Author:       Ian McCarthy
# Date Created: 6/23/26
# Date Updated: 11/2/26
# ------------------------------------------------------------------

progress_path <- "results/vrdc/theta_progress.csv"

# Bounds in free coordinates
lo <- setNames(rep(-10, n_theta), free_names)
hi <- setNames(rep(10, n_theta), free_names)
lo[c("alpha_prem", "alpha_oop")] <- .01
log_coords <- grep("^log_", free_names, value = TRUE)
lo[log_coords] <- -6
hi[log_coords] <- 3
hi["log_b1"] <- 1.5
lo[c("logit_lambda_PF", "logit_lambda_B")] <- -8
hi[c("logit_lambda_PF", "logit_lambda_B")] <- 8
lo["b0"] <- -8
hi["b0"] <- 4

if (!file.exists(progress_path)) {
  # Starting values for utility: conditional logit with every option considered
  cl_pair <- md$src$pair
  cl_X <- cl_pair[, utility_design(prem, oop, star, has_pd, category, parent, is_tm, is_inc,
                                   dental, eyewear, hearing)]
  cl_g <- cl_pair[, iy]
  cl_w <- md$src$iy[, w]
  cl_ch <- cl_pair[, which(is_chosen)]
  cl_fit <- optim(
    setNames(c(.5, .5, rep(0, length(utility_names) - 2)), utility_names),
    function(u) {
      v <- drop(cl_X %*% u)
      -sum(cl_w * (v[cl_ch] - log(rowsum(exp(v), cl_g)[, 1]))) / sum(cl_w)
    },
    function(u) {
      ev <- exp(drop(cl_X %*% u))
      p <- ev / rowsum(ev, cl_g)[cl_g, 1]
      -colSums(cl_w * (cl_X[cl_ch, , drop = FALSE] - rowsum(p * cl_X, cl_g))) / sum(cl_w)
    },
    method = "L-BFGS-B", lower = c(.01, .01, rep(-Inf, length(utility_names) - 2)),
    control = list(maxit = 500L, factr = 1e5))
  fwrite(data.table(parameter = utility_names, estimate = cl_fit$par,
                    convergence = cl_fit$convergence),
         "results/vrdc/start_utility.csv")
  stopifnot(cl_fit$convergence == 0)

  # Starting values for everything else
  theta_start <- c(
    cl_fit$par,
    gamma_0 = 0, setNames(rep(0, 9), gamma_names[-1]), sigma_alpha = 1,
    kappa_web = 1, kappa_phone = 1, kappa_book1 = 1, kappa_book2 = 1,
    omega_web = 1, omega_phone = 1, omega_book1 = 1, omega_book2 = 2,
    b0 = 0, b1 = .5, lambda_PF = .5, lambda_B = .5, sigma_p = 1)[theta_names]
  phi <- setNames(to_free(theta_start), free_names)
  stage_start <- "search"

  # Gradient check on 200 beneficiaries
  set.seed(20261030L)
  md_sub <- subset_model_data(md, sample(md$src$iy[, unique(bene_id)], 200L))
  g_analytic <- loglik(phi, md_sub)$gradient
  g_numeric <- grad(function(p) loglik(setNames(p, free_names), md_sub)$value, unname(phi))
  gc_tab <- data.table(parameter = free_names, analytic = g_analytic, numeric = g_numeric,
                       scaled_diff = abs(g_analytic - g_numeric) / pmax(1, abs(g_numeric)))
  fwrite(gc_tab, "results/vrdc/gradient_check.csv")
  stopifnot(gc_tab[, max(scaled_diff)] < 1e-5)
  rm(md_sub)
} else {
  prog <- fread(progress_path)
  phi <- prog[, setNames(free_estimate, parameter)][free_names]
  stage_start <- prog[1, stage]
}

cache_p <- NULL
cache_result <- NULL
evaluations <- 0L
t0 <- Sys.time()

# Search and consideration parameters with utility fixed, then all parameters
for (stage in c("search", "joint")[match(stage_start, c("search", "joint")):2]) {
  active <- if (stage == "search") which(!free_names %in% utility_names) else seq_len(n_theta)
  evaluate <- function(p) {
    if (is.null(cache_p) || !identical(p, cache_p)) {
      full_p <- phi
      full_p[active] <- p
      cache_result <<- loglik(full_p, md)
      cache_p <<- p
      evaluations <<- evaluations + 1L
    }
    cache_result
  }
  cache_p <- NULL
  converged <- FALSE
  round <- 0L
  while (!converged && round < 40L) {
    round <- round + 1L
    fit <- optim(phi[active], function(p) evaluate(p)$value,
                 function(p) evaluate(p)$gradient[active],
                 method = "L-BFGS-B", lower = lo[active], upper = hi[active],
                 control = list(maxit = 50L, factr = 1e7, pgtol = 1e-5))
    phi[active] <- fit$par
    converged <- fit$convergence == 0
    fwrite(data.table(parameter = free_names, free_estimate = phi, stage = stage),
           progress_path)
    cat(sprintf("%s round %d: objective %.8f, evaluations %d, %s\n", stage, round,
                fit$value, evaluations, fit$message))
    flush.console()
  }
}

final <- loglik(phi, md)
projected <- phi - pmin(hi, pmax(lo, phi - final$gradient))
bound <- abs(phi - lo) < 1e-5 | abs(phi - hi) < 1e-5

fwrite(data.table(parameter = theta_names, estimate = to_struct(phi),
                  free_parameter = free_names, free_estimate = phi,
                  lower = lo, upper = hi, bound_hit = bound),
       "results/vrdc/theta_hat.csv")
fwrite(data.table(converged = converged, rounds = round, evaluations = evaluations,
                  objective = final$value, max_gradient = max(abs(final$gradient)),
                  max_projected_gradient = max(abs(projected)), bounds_hit = sum(bound),
                  minutes = as.numeric(difftime(Sys.time(), t0, units = "mins")),
                  message = fit$message),
       "results/vrdc/theta_hat_status.csv")
