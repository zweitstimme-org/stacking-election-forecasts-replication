#!/usr/bin/env Rscript
# Custom brms family and Stan functions for the long-form Dirichlet likelihood.
# Source after setup.R (requires brms). Used by 04_estimation.R / 04b.
#
# Data layout: long party rows within each election; vint(Ke) gives the party
# count so Stan can segment the simplex. brms dispatches log_lik_dirichlet_long
# by family name for LOO / WAIC (brms ≥ 2.x naming convention).
#

# --- Custom brms family ---
# Log link: concentration α = exp(η). A common intercept scales precision
# ψ = sum(α) and cancels in the mean; there is no separate precision dpar.
dirichlet_long <- custom_family(
  "dirichlet_long",
  dpars = c("mu"),
  links = c("log"),
  lb = c(0), ub = c(NA),
  type = "real",
  vars = "vint1",
  loop = FALSE
)

# --- Stan functions injected via stanvars ---
stan_funs <- "
  real dirichlet_long_lpdf(vector y, vector mu, array[] int K) {
    int pos = 1;
    real log_lik_sum = 0;
    while (pos <= size(y)) {
      log_lik_sum += dirichlet_lpdf(segment(y, pos, K[pos]) | segment(mu, pos, K[pos]));
      pos += K[pos];
    }
    return log_lik_sum;
  }
  real dirichlet_long_rng(real shape1, real shape2) {
    return beta_rng(shape1, shape2);
  }
"

stanvars <- stanvar(scode = stan_funs, block = "functions")

# --- Log-likelihood (used by brms for loo/waic) ---
log_lik_dirichlet_long <- function(i, prep) {
  Ke <- prep$data$vint1

  pos <- 1; k <- 1
  sel_idx <- list()
  while (pos <= length(Ke)) {
    sel_idx[[k]] <- pos:(pos + Ke[pos] - 1)
    pos <- pos + Ke[pos]
    k <- k + 1
  }

  list_index <- which(sapply(sel_idx, function(x) i %in% x))

  mu <- brms::get_dpar(prep, "mu", i = sel_idx[[list_index]])
  if (!is.matrix(mu)) mu <- as.matrix(mu)

  Y <- prep$data$Y[sel_idx[[list_index]]]

  ddirichlet(Y, mu, log = TRUE)
}

# --- Posterior predictive draws ---
posterior_predict_dirichlet_long <- function(i, prep, ...) {
  Ke <- prep$data$vint1

  pos <- 1; k <- 1
  sel_idx <- list()
  while (pos <= length(Ke)) {
    sel_idx[[k]] <- pos:(pos + Ke[pos] - 1)
    pos <- pos + Ke[pos]
    k <- k + 1
  }

  list_index <- which(sapply(sel_idx, function(x) i %in% x))
  pos_index  <- which(sel_idx[[list_index]] == i)

  mu     <- brms::get_dpar(prep, "mu", i = sel_idx[[list_index]])
  shape1 <- mu[, pos_index]
  shape2 <- apply(mu[, -pos_index], 1, sum)

  dirichlet_long_rng(shape1, shape2)
}

# --- Convenience wrapper for brm() ---
brm_dirich <- function(formula, data, stanvars = stanvars, family = dirichlet_long,
                       chains = 4, iter = 1000, warmup = 500, seed = 123, ...) {
  brm(
    formula  = formula,
    data     = data,
    stanvars = stanvars,
    family   = family,
    chains   = chains,
    iter     = iter,
    warmup   = warmup,
    seed     = seed,
    ...
  )
}
