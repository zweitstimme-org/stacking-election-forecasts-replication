# Bayesian stacking weights (shared by app_us/ and app_germany/).
#
# Stacking likelihood (Geweke & Amisano 2011; Yao et al. 2018):
#   p(y | w) = prod_e sum_k w_k p_{k,e}(y_e)
# Prior: w ~ Dirichlet(alpha * 1_K). Bayesian stacking reports the posterior
# mean E[w | y] (cf. Yao, Pirs, Vehtari & Gelman 2022, complete pooling).
# With alpha = 1 the posterior mode is plain stacking.
#
# Computation: self-normalised importance sampling with the prior as proposal.

#' @param LP     matrix (elections x K) of log pointwise predictive densities.
#' @param alpha  Dirichlet concentration (scalar), fixed at 1 in the paper.
#' @param n      number of prior draws.
#' @param seed   RNG seed (local; the global RNG state and RNG kind are restored,
#'               and a previously unseeded session stays unseeded).
#' @return list(weights = named numeric K, ess = effective sample size,
#'              n = n, alpha = alpha)
bayes_stacking_weights <- function(LP, alpha = 1, n = 2e5, seed = 20261210) {
  LP <- as.matrix(LP)
  K <- ncol(LP)
  if (K < 2L) stop("Need at least two models.")
  if (any(!is.finite(LP))) stop("LP must be finite.")

  old_kind <- RNGkind()
  old_seed <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
    get(".Random.seed", envir = globalenv(), inherits = FALSE) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (!is.null(old_seed)) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  }, add = TRUE)
  set.seed(seed)

  # Dirichlet(alpha) draws via normalised gammas
  G <- matrix(stats::rgamma(n * K, shape = alpha, rate = 1), nrow = n, ncol = K)
  # Guard for very small alpha: all-zero gamma rows (underflow) cannot be
  # normalised; drop them (they have prior probability ~ 0).
  G <- G[rowSums(G) > 0, , drop = FALSE]
  if (nrow(G) < n) warning(sprintf("bayes_stacking_weights: dropped %d degenerate prior draws", n - nrow(G)))
  W <- G / rowSums(G)

  # log p(y | w) for every draw: sum_e log sum_k w_k exp(LP[e, k])
  m <- apply(LP, 1L, max)                          # stabiliser per election
  D <- exp(sweep(LP, 1L, m, "-"))                 # E x K
  loglik <- as.numeric(log(W %*% t(D)) %*% rep(1, nrow(LP))) + sum(m)
  # W %*% t(D) can be exactly 0 for a draw that puts (numerically) all weight on
  # models with zero density; such draws get zero importance weight.
  loglik[is.nan(loglik)] <- -Inf
  if (!any(is.finite(loglik))) stop("No prior draw has finite likelihood.")

  lw <- loglik - max(loglik)
  iw <- exp(lw)
  iw <- iw / sum(iw)
  stopifnot(all(is.finite(iw)))

  w_mean <- as.numeric(crossprod(iw, W))
  names(w_mean) <- colnames(LP)
  list(weights = w_mean, ess = 1 / sum(iw^2), n = nrow(W), alpha = alpha)
}
