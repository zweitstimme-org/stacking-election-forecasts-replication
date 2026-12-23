# Plain (log-score) stacking weights with a fully converged optimiser
# (shared by app_us/ and app_germany/).
#
#   maximise  F(w) = sum_e log sum_k w_k exp(LP[e, k])   over the simplex.
#
# F is concave, so every local maximum is global, but with few elections the
# objective is very flat near a face of the simplex and loo::stacking_weights()
# (constrOptim, default tolerances) can stop early; its answer then depends on
# column order and on 1e-16 perturbations of the input (review_code.md, I1).
#
# Algorithm: (1) EM / multiplicative updates w_k <- w_k * g_k / N, which
# increase F monotonically from the interior; (2) active-set Newton on the face
# found by EM (equality-constrained, step-halving, coordinates that hit zero are
# dropped); (3) KKT check: inactive models must satisfy g_k <= N; violators are
# re-activated and (2) repeats. Converged means the KKT conditions hold to
# `tol`: |g_k / N - 1| <= tol on the support and g_k / N <= 1 + tol off it.
# Weights below `zero_tol` are set to zero (they cannot change any score).

#' @param LP  matrix (elections x K) of log pointwise predictive densities.
#' @return named numeric K weight vector; attributes `objective`,
#'   `kkt_violation`, `converged`.
stacking_weights_opt <- function(LP, tol = 1e-10, zero_tol = 1e-9,
                                 em_iter = 2000L, max_outer = 50L) {
  LP <- as.matrix(LP)
  K <- ncol(LP); N <- nrow(LP)
  if (K < 2L) stop("Need at least two models.")
  if (any(!is.finite(LP))) stop("LP must be finite.")
  m <- apply(LP, 1L, max)
  D <- exp(LP - m)                                   # N x K, max 1 per row
  obj  <- function(w) sum(log(drop(D %*% w))) + sum(m)
  grad <- function(w) drop(crossprod(D, 1 / drop(D %*% w)))   # g_k

  # (1) EM from the barycentre
  w <- rep(1 / K, K)
  for (it in seq_len(em_iter)) {
    w_new <- w * grad(w) / N
    w_new <- w_new / sum(w_new)
    if (max(abs(w_new - w)) < 1e-14) { w <- w_new; break }
    w <- w_new
  }

  # (2)+(3) active-set Newton with KKT re-activation
  newton_face <- function(w, S) {
    for (it in 1:200) {
      s <- drop(D %*% w)
      g <- drop(crossprod(D, 1 / s))
      H <- -crossprod(D[, S, drop = FALSE] / s)                # |S| x |S|, NSD
      nS <- length(S)
      if (nS == 1L) break
      # null-space basis of 1' d = 0
      Z <- rbind(diag(nS - 1L), -1)
      Hr <- crossprod(Z, H %*% Z)
      gr <- crossprod(Z, g[S])
      # regularised Newton on the reduced (concave) problem
      ev <- eigen(Hr, symmetric = TRUE)
      lam <- pmin(ev$values, -1e-12 * max(1, max(abs(ev$values))))
      dr <- -ev$vectors %*% ((crossprod(ev$vectors, gr)) / lam)
      d <- drop(Z %*% dr)
      if (max(abs(d)) < 1e-15) break
      # largest feasible step
      neg <- d < 0
      tmax <- if (any(neg)) min(1, min(-w[S][neg] / d[neg])) else 1
      f0 <- obj(w); t <- tmax; improved <- FALSE
      for (ls in 1:60) {
        w_try <- w; w_try[S] <- pmax(w[S] + t * d, 0)
        w_try <- w_try / sum(w_try)
        if (obj(w_try) >= f0 - 1e-15) { improved <- TRUE; break }
        t <- t / 2
      }
      if (!improved) break
      w <- w_try
      drop_k <- S[w[S] <= zero_tol]
      if (length(drop_k)) { w[drop_k] <- 0; w <- w / sum(w); S <- setdiff(S, drop_k) }
      if (abs(obj(w) - f0) < 1e-15 && t == tmax && max(abs(t * d)) < 1e-13) break
    }
    list(w = w, S = S)
  }

  w[w <= zero_tol] <- 0; w <- w / sum(w)
  S <- which(w > 0)
  for (outer in seq_len(max_outer)) {
    r <- newton_face(w, S); w <- r$w; S <- r$S
    g <- grad(w) / N
    off <- setdiff(seq_len(K), S)
    viol <- off[g[off] > 1 + tol]
    if (!length(viol)) break
    k <- viol[which.max(g[viol])]
    # re-activate with a small step along the ascent direction e_k - w
    eps <- 1e-6
    w <- (1 - eps) * w; w[k] <- w[k] + eps
    S <- sort(c(S, k))
  }
  w[w <= zero_tol] <- 0; w <- w / sum(w)
  g <- grad(w) / N
  kkt <- max(c(abs(g[w > 0] - 1), pmax(g[w == 0] - 1, 0)))
  names(w) <- colnames(LP)
  attr(w, "objective") <- obj(w)
  attr(w, "kkt_violation") <- kkt
  attr(w, "converged") <- kkt <= 1e-6
  w
}
