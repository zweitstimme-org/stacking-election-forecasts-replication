# Shared helpers for Germany Dirichlet LFO estimation (04_estimation.R, 04b_L_robustness.R).
#
# LFO design:
#   Elections ordered chronologically. For i = L … (N-1), train on elecs[1:i],
#   hold out elecs[i+1]. So L is a *minimum training length*, not "first OOS index".
#   With N=20 and L=10 → 10 holdouts (elecs 11…20).
#
# Stacking / Pseudo-BMA / WAIC / WoC (per lead):
#   Build a 2-column LPD matrix (fund, poll-at-lead) over *all* LFO holdouts and
#   call loo::stacking_weights() / pseudobma_weights(). No US-style eval-year
#   filter (always exactly two models). Weights are therefore global within each
#   lead. WoC uses one pooled-panel EBMA fit per party, then averages parties
#   (R/de_ebma_woc.R).
#
# Log-lik: brms::log_lik for Dirichlet-long returns identical election-level
# values in every party column; we keep column 1 only for weighting/ELPD.
#
# Predictions: Dirichlet draws from exp(linpred); intervals are 5/6 posterior
# predictive (ci_5_6), matching Erfort et al. Electoral Studies Fig. 5.

# 5/6 credible interval (matches Erfort et al. Electoral Studies Fig. 5)
ci_5_6 <- c(1 / 12, 11 / 12)

extract_lfo_coefs <- function(fit) {
  fe <- brms::fixef(fit)
  data.frame(
    param    = rownames(fe),
    estimate = fe[, "Estimate"],
    se       = fe[, "Est.Error"],
    q025     = fe[, "Q2.5"],
    q975     = fe[, "Q97.5"],
    stringsAsFactors = FALSE
  )
}

extract_lfo_coef_draws_long <- function(fit, election, lead = NA_integer_, model) {
  mat <- brms::fixef(fit, summary = FALSE)
  if (is.null(dim(mat))) {
    mat <- matrix(mat, nrow = length(mat), dimnames = list(NULL, "Intercept"))
  }
  df <- as.data.frame(mat)
  df$.draw <- seq_len(nrow(df))
  tidyr::pivot_longer(df, - .draw, names_to = "param", values_to = "value") %>%
    dplyr::mutate(
      election = as.character(election),
      lead     = lead,
      model    = model
    )
}

rdirichlet_draw <- function(alpha) {
  x <- stats::rgamma(length(alpha), shape = alpha, rate = 1)
  x / sum(x)
}

# Posterior predictive vote shares: one Dirichlet draw per MCMC draw (joint over parties).
# Intervals are 5/6 posterior predictive (not linpred/parameter-only).
# `seed` fixes the Dirichlet draws so RMSE, EBMA weights, and intervals replicate.
compute_pred_shares <- function(fit, newdata, seed = NULL) {
  tryCatch({
    eta <- brms::posterior_linpred(fit, newdata = newdata, transform = FALSE)
    mu  <- exp(eta)
    S   <- nrow(mu)
    K   <- nrow(newdata)
    parties <- newdata$party

    if (!is.null(seed)) set.seed(as.integer(seed))
    pred_draws <- matrix(NA_real_, nrow = S, ncol = K,
                         dimnames = list(NULL, parties))
    for (s in seq_len(S)) {
      pred_draws[s, ] <- rdirichlet_draw(mu[s, ])
    }

    shares <- data.frame(
      party     = parties,
      observed  = newdata$voteshare,
      predicted = colMeans(pred_draws),
      pred_lo   = apply(pred_draws, 2, stats::quantile, probs = ci_5_6[1]),
      pred_hi   = apply(pred_draws, 2, stats::quantile, probs = ci_5_6[2]),
      stringsAsFactors = FALSE
    )
    list(shares = shares, draws = pred_draws)
  }, error = function(e) {
    shares <- data.frame(
      party = newdata$party, observed = newdata$voteshare,
      predicted = rep(NA_real_, nrow(newdata)),
      pred_lo   = rep(NA_real_, nrow(newdata)),
      pred_hi   = rep(NA_real_, nrow(newdata)),
      stringsAsFactors = FALSE
    )
    list(shares = shares, draws = NULL)
  })
}

elpd_calc <- function(ll_list) {
  sum(apply(do.call(cbind, ll_list), 2, log_mean_exp))
}

#' Run sequential LFO refits, weights, and save tagged outputs.
#'
#' @param L Minimum number of training elections; first holdout is elecs[L+1].
#' @param dat_cbn Combined model data from 03_prepare_model_data.R.
#' @param desired_leads Forecast lead days before election.
#' @param out_dir Directory for RDS/CSV outputs.
#' @param tag Optional filename suffix (e.g. "_L8"); default "" for main pipeline.
#' @param brm_fund_model Pre-compiled fundamental brms model.
#' @param brm_poll_model_list Pre-compiled poll brms models (one per lead).
run_de_lfo <- function(L,
                       dat_cbn,
                       desired_leads,
                       out_dir = "output/mdl_est",
                       tag = "",
                       brm_fund_model,
                       brm_poll_model_list,
                       iter = 1000,
                       warmup = 500,
                       chains = 4,
                       seed = 123) {
  elecs <- sort(unique(dat_cbn$election))
  N     <- length(elecs)
  n_lfo <- N - L
  if (n_lfo < 1) stop("Need N > L; got N=", N, " L=", L)

  elec_nam <- paste("election", elecs[(L + 1):N], sep = "_")
  lead_nam <- paste("lead", desired_leads, sep = "_")

  loglik_fund <- setNames(vector("list", length(elec_nam)), elec_nam)
  loglik_poll <- setNames(
    lapply(seq_along(lead_nam), function(x) setNames(vector("list", length(elec_nam)), elec_nam)),
    lead_nam
  )
  pred_fund <- setNames(vector("list", length(elec_nam)), elec_nam)
  pred_poll <- setNames(
    lapply(seq_along(lead_nam), function(x) setNames(vector("list", length(elec_nam)), elec_nam)),
    lead_nam
  )
  draws_fund <- setNames(vector("list", length(elec_nam)), elec_nam)
  draws_poll <- setNames(
    lapply(seq_along(lead_nam), function(x) setNames(vector("list", length(elec_nam)), elec_nam)),
    lead_nam
  )
  coef_fund <- setNames(vector("list", length(elec_nam)), elec_nam)
  coef_poll <- setNames(
    lapply(seq_along(lead_nam), function(x) setNames(vector("list", length(elec_nam)), elec_nam)),
    lead_nam
  )
  coef_draws_rows <- list()

  # --- Expanding-window LFO ----------------------------------------------------
  idx <- 1
  for (i in L:(N - 1)) {
    oos_elec <- elecs[i + 1]
    message(sprintf("[%s] LFO %d/%d — hold-out: %s  (training on %d elections, L=%d)",
                    format(Sys.time(), "%H:%M:%S"), idx, n_lfo, oos_elec, i, L))

    df_past <- dplyr::filter(dat_cbn, election %in% elecs[1:i])
    df_oos  <- dplyr::filter(dat_cbn, election %in% elecs[i + 1])

    message(sprintf("  [%s]   model: fundamental", format(Sys.time(), "%H:%M:%S")))
    fit_fund <- update(brm_fund_model, newdata = df_past, recompile = FALSE)
    loglik_fund[[elec_nam[idx]]] <- brms::log_lik(fit_fund, newdata = df_oos)
    out_f <- compute_pred_shares(
      fit_fund, df_oos,
      seed = seed + as.integer(oos_elec)
    )
    pred_fund[[elec_nam[idx]]] <- out_f$shares
    draws_fund[[elec_nam[idx]]] <- out_f$draws
    coef_fund[[elec_nam[idx]]]   <- extract_lfo_coefs(fit_fund)
    coef_draws_rows[[length(coef_draws_rows) + 1]] <- extract_lfo_coef_draws_long(
      fit_fund, sub("election_", "", elec_nam[idx]), NA_integer_, "Fundamental"
    )

    for (l in seq_along(desired_leads)) {
      message(sprintf("  [%s]   model: poll lead %d (%d/%d)",
                      format(Sys.time(), "%H:%M:%S"), desired_leads[l], l, length(desired_leads)))
      fit_poll <- update(brm_poll_model_list[[l]], newdata = df_past, recompile = FALSE)
      loglik_poll[[lead_nam[l]]][[elec_nam[idx]]] <- brms::log_lik(fit_poll, newdata = df_oos)
      out_p <- compute_pred_shares(
        fit_poll, df_oos,
        seed = seed + as.integer(oos_elec) + as.integer(desired_leads[l])
      )
      pred_poll[[lead_nam[l]]][[elec_nam[idx]]] <- out_p$shares
      draws_poll[[lead_nam[l]]][[elec_nam[idx]]] <- out_p$draws
      coef_poll[[lead_nam[l]]][[elec_nam[idx]]]   <- extract_lfo_coefs(fit_poll)
      coef_draws_rows[[length(coef_draws_rows) + 1]] <- extract_lfo_coef_draws_long(
        fit_poll, sub("election_", "", elec_nam[idx]), desired_leads[l], "Poll-based"
      )
    }

    idx <- idx + 1
  }

  # Column 1 only: Dirichlet-long log_lik is election-level (same across parties).
  loglik_fund_vec <- lapply(loglik_fund, `[`, , 1)
  loglik_poll_vec <- lapply(loglik_poll, function(lst) lapply(lst, `[`, , 1))

  exact_elpd_fund <- c(ELPD_fund = elpd_calc(loglik_fund_vec))
  exact_elpd_poll <- vapply(loglik_poll_vec, elpd_calc, numeric(1))
  names(exact_elpd_poll) <- paste("ELPD_poll", lead_nam, sep = "_")

  lpd_fund_pt <- vapply(loglik_fund_vec, log_mean_exp, numeric(1))

  # --- Per-lead combiner weights on the full LFO panel -------------------------
  weights_by_lead <- lapply(lead_nam, function(ln) {
    lpd_poll_pt <- vapply(loglik_poll_vec[[ln]], log_mean_exp, numeric(1))
    lpd_mat <- cbind(fund = lpd_fund_pt, poll = lpd_poll_pt)

    # WAIC-lfo proxy: elpd ≈ sum_i (lpd_i - Var_s(log_lik_{i,s}))
    ll_f     <- do.call(cbind, loglik_fund_vec)
    ll_p     <- do.call(cbind, loglik_poll_vec[[ln]])
    waic_tot <- c(
      sum(apply(ll_f, 2, log_mean_exp) - apply(ll_f, 2, var)),
      sum(apply(ll_p, 2, log_mean_exp) - apply(ll_p, 2, var))
    )
    waic_w <- exp(waic_tot - max(waic_tot)); waic_w <- waic_w / sum(waic_w)

    list(
      stacking     = as.numeric(loo::stacking_weights(lpd_mat)),
      pseudobma    = as.numeric(loo::pseudobma_weights(lpd_mat, BB = FALSE)),
      pseudobma_bb = {
        set.seed(seed)  # Bayesian bootstrap: reproducible across runs
        as.numeric(loo::pseudobma_weights(lpd_mat, BB = TRUE))
      },
      waic         = as.numeric(waic_w),
      equal        = c(0.5, 0.5)
    )
  })
  names(weights_by_lead) <- lead_nam

  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)

  saveRDS(loglik_fund,     file.path(out_dir, paste0("de_loglik_fund", tag, ".rds")))
  saveRDS(loglik_poll,     file.path(out_dir, paste0("de_loglik_poll", tag, ".rds")))
  saveRDS(pred_fund,       file.path(out_dir, paste0("de_pred_fund", tag, ".rds")))
  saveRDS(pred_poll,       file.path(out_dir, paste0("de_pred_poll", tag, ".rds")))
  saveRDS(draws_fund,      file.path(out_dir, paste0("de_pred_draws_fund", tag, ".rds")))
  saveRDS(draws_poll,      file.path(out_dir, paste0("de_pred_draws_poll", tag, ".rds")))
  saveRDS(coef_fund,       file.path(out_dir, paste0("de_coef_fund", tag, ".rds")))
  saveRDS(coef_poll,       file.path(out_dir, paste0("de_coef_poll", tag, ".rds")))
  saveRDS(dplyr::bind_rows(coef_draws_rows),
          file.path(out_dir, paste0("de_coef_draws", tag, ".rds")))

  # EBMA wisdom-of-crowds (fixed c=0.05); updates weights_by_lead and saves both RDS.
  if (file.exists("R/de_ebma_woc.R")) {
    source("R/de_ebma_woc.R", local = TRUE)
    message("Computing EBMA wisdom-of-crowds weights (c=0.05) per lead ...")
    woc_out <- compute_de_woc_weights_by_lead(
      pred_fund       = pred_fund,
      pred_poll       = pred_poll,
      weights_by_lead = weights_by_lead,
      const           = 0.05,
      out_dir         = out_dir,
      tag             = tag,
      verbose         = TRUE
    )
    weights_by_lead <- woc_out$weights_by_lead
  } else {
    saveRDS(weights_by_lead, file.path(out_dir, paste0("de_weights_by_lead", tag, ".rds")))
  }

  elpd_tbl <- data.frame(
    model = c("fundamental", lead_nam),
    elpd  = c(exact_elpd_fund, exact_elpd_poll),
    L     = L
  )
  readr::write_csv(elpd_tbl, file.path(out_dir, paste0("de_elpd_by_model", tag, ".csv")))

  list(
    L = L,
    loglik_fund = loglik_fund,
    loglik_poll = loglik_poll,
    weights_by_lead = weights_by_lead,
    pred_fund = pred_fund,
    pred_poll = pred_poll,
    coef_fund = coef_fund,
    coef_poll = coef_poll,
    elpd_tbl = elpd_tbl
  )
}
