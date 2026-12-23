# Germany combiner weights per forecast lead under two evaluation designs.
#
# Restored from commit d471bc4 (removed in 2ba45c5) and extended for the
# Bayesian-stacking revision. No brms refit: inputs are the stored LFO
# log-lik / point-prediction RDS written by run_de_lfo().
#
# Designs (both score the SAME elections: holdouts with >= `min_prior`
# earlier LFO holdouts, e.g. 2005-2025 at L = 10):
#   expanding  weights for election e are fit only on LFO holdouts before e
#              (out of sample at both stages; main evaluation)
#   pooled     weights fit once per lead on the SCORED elections and scored on
#              the same elections (in-sample description; plain stacking is an
#              upper bound by construction, as in the US application)
#
# Combiners (two models: fundamentals vs poll-at-lead):
#   bayes_stacking    posterior mean under Dirichlet(alpha = 1) prior
#                     (../R/bayesian_stacking.R; Yao et al. 2022)
#   stacking          log-score stacking (posterior mode at alpha = 1), fully
#                     converged optimiser stacking_weights_opt() (../R/stacking_optim.R)
#   wisdom_of_crowds  EBMA (c = 0.05): per-party EM fits on calibration point
#                     forecasts (ppt), party weight vectors averaged
#   pseudobma(_bb)    loo::pseudobma_weights (BB = FALSE / TRUE)
#   equal             1/2 - 1/2
#   best_so_far       all weight on the model with the higher calibration elpd
#
# Scores per (lead, election, method): mixture lpd log sum_k w_k p_k(y_e),
# and SSE of the mixture mean (exact: w_f * mean_f + w_p * mean_p).

DE_METHODS <- c(
  "bayes_stacking", "stacking", "wisdom_of_crowds", "pseudobma",
  "pseudobma_bb", "equal", "best_so_far"
)

DE_METHOD_LABELS <- c(
  bayes_stacking   = "Bayesian stacking",
  stacking         = "Stacking",
  wisdom_of_crowds = "EBMA (wisdom of crowds)",
  pseudobma        = "Pseudo-BMA",
  pseudobma_bb     = "Pseudo-BMA+",
  equal            = "Equal weights",
  best_so_far      = "Best model so far",
  poll             = "Poll-based",
  fundamental      = "Fundamental"
)

if (!exists("bayes_stacking_weights", mode = "function")) {
  source(file.path("..", "R", "bayesian_stacking.R"))
}
if (!exists("stacking_weights_opt", mode = "function")) {
  source(file.path("..", "R", "stacking_optim.R"))
}

.de_safe_weights <- function(fun, lpd_mat) {
  w <- tryCatch(as.numeric(suppressMessages(fun(lpd_mat))), error = function(e) NULL)
  if (is.null(w) || any(!is.finite(w)) || sum(w) <= 0) w <- rep(1 / ncol(lpd_mat), ncol(lpd_mat))
  w / sum(w)
}

# --- EBMA (US helper, sourced into a private env) ---------------------------
.de_exp_ebma_env <- new.env(parent = baseenv())

.de_fit_ebma <- function(...) {
  if (!exists("fit_ebma_woc_holdout", envir = .de_exp_ebma_env, inherits = FALSE)) {
    us_path <- normalizePath(file.path("..", "app_us", "R", "us_ebma_woc.R"), mustWork = FALSE)
    if (!file.exists(us_path)) stop("Missing US EBMA helper: ", us_path, call. = FALSE)
    sys.source(us_path, envir = .de_exp_ebma_env)
  }
  get("fit_ebma_woc_holdout", envir = .de_exp_ebma_env, inherits = FALSE)(...)
}

# EBMA weights from calibration elections `cal` at one lead (party-averaged).
.de_ebma_weights <- function(cal, pred_fund, pred_poll_ln, ebma_const) {
  model_names <- c("fundamental", "poll")
  parties <- sort(unique(unlist(lapply(pred_fund[cal], `[[`, "party"))))
  fits <- list()
  for (party in parties) {
    pred_cal <- matrix(NA_real_, length(cal), 2, dimnames = list(NULL, model_names))
    y_cal <- rep(NA_real_, length(cal))
    good <- TRUE
    for (i in seq_along(cal)) {
      pf <- pred_fund[[cal[i]]]
      pp <- pred_poll_ln[[cal[i]]]
      yf <- pf$predicted[pf$party == party]
      yp <- pp$predicted[pp$party == party]
      yo <- pf$observed[pf$party == party]
      if (length(yf) != 1L || length(yp) != 1L || length(yo) != 1L ||
          !all(is.finite(c(yf, yp, yo)))) { good <- FALSE; break }
      pred_cal[i, ] <- c(yf, yp) * 100
      y_cal[i] <- yo * 100
    }
    if (!good) next
    eb <- tryCatch(
      .de_fit_ebma(pred_cal = pred_cal, outcome_cal = y_cal,
                   pred_test = pred_cal[1, , drop = FALSE],
                   model_names = model_names, const = ebma_const),
      error = function(err) NULL
    )
    if (!is.null(eb)) fits[[party]] <- as.numeric(eb$weights)
  }
  if (!length(fits)) return(c(fundamental = 0.5, poll = 0.5))
  w <- colMeans(do.call(rbind, fits))
  stats::setNames(w / sum(w), model_names)
}

#' Fit all combiners on one calibration set.
#' @param lpd_mat calibration elections x (fundamental, poll)
.de_fit_combiners <- function(lpd_mat, w_ebma, seed, bs_alpha = 1,
                              bs_n = 2e5) {
  bs <- bayes_stacking_weights(lpd_mat, alpha = bs_alpha, n = bs_n, seed = seed)
  set.seed(seed)
  W <- rbind(
    bayes_stacking = bs$weights,
    stacking = {
      w <- stacking_weights_opt(lpd_mat)
      if (!isTRUE(attr(w, "converged")))
        warning(sprintf("stacking optimiser: KKT violation %.2e", attr(w, "kkt_violation")))
      as.numeric(w)
    },
    wisdom_of_crowds = w_ebma,
    pseudobma = .de_safe_weights(function(m) loo::pseudobma_weights(m, BB = FALSE), lpd_mat),
    pseudobma_bb = .de_safe_weights(function(m) loo::pseudobma_weights(m, BB = TRUE), lpd_mat),
    equal = c(0.5, 0.5),
    best_so_far = as.numeric(seq_len(2) == which.max(colSums(lpd_mat)))
  )
  colnames(W) <- c("fundamental", "poll")
  list(W = W[DE_METHODS, , drop = FALSE], bs_ess = bs$ess)
}

.elec_year <- function(nm) as.integer(sub(".*?([0-9]{4}).*", "\\1", nm))
.lead_day <- function(nm) as.integer(sub("^lead_", "", nm))

#' Election-level lpd tables from stored log-lik RDS.
de_lpd_tables <- function(loglik_fund, loglik_poll) {
  elecs <- names(loglik_fund)
  elecs <- elecs[order(.elec_year(elecs))]
  lme <- function(m) if (is.null(m)) NA_real_ else log_mean_exp(m[, 1])
  list(
    elecs = elecs,
    lpd_fund = vapply(loglik_fund[elecs], lme, numeric(1)),
    lpd_poll = lapply(loglik_poll, function(l) vapply(l[elecs], lme, numeric(1)))
  )
}

#' Weights + scores for all leads under both designs.
#'
#' @return list(weights, scores) long tibbles with columns
#'   design, lead, election, year, method, ...
compute_de_weights_designs <- function(loglik_fund, loglik_poll, pred_fund, pred_poll,
                                       min_prior = 4L, ebma_const = 0.05,
                                       designs = c("expanding", "pooled"),
                                       seed = 123L, verbose = TRUE) {
  tb <- de_lpd_tables(loglik_fund, loglik_poll)
  elecs <- tb$elecs
  score_rows <- list()
  weight_rows <- list()

  for (ln in names(loglik_poll)) {
    day <- .lead_day(ln)
    if (verbose) message(sprintf("  [%s] lead %d", format(Sys.time(), "%H:%M:%S"), day))
    lpd_poll <- tb$lpd_poll[[ln]]
    ok <- elecs[is.finite(tb$lpd_fund[elecs]) & is.finite(lpd_poll[elecs])]
    eval_e <- ok[vapply(ok, function(e) sum(.elec_year(ok) < .elec_year(e)) >= min_prior,
                        logical(1))]

    fits <- list()
    for (design in designs) {
      for (e in eval_e) {
        # expanding: earlier holdouts only; pooled: the scored elections themselves
        cal <- if (design == "expanding") ok[.elec_year(ok) < .elec_year(e)] else eval_e
        key <- paste(design, if (design == "expanding") e else "all")
        if (is.null(fits[[key]])) {
          lpd_mat <- cbind(fundamental = tb$lpd_fund[cal], poll = lpd_poll[cal])
          w_ebma <- .de_ebma_weights(cal, pred_fund, pred_poll[[ln]], ebma_const)
          fits[[key]] <- .de_fit_combiners(lpd_mat, w_ebma,
                                           seed = seed + day + length(cal))
        }
        W <- fits[[key]]$W
        lpd_e <- c(fundamental = tb$lpd_fund[[e]], poll = lpd_poll[[e]])
        pf <- pred_fund[[e]]
        pp <- pred_poll[[ln]][[e]]
        pp <- pp[match(pf$party, pp$party), ]
        for (meth in rownames(W)) {
          w <- W[meth, ]
          lw <- ifelse(w > 0, log(w), -Inf)
          mix_mean <- w[1] * pf$predicted + w[2] * pp$predicted
          score_rows[[length(score_rows) + 1L]] <- tibble::tibble(
            design = design, lead = day, election = e, year = .elec_year(e),
            method = meth, n_cal = length(cal),
            lpd = log_sum_exp(lw + lpd_e),
            sse = sum((mix_mean - pf$observed)^2), n_parties = nrow(pf),
            w_poll = unname(w[2])
          )
          weight_rows[[length(weight_rows) + 1L]] <- tibble::tibble(
            design = design, lead = day, election = e, year = .elec_year(e),
            method = meth, n_cal = length(cal),
            w_fund = unname(w[1]), w_poll = unname(w[2]),
            bs_ess = if (meth == "bayes_stacking") fits[[key]]$bs_ess else NA_real_
          )
        }
        # components (design-independent; stored under each design for joins)
        for (meth in c("fundamental", "poll")) {
          src <- if (meth == "fundamental") pf else pp
          score_rows[[length(score_rows) + 1L]] <- tibble::tibble(
            design = design, lead = day, election = e, year = .elec_year(e),
            method = meth, n_cal = length(cal), lpd = unname(lpd_e[meth]),
            sse = sum((src$predicted - pf$observed)^2), n_parties = nrow(pf),
            w_poll = if (meth == "poll") 1 else 0
          )
        }
      }
    }
  }
  list(scores = dplyr::bind_rows(score_rows), weights = dplyr::bind_rows(weight_rows))
}

#' Per-lead and averaged summaries from the long score table.
summarise_de_scores <- function(scores) {
  by_lead <- scores |>
    dplyr::group_by(design, lead, method) |>
    dplyr::summarise(
      elpd = sum(lpd), rmse = sqrt(sum(sse) / sum(n_parties)) * 100,
      w_poll = mean(w_poll), n_elections = dplyr::n_distinct(year),
      .groups = "drop"
    )
  poll_ref <- by_lead |>
    dplyr::filter(method == "poll") |>
    dplyr::select(design, lead, elpd_poll = elpd, rmse_poll = rmse)
  by_lead <- by_lead |>
    dplyr::left_join(poll_ref, by = c("design", "lead")) |>
    dplyr::mutate(beats_poll_elpd = elpd > elpd_poll + 1e-10,
                  beats_poll_rmse = rmse < rmse_poll - 1e-10)
  averaged <- by_lead |>
    dplyr::group_by(design, method) |>
    dplyr::summarise(
      elpd = mean(elpd), rmse = mean(rmse),
      n_beats_poll_elpd = sum(beats_poll_elpd), n_beats_poll_rmse = sum(beats_poll_rmse),
      n_leads = dplyr::n(), n_elections = max(n_elections),
      .groups = "drop"
    ) |>
    dplyr::arrange(design, dplyr::desc(elpd))
  list(by_lead = by_lead, averaged = averaged)
}

#' Alpha sweep for Bayesian stacking on the expanding window (lpd only).
de_alpha_sweep <- function(loglik_fund, loglik_poll, pred_fund, pred_poll,
                           alphas = c(0.05, 0.1, 0.25, 0.5, 1, 2, 4),
                           min_prior = 4L, n = 2e5, seed = 123L) {
  tb <- de_lpd_tables(loglik_fund, loglik_poll)
  elecs <- tb$elecs
  rows <- list()
  for (ln in names(loglik_poll)) {
    day <- .lead_day(ln)
    lpd_poll <- tb$lpd_poll[[ln]]
    ok <- elecs[is.finite(tb$lpd_fund[elecs]) & is.finite(lpd_poll[elecs])]
    for (e in ok) {
      cal <- ok[.elec_year(ok) < .elec_year(e)]
      if (length(cal) < min_prior) next
      lpd_mat <- cbind(fundamental = tb$lpd_fund[cal], poll = lpd_poll[cal])
      lpd_e <- c(tb$lpd_fund[[e]], lpd_poll[[e]])
      pf <- pred_fund[[e]]
      pp <- pred_poll[[ln]][[e]]
      pp <- pp[match(pf$party, pp$party), ]
      for (a in alphas) {
        bs <- bayes_stacking_weights(lpd_mat, alpha = a, n = n, seed = seed + day + length(cal))
        w <- bs$weights
        rows[[length(rows) + 1L]] <- tibble::tibble(
          lead = day, election = e, year = .elec_year(e), alpha = a,
          lpd = log_sum_exp(log(w) + lpd_e),
          sse = sum((w[1] * pf$predicted + w[2] * pp$predicted - pf$observed)^2),
          n_parties = nrow(pf), w_poll = unname(w[2]), ess = bs$ess
        )
      }
    }
  }
  dplyr::bind_rows(rows)
}
