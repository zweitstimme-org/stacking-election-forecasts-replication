# Montgomery, Hollenbach & Ward (2015, IJF) EBMA with wisdom-of-crowds (const).
#
# Used by run_us_post_estimation() as one of five combiners. Same panel as
# stacking / Pseudo-BMA / WAIC: one EBMA fit on the pooled eval-year LFO point
# forecasts (posterior means vs observed vote). Those weights are then applied
# to the same mixture of component brms predictives as the other combiners
# (scored elpd/RMSE are not the normal EBMA mixture).
#
# Default const c = 0.05 matches Montgomery et al. (2015) Table 3; override with
# EBMA_WOC_CONST=loo_tune for LOO grid search on the calibration window.
# See docs/us_implementation_departures.md.

MIN_WOC_CALIB_HOLDOUTS <- 4L

#' Resolve wisdom-of-crowds const.
#' Default is Montgomery et al. (2015) Table 3 fixed c = 0.05.
#' Set EBMA_WOC_CONST=loo_tune to restore LOO grid search on the calibration window.
resolve_ebma_woc_const <- function() {
  raw <- Sys.getenv("EBMA_WOC_CONST", unset = "0.05")
  if (!nzchar(raw)) raw <- "0.05"
  if (tolower(raw) %in% c("loo_tune", "loo", "tune")) {
    return("loo_tune")
  }
  as.numeric(raw)
}

#' Log predictive density under a normal EBMA mixture at an observed outcome.
ebma_normal_lpd <- function(y, mus, weights, sigma2) {
  w <- weights / sum(weights)
  mus <- as.numeric(mus)
  if (!is.finite(sigma2) || sigma2 <= 0) sigma2 <- 1e-6
  sd <- sqrt(sigma2)
  ll <- log(w) + stats::dnorm(y, mean = mus, sd = sd, log = TRUE)
  max_ll <- max(ll[is.finite(ll)])
  max_ll + log(sum(exp(ll[is.finite(ll)] - max_ll)))
}

#' Draw from normal EBMA mixture (component means + shared sigma).
ebma_normal_draws <- function(mus, weights, sigma2, n, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  w <- weights / sum(weights)
  mus <- as.numeric(mus)
  if (!is.finite(sigma2) || sigma2 <= 0) sigma2 <- 1e-6
  sd <- sqrt(sigma2)
  k  <- sample(seq_along(mus), size = n, replace = TRUE, prob = w)
  mus[k] + stats::rnorm(n, sd = sd)
}

#' Fit EBMA (normal, EM) for one holdout year.
#' Inputs are component *point* forecasts (posterior means), not full draws.
#' useModelParams=FALSE → one shared σ² across components (MHW wisdom-of-crowds).
fit_ebma_woc_holdout <- function(
    pred_cal,
    outcome_cal,
    pred_test,
    model_names,
    const,
    ndraws = 2000L,
    seed = NULL,
    tol = 1e-6) {
  if (!requireNamespace("EBMAforecast", quietly = TRUE)) {
    stop("Package 'EBMAforecast' is required for wisdom-of-crowds EBMA.", call. = FALSE)
  }

  pred_cal  <- as.matrix(pred_cal)
  pred_test <- as.matrix(pred_test)
  colnames(pred_cal)  <- model_names
  colnames(pred_test) <- model_names

  fd <- EBMAforecast::makeForecastData(
    .predCalibration    = pred_cal,
    .outcomeCalibration = as.numeric(outcome_cal),
    .predTest           = pred_test,
    .outcomeTest        = NA_real_,
    .modelNames         = model_names
  )

  # EBMAforecast is chatty; silence EM progress while preserving errors.
  fit <- local({
    msg_file <- tempfile()
    sink(msg_file)
    on.exit({
      sink()
      unlink(msg_file)
    }, add = TRUE)
    suppressMessages(
      EBMAforecast::calibrateEnsemble(
        fd,
        model            = "normal",
        method           = "EM",
        const            = const,
        useModelParams   = FALSE,
        tol              = tol
      )
    )
  })

  weights <- as.numeric(fit@modelWeights)
  names(weights) <- model_names
  sigma2  <- as.numeric(fit@variance)
  mus_test <- as.numeric(pred_test[1, model_names])
  pred_mean <- as.numeric(fit@predTest[1, 1, 1])

  list(
    weights   = weights,
    sigma2    = sigma2,
    pred_mean = pred_mean,
    mus_test  = mus_test
  )
}

#' LOO-tune const on a calibration window (minimize RMSE), MHW 2015 grid.
tune_ebma_woc_const <- function(
    pred_cal,
    outcome_cal,
    model_names,
    grid = seq(0, 1, by = 0.05),
    tol = 1e-6) {
  n_cal <- nrow(pred_cal)
  if (n_cal < MIN_WOC_CALIB_HOLDOUTS) return(0)

  best_const <- 0
  best_rmse  <- Inf

  for (cand in grid) {
    loo_pred <- numeric(n_cal)
    ok <- TRUE
    for (i in seq_len(n_cal)) {
      idx <- setdiff(seq_len(n_cal), i)
      fit_i <- tryCatch(
        fit_ebma_woc_holdout(
          pred_cal  = pred_cal[idx, , drop = FALSE],
          outcome_cal = outcome_cal[idx],
          pred_test = pred_cal[i, , drop = FALSE],
          model_names = model_names,
          const     = cand,
          tol       = tol
        ),
        error = function(e) NULL
      )
      if (is.null(fit_i)) {
        ok <- FALSE
        break
      }
      loo_pred[i] <- fit_i$pred_mean
    }
    if (!ok) next
    rmse <- sqrt(mean((loo_pred - outcome_cal)^2))
    if (is.finite(rmse) && rmse < best_rmse) {
      best_rmse  <- rmse
      best_const <- cand
    }
  }
  best_const
}

#' Pooled-panel EBMA wisdom-of-crowds, then score each holdout year.
#'
#' @param pt Long table of component point forecasts (year, model, pred_mean)
#'   from LFO posterior means.
#' @param holdout_years Years to score (typically eval_years from post-estimation).
#'   Calibration uses the same complete years (one global fit, like stacking).
run_ebma_woc_lfo <- function(
    pt,
    obs_by_year,
    holdout_years,
    model_names,
    const = resolve_ebma_woc_const(),
    ndraws = 2000L,
    seed = 123L,
    tol = 1e-6,
    verbose = FALSE) {
  pt_wide <- pt |>
    dplyr::select(year, model, pred_mean) |>
    tidyr::pivot_wider(names_from = model, values_from = pred_mean)

  complete_years <- pt_wide |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(model_names), ~ !is.na(.))) |>
    dplyr::arrange(year) |>
    dplyr::pull(year)

  holdout_years <- sort(as.integer(holdout_years))
  cal_years <- intersect(holdout_years, complete_years)
  equal_w <- stats::setNames(
    rep(1 / length(model_names), length(model_names)),
    model_names
  )

  empty_out <- function() {
    list(
      by_year      = list(),
      weights_mean = tibble::tibble(
        model = model_names,
        wisdom_of_crowds = as.numeric(equal_w)
      ),
      weights_by_year = tibble::tibble()
    )
  }

  if (length(cal_years) < MIN_WOC_CALIB_HOLDOUTS) {
    return(empty_out())
  }

  cal_df <- pt_wide |>
    dplyr::filter(year %in% cal_years) |>
    dplyr::arrange(year)
  pred_cal <- as.matrix(cal_df[, model_names, drop = FALSE])
  if (anyNA(pred_cal)) {
    return(empty_out())
  }
  outcome_cal <- obs_by_year$observed[match(cal_years, obs_by_year$year)]
  if (anyNA(outcome_cal)) {
    return(empty_out())
  }

  const_fit <- if (identical(const, "loo_tune")) {
    tune_ebma_woc_const(pred_cal, outcome_cal, model_names, tol = tol)
  } else {
    const
  }

  fit <- fit_ebma_woc_holdout(
    pred_cal      = pred_cal,
    outcome_cal   = outcome_cal,
    pred_test     = pred_cal[1L, , drop = FALSE],
    model_names   = model_names,
    const         = const_fit,
    tol           = tol
  )
  weights <- fit$weights
  sigma2  <- fit$sigma2

  if (verbose) {
    message(sprintf(
      "  EBMA-WoC pooled panel: const=%.2f  n_cal=%d  years=%s",
      const_fit, length(cal_years), paste(cal_years, collapse = ", ")
    ))
  }

  results <- list()
  weight_rows <- list()

  for (yy in holdout_years) {
    test_row <- pt_wide |>
      dplyr::filter(year == yy)
    if (nrow(test_row) != 1L) next
    if (any(is.na(test_row[, model_names, drop = FALSE]))) next

    mus      <- as.numeric(test_row[, model_names, drop = FALSE])
    names(mus) <- model_names
    observed <- obs_by_year$observed[match(yy, obs_by_year$year)]
    if (!is.finite(observed)) next

    pred_mean <- sum(as.numeric(weights) * mus)
    lpd_val <- ebma_normal_lpd(observed, mus, weights, sigma2)
    draws <- ebma_normal_draws(
      mus, weights, sigma2, ndraws,
      seed = if (is.null(seed)) NULL else seed + yy
    )

    if (verbose) {
      message(sprintf(
        "  EBMA-WoC %d: pred=%.2f  obs=%.2f",
        yy, pred_mean, observed
      ))
    }

    results[[as.character(yy)]] <- list(
      year      = yy,
      const     = const_fit,
      weights   = weights,
      sigma2    = sigma2,
      pred_mean = pred_mean,
      observed  = observed,
      lpd       = lpd_val,
      draws     = draws
    )
    weight_rows[[length(weight_rows) + 1L]] <- tibble::tibble(
      year   = yy,
      const  = const_fit,
      model  = model_names,
      weight = as.numeric(weights)
    )
  }

  weights_by_year <- dplyr::bind_rows(weight_rows)
  mean_weights <- tibble::tibble(
    model = model_names,
    wisdom_of_crowds = as.numeric(weights)
  )

  list(
    by_year      = results,
    weights_mean = mean_weights,
    weights_by_year = weights_by_year
  )
}
