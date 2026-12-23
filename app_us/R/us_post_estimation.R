# Post-estimation core for 03_post_estimation.R (and 05_robustness_L.R).
#
# Pipeline inside run_us_post_estimation():
#   1. Load LFO draws + pointwise lpd from 02_estimation.R.
#   2. keep_years  = holdouts where ALL stacked models have finite lpd + draws.
#   3. eval_years  = keep_years with ≥ MIN_PRIOR_HOLDOUTS_COMBINED earlier
#                    complete holdouts (early holdouts like 1980–1992 at L_min=10
#                    are excluded from scoring so all combiners share one panel).
#   4. POOLED design: fit Bayesian stacking / stacking / EBMA-WoC / Pseudo-BMA(+)
#      once on the pooled eval-year panel (R/us_combiners.R). Equal weights
#      (1/K) are the untrained benchmark. In sample: stacking is an upper bound
#      by construction.
#   5. Score all six combiners with the same mixture of component LFO
#      predictives (draws + log_sum_exp lpd). WoC differs only in how weights
#      are obtained, not in the scored density.
#   6. EXPANDING-WINDOW design (main out-of-sample test): for each eval year,
#      every scheme (plus best-model-so-far) is refit on earlier complete
#      holdouts only (>= 4) and scored on that year -> *_expanding_* CSVs,
#      including mixture draws and the per-election forecast table built from
#      the per-year expanding-window weights (main design).
#
# Individuals and combiners share eval_years so RMSE/ELPD are comparable.

# Order matches US_METHODS_POOLED in R/us_combiners.R.
COMBINED_METHODS_ALL <- c(
  "bayes_stacking", "stacking", "wisdom_of_crowds", "pseudobma",
  "pseudobma_bb", "equal"
)

# Combiners (and component models in the results table) are scored only on
# holdouts with at least this many earlier complete holdouts, matching
# MIN_WOC_CALIB_HOLDOUTS in us_ebma_woc.R so all six schemes share one panel.
MIN_PRIOR_HOLDOUTS_COMBINED <- 4L

#' Holdout years usable for combiner / component evaluation (common fold set).
eval_years_for_combined <- function(
    keep_years,
    min_prior = MIN_PRIOR_HOLDOUTS_COMBINED) {
  keep_years <- sort(as.integer(keep_years))
  keep_years[vapply(
    keep_years,
    function(yy) sum(keep_years < yy) >= min_prior,
    logical(1L)
  )]
}

combined_method_display <- function(method) {
  dplyr::case_when(
    method == "bayes_stacking"    ~ "Bayesian stacking",
    method == "stacking"          ~ "Stacking",
    method == "pseudobma"         ~ "Pseudo-BMA",
    method == "pseudobma_bb"      ~ "Pseudo-BMA+",
    method == "wisdom_of_crowds"  ~ "EBMA (wisdom of crowds)",
    method == "best_so_far"       ~ "Best model so far",
    method == "equal"             ~ "Equal weights",
    TRUE                          ~ as.character(method)
  )
}

us_model_display <- function(model) {
  dplyr::case_when(
    model == "algara"           ~ "M1 (Algara et al. 2025)",
    model == "lockerbie"        ~ "M2 (Lockerbie 2025)",
    model == "tien"             ~ "M3 (Tien & Lewis-Beck 2025)",
    model == "saeki"            ~ "M4 (Saeki 2025)",
    model == "fair"             ~ "M5 (Fair 2022)",
    model == "abramowitz"       ~ "M6 (Abramowitz 2008)",
    model == "erikson_wlezien"  ~ "M7 (Erikson & Wlezien 2008)",
    model == "hibbs"            ~ "M8 (Hibbs 2000)",
    model == "campbell"         ~ "M9 (Campbell 2008)",
    TRUE                        ~ as.character(model)
  )
}

pe_log_sum_exp <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) return(-Inf)
  m <- max(x)
  m + log(sum(exp(x - m)))
}

pe_normalize_weights <- function(w, eps = 1e-12) {
  w2 <- pmax(as.numeric(w), eps)
  w2 / sum(w2)
}

#' Run US post-estimation for one L_min (weights, combined draws, results table).
run_us_post_estimation <- function(
    L_min,
    ndraws = 2000L,
    seed = 123L,
    repo_root = normalizePath(getwd()),
    verbose = TRUE) {
  if (!requireNamespace("dplyr", quietly = TRUE) ||
      !requireNamespace("readr", quietly = TRUE) ||
      !requireNamespace("tidyr", quietly = TRUE) ||
      !requireNamespace("loo", quietly = TRUE)) {
    stop("Packages dplyr, readr, tidyr, and loo are required.", call. = FALSE)
  }

  out_dir <- file.path(repo_root, "output", "mdl_est")
  ebma_woc_path <- file.path(repo_root, "R", "us_ebma_woc.R")
  if (!file.exists(ebma_woc_path)) {
    stop("Missing ", ebma_woc_path, call. = FALSE)
  }
  source(ebma_woc_path, local = TRUE)
  source(file.path(repo_root, "R", "us_combiners.R"), local = TRUE)
  us_source_shared(repo_root)

  draws_path <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
  lpd_path   <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))
  if (!file.exists(draws_path) || !file.exists(lpd_path)) {
    stop(
      "Missing estimation outputs for L_min=", L_min,
      ". Run 02_estimation.R with L_min=", L_min, " first.",
      call. = FALSE
    )
  }

  pe_log <- function(...) if (verbose) message(...)

  draws    <- readRDS(draws_path)
  lpd_long <- readr::read_csv(lpd_path, show_col_types = FALSE) |>
    dplyr::filter(is.finite(lpd)) |>
    dplyr::mutate(year = as.integer(year))

  # Point forecasts (posterior mean/median) for RMSE and for WoC calibration inputs.
  pt_rows <- list()
  for (m in names(draws)) {
    for (yy in names(draws[[m]])) {
      dd <- draws[[m]][[yy]]
      if (is.null(dd) || length(dd) == 0L || anyNA(dd)) next
      pt_rows[[length(pt_rows) + 1L]] <- tibble::tibble(
        year        = as.integer(yy),
        model       = m,
        pred_mean   = mean(dd),
        pred_median = stats::median(dd)
      )
    }
  }
  pt <- dplyr::bind_rows(pt_rows)

  # Wide LPD matrix: rows = years, columns = models.
  lpd_wide <- lpd_long |>
    dplyr::select(year, model, lpd) |>
    tidyr::pivot_wider(names_from = model, values_from = lpd)

  # Stacking requires complete cases across *all* models in the pool.
  keep          <- stats::complete.cases(lpd_wide[, setdiff(names(lpd_wide), "year"), drop = FALSE])
  lpd_wide_kept <- lpd_wide[keep, , drop = FALSE]

  if (nrow(lpd_wide_kept) < 3L) {
    stop("Too few complete years across models: ", nrow(lpd_wide_kept), call. = FALSE)
  }

  model_names <- setdiff(names(lpd_wide_kept), "year")

  lpd_wide_all <- lpd_long |>
    dplyr::select(year, model, lpd, observed, outcome) |>
    tidyr::pivot_wider(names_from = model, values_from = lpd)

  keep_years <- lpd_wide_all |>
    dplyr::filter(dplyr::if_all(dplyr::all_of(model_names), ~ !is.na(.))) |>
    dplyr::pull(year)

  # Also require full-length draw vectors (ndraws) for every model in that year.
  has_draws_year <- function(yy) {
    all(vapply(model_names, function(m) {
      dd <- draws[[m]][[as.character(yy)]]
      !is.null(dd) && length(dd) == ndraws && !anyNA(dd)
    }, logical(1L)))
  }
  keep_years <- sort(keep_years[vapply(keep_years, has_draws_year, logical(1L))])
  if (length(keep_years) < 3L) {
    stop("Too few complete years: ", length(keep_years), call. = FALSE)
  }

  # Drop early complete holdouts from scoring so WoC (and peers) share one set.
  # At L_min=10 these are typically 1980–1992 (n_prior < 4); still usable as
  # WoC calibration history when scoring 1996+.
  eval_years <- eval_years_for_combined(keep_years)
  if (length(eval_years) < 3L) {
    stop(
      "Too few combiner eval years (need >= ", MIN_PRIOR_HOLDOUTS_COMBINED,
      " prior holdouts each): ", length(eval_years),
      call. = FALSE
    )
  }
  excluded_years <- setdiff(keep_years, eval_years)

  # Individual-model RMSE / ELPD on the same eval_years as combiners.
  model_eval <- lpd_long |>
    dplyr::select(year, model, outcome, observed, lpd, pd, n_train) |>
    dplyr::left_join(pt, by = c("year", "model")) |>
    dplyr::filter(
      year %in% eval_years,
      !is.na(observed), !is.na(pred_mean), is.finite(lpd)
    ) |>
    dplyr::group_by(model, outcome) |>
    dplyr::summarise(
      n_years     = dplyr::n(),
      rmse_mean   = sqrt(mean((pred_mean - observed)^2)),
      rmse_median = sqrt(mean((pred_median - observed)^2)),
      elpd_lfo    = sum(lpd),
      avg_lpd     = mean(lpd),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(elpd_lfo))

  ind_eval_path <- file.path(out_dir, paste0("us_brms_individual_eval_common_Lmin_", L_min, ".csv"))
  readr::write_csv(model_eval, ind_eval_path)
  pe_log("Wrote: ", ind_eval_path)

  # --- Global (pooled) combiner weights on the eval-year LPD panel ------------
  # One weight vector per scheme, fit on the pooled eval-year panel
  # (R/us_combiners.R; Bayesian stacking = Dirichlet(1) posterior mean).
  P_panel <- us_load_panel(L_min, ndraws = ndraws, repo_root = repo_root)
  if (!identical(as.integer(P_panel$eval_years), as.integer(eval_years))) {
    stop("Panel eval years differ from post-estimation eval years.", call. = FALSE)
  }
  W_pool <- us_fit_weights(
    P_panel, eval_years, COMBINED_METHODS_ALL, models = model_names,
    pbb_seed = seed
  )
  pe_log(sprintf("Bayesian stacking (pooled): ESS = %.0f of %d draws",
                 attr(W_pool, "ess"), as.integer(US_BS_N)))

  weights_tbl <- tibble::as_tibble(t(W_pool)) |>
    dplyr::mutate(model = model_names, .before = 1)

  methods <- COMBINED_METHODS_ALL

  obs_by_year <- lpd_long |>
    dplyr::select(year, observed) |>
    dplyr::distinct()

  pe_log(
    "Combiner eval years (>= ", MIN_PRIOR_HOLDOUTS_COMBINED,
    " prior holdouts, n=", length(eval_years), "): ",
    paste(eval_years, collapse = ", ")
  )
  if (length(excluded_years)) {
    pe_log(
      "Excluded from combiner eval (n=", length(excluded_years), "): ",
      paste(excluded_years, collapse = ", ")
    )
  }

  weights_path <- file.path(out_dir, paste0("us_brms_weights_common_Lmin_", L_min, ".csv"))
  readr::write_csv(weights_tbl, weights_path)
  pe_log("Wrote: ", weights_path)

  pe_log(
    "Eval years (components + combiners, n=", length(eval_years), "): ",
    paste(eval_years, collapse = ", ")
  )
  pe_log("Complete LFO holdouts available for calibration (n=", length(keep_years), "): ",
         paste(keep_years, collapse = ", "))

  eval_meta_path <- file.path(
    out_dir, paste0("us_brms_eval_years_common_Lmin_", L_min, ".csv")
  )
  readr::write_csv(
    tibble::tibble(
      year     = keep_years,
      combiner = year %in% eval_years,
      n_prior  = vapply(keep_years, function(yy) sum(keep_years < yy), integer(1L))
    ),
    eval_meta_path
  )
  pe_log("Wrote: ", eval_meta_path)

  # --- Combined predictive draws + mixture LPD on eval_years -------------------
  # All combiners (including WoC): discrete mixture of component posteriors.
  # Draw index i is taken from a randomly chosen model (prob = weight), so the
  # combined sample approximates sum_k w_k p_k(y). Mixture LPD uses the closed
  # form log_sum_exp(log(w_k) + lpd_k) with component LFO lpds. EBMA is used
  # only to obtain WoC weights, not as the scored predictive.
  # Point forecast (for RMSE) is the exact mixture mean sum_k w_k E_k[y] from
  # all component draws, not the mean of the resampled draws: the resampled
  # mean adds Monte Carlo noise from which model each draw happens to come from.
  set.seed(seed)
  combined_draws <- stats::setNames(vector("list", length(methods)), methods)
  for (meth in methods) combined_draws[[meth]] <- list()
  lpd_mix_rows <- list()

  for (yy in eval_years) {
    dd        <- lapply(model_names, function(m) draws[[m]][[as.character(yy)]])
    names(dd) <- model_names

    row_lpd  <- lpd_wide_all |> dplyr::filter(year == yy)
    observed <- row_lpd$observed[[1L]]
    outcome  <- row_lpd$outcome[[1L]]
    lpds     <- stats::setNames(as.numeric(row_lpd[, model_names, drop = FALSE]), model_names)
    comp_means <- vapply(dd, mean, numeric(1))

    for (meth in methods) {
      w        <- pe_normalize_weights(weights_tbl[[meth]])
      names(w) <- model_names
      k        <- sample(model_names, size = ndraws, replace = TRUE, prob = w)
      combined_draws[[meth]][[as.character(yy)]] <- vapply(
        seq_len(ndraws),
        function(i) dd[[k[[i]]]][[i]],
        numeric(1)
      )

      lpd_val <- pe_log_sum_exp(log(w) + lpds)
      lpd_mix_rows[[length(lpd_mix_rows) + 1L]] <- tibble::tibble(
        year     = yy,
        method   = meth,
        outcome  = outcome,
        observed = observed,
        lpd       = lpd_val,
        pd        = exp(lpd_val),
        pred_mean = sum(w * comp_means)
      )
    }
  }

  combined_draws_path <- file.path(
    out_dir,
    paste0("us_brms_combined_draws_common_Lmin_", L_min, "_S", ndraws, ".rds")
  )
  saveRDS(combined_draws, combined_draws_path)
  pe_log("Wrote: ", combined_draws_path)

  combined_lpd      <- dplyr::bind_rows(lpd_mix_rows) |> dplyr::arrange(method, year)
  combined_lpd_path <- file.path(out_dir, paste0("us_brms_combined_lpd_common_Lmin_", L_min, ".csv"))
  readr::write_csv(combined_lpd, combined_lpd_path)
  pe_log("Wrote: ", combined_lpd_path)

  pt_rows_c <- list()
  for (meth in names(combined_draws)) {
    for (yy in names(combined_draws[[meth]])) {
      dd <- combined_draws[[meth]][[yy]]
      if (is.null(dd) || length(dd) == 0L || anyNA(dd)) next
      pt_rows_c[[length(pt_rows_c) + 1L]] <- tibble::tibble(
        year         = as.integer(yy),
        method       = meth,
        pred_median  = stats::median(dd)
      )
    }
  }

  comb_eval <- combined_lpd |>
    dplyr::left_join(
      dplyr::bind_rows(pt_rows_c),
      by = c("year", "method")
    ) |>
    dplyr::filter(is.finite(lpd), !is.na(observed), !is.na(pred_mean)) |>
    dplyr::group_by(method, outcome) |>
    dplyr::summarise(
      n_years     = dplyr::n(),
      rmse_mean   = sqrt(mean((pred_mean - observed)^2)),
      rmse_median = sqrt(mean((pred_median - observed)^2)),
      elpd_lfo    = sum(lpd),
      avg_lpd     = mean(lpd),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(elpd_lfo))

  comb_eval_path <- file.path(out_dir, paste0("us_brms_combined_eval_common_Lmin_", L_min, ".csv"))
  readr::write_csv(comb_eval, comb_eval_path)
  pe_log("Wrote: ", comb_eval_path)

  ind_named <- model_eval |>
    dplyr::transmute(
      name     = us_model_display(model),
      rmse     = rmse_mean,
      elpd_lfo = elpd_lfo
    )

  comb_named <- comb_eval |>
    dplyr::transmute(
      name     = combined_method_display(method),
      rmse     = rmse_mean,
      elpd_lfo = elpd_lfo
    )

  results_tbl <- dplyr::bind_rows(ind_named, comb_named) |>
    dplyr::mutate(
      best_rmse     = !is.na(rmse) & rmse == min(rmse, na.rm = TRUE),
      best_elpd_lfo = !is.na(elpd_lfo) & elpd_lfo == max(elpd_lfo, na.rm = TRUE)
    )

  results_path <- file.path(out_dir, paste0("us_brms_results_table_common_Lmin_", L_min, ".csv"))
  readr::write_csv(results_tbl, results_path)
  pe_log("Wrote: ", results_path)

  per_year_forecasts <- build_us_forecast_table(
    draws          = draws,
    combined_draws = combined_draws,
    combined_lpd   = combined_lpd,
    lpd_long       = lpd_long,
    model_names    = model_names,
    keep_years     = keep_years,
    eval_years     = eval_years
  )
  # Pooled (in-sample) weights; the main-design table is *_forecasts_expanding_*.
  fc_path <- file.path(out_dir, paste0("us_brms_forecasts_common_Lmin_", L_min, ".csv"))
  readr::write_csv(per_year_forecasts, fc_path)
  pe_log("Wrote: ", fc_path)

  # --- Expanding-window design (main out-of-sample evaluation) ---------------
  # Weights for eval year e are fit on complete holdouts before e only (>= 4);
  # same eval_years and the same mixture scoring as the pooled design.
  pe_log("Expanding window: refitting all schemes before each eval year ...")
  exp_run <- us_run_designs(P_panel, models = model_names, designs = "expanding")

  exp_scores_path <- file.path(out_dir, paste0("us_brms_combined_lpd_expanding_common_Lmin_", L_min, ".csv"))
  readr::write_csv(exp_run$scores, exp_scores_path)
  pe_log("Wrote: ", exp_scores_path)

  exp_weights_path <- file.path(out_dir, paste0("us_brms_weights_expanding_common_Lmin_", L_min, ".csv"))
  readr::write_csv(exp_run$weights, exp_weights_path)
  pe_log("Wrote: ", exp_weights_path)

  # EBMA (wisdom-of-crowds) weights actually used for each scored year
  # (expanding window: fit on the holdouts before that year).
  woc_weights_path <- file.path(
    out_dir, paste0("us_brms_weights_woc_ebma_by_year_Lmin_", L_min, ".csv")
  )
  readr::write_csv(
    exp_run$weights |>
      dplyr::filter(method == "wisdom_of_crowds") |>
      dplyr::transmute(design, year, n_calib, const = as.character(resolve_ebma_woc_const()),
                       model, weight),
    woc_weights_path
  )
  pe_log("Wrote: ", woc_weights_path)

  # Mixture draws from the expanding-window weights of each eval year (main
  # design; the pooled draws above use in-sample weights).
  set.seed(seed)
  exp_methods <- unique(exp_run$weights$method)
  combined_draws_exp <- stats::setNames(lapply(exp_methods, function(x) list()), exp_methods)
  for (yy in eval_years) {
    dd <- stats::setNames(lapply(model_names, function(m) draws[[m]][[as.character(yy)]]), model_names)
    wy <- exp_run$weights[exp_run$weights$year == yy, , drop = FALSE]
    for (meth in exp_methods) {
      w <- wy$weight[wy$method == meth][match(model_names, wy$model[wy$method == meth])]
      w <- pe_normalize_weights(w)
      k <- sample(model_names, size = ndraws, replace = TRUE, prob = w)
      combined_draws_exp[[meth]][[as.character(yy)]] <- vapply(
        seq_len(ndraws), function(i) dd[[k[[i]]]][[i]], numeric(1))
    }
  }
  combined_draws_exp_path <- file.path(
    out_dir, paste0("us_brms_combined_draws_expanding_common_Lmin_", L_min, "_S", ndraws, ".rds"))
  saveRDS(combined_draws_exp, combined_draws_exp_path)
  pe_log("Wrote: ", combined_draws_exp_path)

  per_year_forecasts_exp <- build_us_forecast_table(
    draws = draws, combined_draws = combined_draws_exp,
    combined_lpd = exp_run$scores, lpd_long = lpd_long,
    model_names = model_names, keep_years = keep_years, eval_years = eval_years)
  fc_exp_path <- file.path(out_dir, paste0("us_brms_forecasts_expanding_common_Lmin_", L_min, ".csv"))
  readr::write_csv(per_year_forecasts_exp, fc_exp_path)
  pe_log("Wrote: ", fc_exp_path)

  ess_tbl <- dplyr::bind_rows(
    tibble::tibble(design = "pooled", year = NA_integer_, ess = attr(W_pool, "ess")),
    exp_run$ess
  ) |> dplyr::mutate(n_draws = US_BS_N, alpha = US_BS_ALPHA)
  ess_path <- file.path(out_dir, paste0("us_brms_bs_ess_common_Lmin_", L_min, ".csv"))
  readr::write_csv(ess_tbl, ess_path)
  pe_log(sprintf("Bayesian stacking ESS (expanding): min %.0f of %d", min(exp_run$ess$ess), as.integer(US_BS_N)))

  exp_comb <- exp_run$summary |>
    dplyr::transmute(name = combined_method_display(method), rmse, elpd_lfo)
  results_exp <- dplyr::bind_rows(
    dplyr::select(ind_named, name, rmse, elpd_lfo), exp_comb) |>
    dplyr::mutate(
      best_rmse     = !is.na(rmse) & rmse == min(rmse, na.rm = TRUE),
      best_elpd_lfo = !is.na(elpd_lfo) & elpd_lfo == max(elpd_lfo, na.rm = TRUE)
    )
  results_exp_path <- file.path(out_dir, paste0("us_brms_results_table_expanding_common_Lmin_", L_min, ".csv"))
  readr::write_csv(results_exp, results_exp_path)
  pe_log("Wrote: ", results_exp_path)

  # Both designs in one long table (individual rows are design-free).
  results_designs <- dplyr::bind_rows(
    dplyr::transmute(model_eval, design = "individual", key = model,
                     name = us_model_display(model), n_years, rmse = rmse_mean, elpd_lfo),
    dplyr::transmute(comb_eval, design = "pooled", key = method,
                     name = combined_method_display(method), n_years, rmse = rmse_mean, elpd_lfo),
    dplyr::transmute(exp_run$summary, design = "expanding", key = method,
                     name = combined_method_display(method), n_years, rmse, elpd_lfo)
  ) |> dplyr::mutate(L_min = L_min, .before = 1)
  designs_path <- file.path(out_dir, paste0("us_brms_results_designs_common_Lmin_", L_min, ".csv"))
  readr::write_csv(results_designs, designs_path)
  pe_log("Wrote: ", designs_path)

  invisible(list(
    L_min              = L_min,
    years_kept         = keep_years,
    eval_years         = eval_years,
    weights_path       = weights_path,
    results_path       = results_path,
    forecasts_path     = fc_path,
    forecasts_expanding_path = fc_exp_path,
    results_tbl        = results_tbl,
    results_expanding  = results_exp,
    results_designs    = results_designs,
    expanding          = exp_run,
    per_year_forecasts = per_year_forecasts
  ))
}

#' Long-format LFO point forecasts (one row per year × forecaster).
build_us_forecast_table <- function(
    draws,
    combined_draws,
    combined_lpd,
    lpd_long,
    model_names,
    keep_years,
    eval_years = keep_years) {
  obs <- lpd_long |>
    dplyr::filter(model == model_names[[1L]]) |>
    dplyr::select(year, observed) |>
    dplyr::distinct()

  ind_rows <- list()
  for (m in model_names) {
    for (yy in keep_years) {
      dd <- draws[[m]][[as.character(yy)]]
      if (is.null(dd) || anyNA(dd)) next
      ind_rows[[length(ind_rows) + 1L]] <- tibble::tibble(
        year      = yy,
        forecaster = us_model_display(m),
        type      = "Individual",
        forecast  = mean(dd)
      )
    }
  }

  # Combined point forecasts: exact mixture means (see run_us_post_estimation).
  comb_rows <- combined_lpd |>
    dplyr::filter(year %in% eval_years, !is.na(pred_mean)) |>
    dplyr::transmute(
      year       = year,
      forecaster = combined_method_display(method),
      type       = "Combined",
      forecast   = pred_mean
    )

  obs_rows <- obs |>
    dplyr::filter(year %in% keep_years) |>
    dplyr::transmute(
      year       = year,
      forecaster = "Observed",
      type       = "Actual",
      forecast   = observed
    )

  dplyr::bind_rows(ind_rows, comb_rows, obs_rows) |>
    dplyr::arrange(year, type, forecaster)
}
