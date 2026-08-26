# Germany EBMA wisdom-of-crowds (Montgomery et al. 2015) for fund vs poll.
#
# Reuses app_us/R/us_ebma_woc.R::run_ebma_woc_lfo() for the EM calibration
# (one pooled-panel fit per party, same as US stacking/WoC). Then:
#   1. Fit is *per party × lead* on percentage-point vote shares; party weight
#      vectors are averaged → one display weight (fund, poll) per lead.
#   2. Scoring in 05_figures_tables.R applies that global per-lead weight to
#      all holdouts (linear combo of posterior means for RMSE; density mixture
#      for ELPD), matching stacking / Pseudo-BMA / WAIC.
#   3. ndraws=2 here — only weights are needed for the Germany tables; full
#      predictive draws for WoC are not used in the main DE figures.
#
# Requires package EBMAforecast (not listed in setup.R p_needed).

.de_ebma_woc_env <- new.env(parent = baseenv())

.de_source_us_ebma_woc <- function() {
  if (exists("run_ebma_woc_lfo", envir = .de_ebma_woc_env, inherits = FALSE)) {
    return(invisible(TRUE))
  }
  us_path <- normalizePath(
    file.path("..", "app_us", "R", "us_ebma_woc.R"),
    mustWork = FALSE
  )
  if (!file.exists(us_path)) {
    stop("Missing US EBMA helper: ", us_path, call. = FALSE)
  }
  sys.source(us_path, envir = .de_ebma_woc_env)
  invisible(TRUE)
}

.de_run_ebma_woc_lfo <- function(...) {
  .de_source_us_ebma_woc()
  get("run_ebma_woc_lfo", envir = .de_ebma_woc_env, inherits = FALSE)(...)
}

#' Build year × model point-forecast table for one party at one lead.
build_de_woc_pt <- function(pred_fund, pred_poll_lead, party) {
  elecs <- intersect(names(pred_fund), names(pred_poll_lead))
  rows <- list()
  for (e in elecs) {
    pf <- pred_fund[[e]]
    pp <- pred_poll_lead[[e]]
    if (is.null(pf) || is.null(pp)) next
    yf <- pf$predicted[pf$party == party]
    yp <- pp$predicted[pp$party == party]
    yo <- pf$observed[pf$party == party]
    if (length(yf) != 1L || length(yp) != 1L || length(yo) != 1L) next
    if (!all(is.finite(c(yf, yp, yo)))) next
    yy <- as.integer(sub("election_", "", e))
    # Percentage-point scale (matches US / MHW EBMA convention).
    rows[[length(rows) + 1L]] <- tibble::tibble(
      year = yy,
      model = c("fundamental", "poll"),
      pred_mean = c(yf, yp) * 100,
      observed = yo * 100
    )
  }
  dplyr::bind_rows(rows)
}

#' WoC weights for one forecast lead (average over parties, then over folds).
compute_de_woc_for_lead <- function(
    pred_fund,
    pred_poll_lead,
    const = 0.05,
    verbose = FALSE) {
  parties <- sort(unique(unlist(lapply(pred_fund, function(df) df$party))))
  holdout_years <- sort(as.integer(sub("election_", "", names(pred_fund))))
  model_names <- c("fundamental", "poll")

  party_weight_rows <- list()
  party_results <- list()

  for (party in parties) {
    pt_obs <- build_de_woc_pt(pred_fund, pred_poll_lead, party)
    if (nrow(pt_obs) == 0L) next
    pt <- pt_obs |> dplyr::select(year, model, pred_mean)
    obs_by_year <- pt_obs |>
      dplyr::distinct(year, observed)

    # US helper needs ≥4 complete years on the pooled panel.
    if (dplyr::n_distinct(pt$year) < 4L) next

    woc <- tryCatch(
      .de_run_ebma_woc_lfo(
        pt            = pt,
        obs_by_year   = obs_by_year,
        holdout_years = holdout_years,
        model_names   = model_names,
        const         = const,
        ndraws        = 2L,  # weights only; see file header
        seed          = 123L,
        verbose       = FALSE
      ),
      error = function(e) NULL
    )
    if (is.null(woc) || nrow(woc$weights_by_year) == 0L) next

    party_weight_rows[[length(party_weight_rows) + 1L]] <- woc$weights_by_year |>
      dplyr::mutate(party = party)
    party_results[[party]] <- woc
  }

  weights_by_year_party <- dplyr::bind_rows(party_weight_rows)
  if (nrow(weights_by_year_party) == 0L) {
    return(list(
      weights = c(fundamental = 0.5, poll = 0.5),
      weights_by_year = tibble::tibble(),
      weights_by_year_party = tibble::tibble(),
      by_party = list()
    ))
  }

  # Mean across parties (year rows are identical after the pooled-panel fit).
  weights_by_year <- weights_by_year_party |>
    dplyr::group_by(year, const, model) |>
    dplyr::summarise(weight = mean(weight), .groups = "drop")

  weights_mean <- weights_by_year |>
    dplyr::group_by(model) |>
    dplyr::summarise(wisdom_of_crowds = mean(weight), .groups = "drop")

  w <- stats::setNames(
    weights_mean$wisdom_of_crowds[match(model_names, weights_mean$model)],
    model_names
  )
  w[is.na(w)] <- 0
  if (sum(w) <= 0) w[] <- 1 / length(w)
  w <- w / sum(w)

  if (verbose) {
    message(sprintf(
      "  WoC lead: w_fund=%.3f  w_poll=%.3f  (n_fold_years=%d, n_party_fits=%d)",
      w[["fundamental"]], w[["poll"]],
      length(unique(weights_by_year$year)),
      length(party_results)
    ))
  }

  list(
    weights = as.numeric(w),
    weights_by_year = weights_by_year,
    weights_by_year_party = weights_by_year_party,
    by_party = party_results
  )
}

#' Attach wisdom_of_crowds to each lead in weights_by_lead; save diagnostic RDS.
compute_de_woc_weights_by_lead <- function(
    pred_fund,
    pred_poll,
    weights_by_lead,
    const = 0.05,
    out_dir = NULL,
    tag = "",
    verbose = TRUE) {
  if (!requireNamespace("EBMAforecast", quietly = TRUE)) {
    stop("Package 'EBMAforecast' is required for Germany WoC.", call. = FALSE)
  }

  lead_nam <- names(weights_by_lead)
  woc_by_lead <- list()

  for (ln in lead_nam) {
    if (verbose) message("  EBMA-WoC ", ln, " ...")
    res <- compute_de_woc_for_lead(
      pred_fund     = pred_fund,
      pred_poll_lead = pred_poll[[ln]],
      const         = const,
      verbose       = verbose
    )
    weights_by_lead[[ln]]$wisdom_of_crowds <- as.numeric(res$weights)
    woc_by_lead[[ln]] <- res
  }

  if (!is.null(out_dir)) {
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
    saveRDS(woc_by_lead, file.path(out_dir, paste0("de_woc_by_lead", tag, ".rds")))
    saveRDS(weights_by_lead, file.path(out_dir, paste0("de_weights_by_lead", tag, ".rds")))
  }

  list(weights_by_lead = weights_by_lead, woc_by_lead = woc_by_lead)
}

#' Ensure existing Germany weight RDS includes WoC (no brms refit).
ensure_de_woc_weights <- function(
    mdl_dir = "output/mdl_est",
    tag = "",
    const = 0.05,
    force = FALSE,
    verbose = TRUE) {
  w_path <- file.path(mdl_dir, paste0("de_weights_by_lead", tag, ".rds"))
  pf_path <- file.path(mdl_dir, paste0("de_pred_fund", tag, ".rds"))
  pp_path <- file.path(mdl_dir, paste0("de_pred_poll", tag, ".rds"))
  if (!all(file.exists(c(w_path, pf_path, pp_path)))) {
    stop("Missing Germany LFO outputs under ", mdl_dir, " (tag=", tag, ").", call. = FALSE)
  }

  weights_by_lead <- readRDS(w_path)
  has_woc <- all(vapply(weights_by_lead, function(w) "wisdom_of_crowds" %in% names(w), logical(1)))
  if (has_woc && !force) {
    if (verbose) message("WoC already present in ", w_path)
    return(invisible(weights_by_lead))
  }

  pred_fund <- readRDS(pf_path)
  pred_poll <- readRDS(pp_path)
  out <- compute_de_woc_weights_by_lead(
    pred_fund       = pred_fund,
    pred_poll       = pred_poll,
    weights_by_lead = weights_by_lead,
    const           = const,
    out_dir         = mdl_dir,
    tag             = tag,
    verbose         = verbose
  )
  invisible(out$weights_by_lead)
}
