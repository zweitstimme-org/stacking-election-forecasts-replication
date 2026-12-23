# Campbell (2008) trial-heat + economy model — pipeline helpers.
# Reference covariates: input/replication_papers/campbell/campbell_election_covariates.csv
# (1952–2008 from Forecast2009WebPage.xls; 2012–2024 plug-ins from Campbell publications).

campbell_reference_path <- function(papers_dir = NULL) {
  if (is.null(papers_dir)) {
    papers_dir <- file.path(normalizePath(getwd()), "input", "replication_papers")
  }
  file.path(papers_dir, "campbell", "campbell_election_covariates.csv")
}

campbell_read_reference <- function(ref_path = campbell_reference_path()) {
  if (!file.exists(ref_path)) {
    stop(
      "Missing Campbell reference CSV: ", ref_path, "\n",
      "See input/replication_papers/campbell/README.md.",
      call. = FALSE
    )
  }
  readr::read_csv(ref_path, show_col_types = FALSE) |>
    dplyr::transmute(
      year               = as.integer(year),
      campbell_trialheat = campbell_trialheat,
      campbell_q2gdp     = campbell_q2gdp_ref
    )
}

#' Table 4 coefficients (Campbell 2012 PS; 1948–2004 sample, 2008 excluded).
campbell_table4_coefs <- function() {
  c(
    intercept  = 28.16,
    trialheat  = 0.46,
    q2gdp      = 0.59
  )
}

campbell_predictor_vars <- function() {
  c("campbell_trialheat", "campbell_q2gdp")
}

campbell_incumbent_lm_formula <- function(
  y = "algara_dep_incumbent_party_twoparty_vote"
) {
  stats::as.formula(paste(
    y,
    "~ campbell_trialheat + campbell_q2gdp"
  ))
}

campbell_fixed_predict <- function(
    trialheat,
    q2gdp,
    coefs = campbell_table4_coefs()) {
  coefs[["intercept"]] +
    coefs[["trialheat"]] * trialheat +
    coefs[["q2gdp"]] * q2gdp
}

#' Left-join Campbell covariates onto the yearly returns table.
campbell_merge_into_returns <- function(returns_yearly, papers_dir) {
  ref_path <- campbell_reference_path(papers_dir)
  message("  Campbell reference: ", basename(ref_path))
  ref <- campbell_read_reference(ref_path)
  dplyr::left_join(returns_yearly, ref, by = "year")
}

campbell_load_ebma_forecasts <- function(
    csv_path = file.path(normalizePath(getwd()), "input", "data",
                         "mhw_ebma_presidential_forecasts_1952_2008.csv")) {
  if (!file.exists(csv_path)) {
    stop("Missing EBMA validation CSV: ", csv_path, call. = FALSE)
  }
  readr::read_csv(csv_path, show_col_types = FALSE) |>
    dplyr::filter(model == "Campbell") |>
    dplyr::transmute(
      year          = as.integer(year),
      ebma_forecast = forecast_pct
    )
}

campbell_compare_ebma <- function(
    train_max_year = 2004L,
    eval_max_year = 2008L,
    papers_dir = file.path(normalizePath(getwd()), "input", "replication_papers")) {
  cov <- campbell_read_reference(campbell_reference_path(papers_dir))
  ebma <- campbell_load_ebma_forecasts()
  ebma_actual <- readr::read_csv(
    file.path(normalizePath(getwd()), "input", "data",
              "mhw_ebma_presidential_forecasts_1952_2008.csv"),
    show_col_types = FALSE
  ) |>
    dplyr::filter(model == "Actual") |>
    dplyr::transmute(year = as.integer(year), vote = forecast_pct)

  train2 <- cov |>
    dplyr::filter(year <= train_max_year) |>
    dplyr::inner_join(ebma_actual, by = "year")
  fit2 <- stats::lm(
    vote ~ campbell_trialheat + campbell_q2gdp,
    data = train2
  )

  out <- cov |>
    dplyr::filter(
      year <= eval_max_year,
      !is.na(campbell_trialheat),
      !is.na(campbell_q2gdp)
    ) |>
    dplyr::left_join(ebma_actual, by = "year") |>
    dplyr::mutate(
      campbell_pred_lfo = as.numeric(stats::predict(
        fit2,
        newdata = data.frame(
          campbell_trialheat = campbell_trialheat,
          campbell_q2gdp     = campbell_q2gdp
        )
      )),
      campbell_pred_fixed = campbell_fixed_predict(
        campbell_trialheat,
        campbell_q2gdp
      )
    ) |>
    dplyr::left_join(ebma, by = "year") |>
    dplyr::mutate(
      err_ebma_lfo   = abs(campbell_pred_lfo - ebma_forecast),
      err_ebma_fixed = abs(campbell_pred_fixed - ebma_forecast),
      err_vote_lfo   = abs(campbell_pred_lfo - vote)
    )

  list(fit = fit2, comparison = out)
}
