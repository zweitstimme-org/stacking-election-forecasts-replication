# Erikson & Wlezien (2008 / 2020) leading-indicators + polls — pipeline helpers.
# Primary input: Harvard Dataverse EriksonWlezienPS.tab (doi:10.7910/DVN/UQ2BCG).
# Covariates are authors' pre-built LEI cumulations + trial-heat polls (not raw CB/FRED).

ew_tab_default_path <- function(papers_dir = NULL) {
  if (is.null(papers_dir)) {
    papers_dir <- file.path(normalizePath(getwd()), "input", "replication_papers")
  }
  file.path(papers_dir, "erikson_wlezien", "EriksonWlezienPS.tab")
}

ew_read_tab <- function(tab_path = ew_tab_default_path()) {
  if (!file.exists(tab_path)) {
    stop(
      "Missing Erikson & Wlezien tab file: ", tab_path, "\n",
      "Download from https://doi.org/10.7910/DVN/UQ2BCG (file: EriksonWlezienPS.tab).",
      call. = FALSE
    )
  }
  readr::read_tsv(tab_path, show_col_types = FALSE)
}

#' Default timing for the LFO stack (pre-convention poll + 2-lag LEI).
erikson_wlezien_default_spec <- function() {
  "c15_preconv"
}

ew_timing_specs <- function() {
  list(
    c13_q13poll = list(
      cycle = 13L,
      poll  = "IncumbentPoll",
      lei   = "Fcumpt8pclei2020",
      label = "Cycle 13 poll + Q13 LEI (Table 1 col. 1)"
    ),
    c14_q14poll = list(
      cycle = 14L,
      poll  = "IncumbentPoll",
      lei   = "lFcumpt8pclei2020",
      label = "Cycle 14 poll + lag LEI"
    ),
    c15_preconv = list(
      cycle = 15L,
      poll  = "PreConventionPollShare",
      lei   = "l2Fcumpt8pclei2020",
      label = "Pre-convention poll + 2-lag LEI (Table 3 pre-convention)"
    ),
    c16_q16poll = list(
      cycle = 16L,
      poll  = "IncumbentPoll",
      lei   = "l3Fcumpt8pclei2020",
      label = "Cycle 16 poll + 3-lag LEI"
    )
  )
}

ew_covariates_for_spec <- function(spec_name = erikson_wlezien_default_spec(),
                                   tab = ew_read_tab()) {
  specs <- ew_timing_specs()
  if (!spec_name %in% names(specs)) {
    stop("Unknown spec_name: ", spec_name, call. = FALSE)
  }
  sp <- specs[[spec_name]]
  tab %>%
    dplyr::filter(Cycle == sp$cycle) %>%
    dplyr::transmute(
      year                     = as.integer(Year),
      ew_incumbent_vote        = IncumbentVote,
      ew_poll_incumbent_2party = .data[[sp$poll]],
      ew_lei_cumul             = .data[[sp$lei]],
      ew_timeforchange         = TimeforChange,
      ew_spec                  = spec_name
    )
}

erikson_wlezien_predictor_vars <- function() {
  c("erikson_wlezien_poll", "erikson_wlezien_lei")
}

erikson_wlezien_incumbent_lm_formula <- function(
    y = "algara_dep_incumbent_party_twoparty_vote") {
  stats::as.formula(
    paste(y, "~ erikson_wlezien_poll + erikson_wlezien_lei")
  )
}

#' Left-join Erikson & Wlezien covariates onto the yearly returns table.
erikson_wlezien_merge_into_returns <- function(
    returns_yearly,
    papers_dir,
    spec_name = erikson_wlezien_default_spec()) {
  tab_path <- ew_tab_default_path(papers_dir)
  message("  Erikson & Wlezien tab (", spec_name, "): ", basename(tab_path))
  ew_cov <- ew_covariates_for_spec(
    spec_name,
    tab = ew_read_tab(tab_path)
  ) %>%
    dplyr::transmute(
      year = year,
      erikson_wlezien_poll = ew_poll_incumbent_2party,
      erikson_wlezien_lei  = ew_lei_cumul
    )
  returns_yearly %>%
    dplyr::left_join(ew_cov, by = "year")
}

ew_load_ebma_forecasts <- function(
    csv_path = file.path(normalizePath(getwd()), "input", "data",
                         "mhw_ebma_presidential_forecasts_1952_2008.csv")) {
  if (!file.exists(csv_path)) {
    stop("Missing EBMA validation CSV: ", csv_path, call. = FALSE)
  }
  readr::read_csv(csv_path, show_col_types = FALSE) %>%
    dplyr::filter(model == "EWT2C2") %>%
    dplyr::transmute(
      year          = as.integer(year),
      ebma_forecast = forecast_pct
    )
}

ew_compare_ebma <- function(
    spec_name = erikson_wlezien_default_spec(),
    train_max_year = 2004L,
    eval_max_year = 2008L,
    tab = ew_read_tab()) {
  cov <- ew_covariates_for_spec(spec_name, tab = tab)
  ebma <- ew_load_ebma_forecasts()

  train <- cov %>%
    dplyr::filter(
      year <= train_max_year,
      !is.na(ew_incumbent_vote),
      !is.na(ew_poll_incumbent_2party),
      !is.na(ew_lei_cumul)
    )
  fit <- stats::lm(
    ew_incumbent_vote ~ ew_poll_incumbent_2party + ew_lei_cumul,
    data = train
  )

  out <- cov %>%
    dplyr::filter(
      year <= eval_max_year,
      !is.na(ew_poll_incumbent_2party),
      !is.na(ew_lei_cumul)
    ) %>%
    dplyr::mutate(
      ew_pred_fixed = as.numeric(stats::predict(
        fit,
        newdata = data.frame(
          ew_poll_incumbent_2party = ew_poll_incumbent_2party,
          ew_lei_cumul             = ew_lei_cumul
        )
      ))
    ) %>%
    dplyr::left_join(ebma, by = "year") %>%
    dplyr::mutate(
      err_ebma = abs(ew_pred_fixed - ebma_forecast),
      err_vote = abs(ew_pred_fixed - ew_incumbent_vote)
    )

  list(
    spec_name  = spec_name,
    spec_label = ew_timing_specs()[[spec_name]]$label,
    coefs      = stats::coef(fit),
    n_train    = nrow(train),
    mae_ebma   = mean(out$err_ebma, na.rm = TRUE),
    mae_vote   = mean(out$err_vote, na.rm = TRUE),
    rows       = out
  )
}
