# Hibbs (2000 / 2008) bread & peace model — pipeline helpers.
# Popw16p: weighted quarterly real DPI-per-capita growth (lambda = 0.914).
# Fatalities: cumulative US military deaths (1000s) for Korea / Vietnam / Iraq
# per Hibbs (2007) Table A1 + OIF extension (see replication_papers/hibbs/).

suppressPackageStartupMessages({
  library(dplyr)
})

hibbs_default_lambda <- function() {
  0.914
}

hibbs_reference_path <- function(papers_dir = NULL) {
  if (is.null(papers_dir)) {
    papers_dir <- file.path(normalizePath(getwd()), "input", "replication_papers")
  }
  file.path(papers_dir, "hibbs", "hibbs_election_covariates.csv")
}

hibbs_read_reference <- function(ref_path = hibbs_reference_path()) {
  if (!file.exists(ref_path)) {
    stop(
      "Missing Hibbs reference CSV: ", ref_path, "\n",
      "See input/replication_papers/hibbs/README.md.",
      call. = FALSE
    )
  }
  readr::read_csv(ref_path, show_col_types = FALSE) %>%
    dplyr::transmute(
      year                     = as.integer(year),
      hibbs_popw16p            = popw16p,
      hibbs_fatalities_thousands = fatalities_thousands
    )
}

hibbs_fred_paths <- function(papers_dir) {
  base <- file.path(papers_dir, "hibbs")
  list(
    dpi = file.path(base, "fred_DPIC96.csv"),
    pop = file.path(base, "fred_POP.csv")
  )
}

hibbs_fetch_fred_csv <- function(url, dest) {
  if (file.exists(dest)) return(invisible(dest))
  if (!dir.exists(dirname(dest))) dir.create(dirname(dest), recursive = TRUE)
  for (attempt in 1:3) {
    ok <- tryCatch(
      {
        status <- utils::download.file(url, dest, quiet = TRUE, mode = "wb")
        identical(status, 0L) && file.exists(dest)
      },
      error = function(e) FALSE
    )
    if (ok) return(invisible(dest))
    Sys.sleep(1)
  }
  stop("Could not download FRED series to ", dest, call. = FALSE)
}

hibbs_ensure_fred_cache <- function(papers_dir) {
  paths <- hibbs_fred_paths(papers_dir)
  hibbs_fetch_fred_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=DPIC96",
    paths$dpi
  )
  hibbs_fetch_fred_csv(
    "https://fred.stlouisfed.org/graph/fredgraph.csv?id=POP",
    paths$pop
  )
  paths
}

hibbs_quarterly_rpc_growth <- function(papers_dir) {
  paths <- hibbs_ensure_fred_cache(papers_dir)
  dpi <- readr::read_csv(paths$dpi, show_col_types = FALSE)
  pop <- readr::read_csv(paths$pop, show_col_types = FALSE)
  names(dpi) <- c("date", "dpi")
  names(pop) <- c("date", "pop")
  dpi <- dpi %>%
    dplyr::mutate(
      date  = as.Date(date),
      year  = lubridate::year(date),
      quarter = lubridate::quarter(date)
    )
  pop <- pop %>%
    dplyr::mutate(
      date  = as.Date(date),
      year  = lubridate::year(date),
      quarter = lubridate::quarter(date)
    ) %>%
    dplyr::group_by(year, quarter) %>%
    dplyr::summarise(pop = mean(pop, na.rm = TRUE), .groups = "drop")
  dpi %>%
    dplyr::inner_join(pop, by = c("year", "quarter")) %>%
    dplyr::arrange(year, quarter) %>%
    dplyr::mutate(
      rpc = dpi * 1e6 / pop,
      dr  = 400 * (rpc / dplyr::lag(rpc) - 1)
    )
}

#' Weighted-average income growth for one election year (Popw16p).
hibbs_popw16p_for_year <- function(elec_year, q_growth, lambda = hibbs_default_lambda()) {
  y0 <- elec_year - 3L
  qs <- q_growth %>%
    dplyr::filter(
      (year > y0 | (year == y0 & quarter >= 2L)) & year <= elec_year
    ) %>%
    dplyr::mutate(j = rev(seq_len(dplyr::n()) - 1L))
  if (nrow(qs) < 4L) return(NA_real_)
  w <- lambda^qs$j
  w[qs$j == 0L] <- w[qs$j == 0L] * (1 / 3)
  ok <- !is.na(qs$dr)
  if (!any(ok)) return(NA_real_)
  sum(w[ok] * qs$dr[ok]) / sum(w[ok])
}

hibbs_compute_popw16p <- function(years, papers_dir) {
  qg <- hibbs_quarterly_rpc_growth(papers_dir)
  dplyr::tibble(
    year          = as.integer(years),
    hibbs_popw16p = vapply(years, hibbs_popw16p_for_year, numeric(1), q_growth = qg)
  )
}

hibbs_predictor_vars <- function() {
  c("hibbs_popw16p", "hibbs_fatalities_thousands")
}

hibbs_incumbent_lm_formula <- function(
    y = "algara_dep_incumbent_party_twoparty_vote") {
  stats::as.formula(
    paste(y, "~ hibbs_popw16p + hibbs_fatalities_thousands")
  )
}

#' Merge Hibbs covariates: bundled reference (1952–2020) + FRED Popw16p for gaps.
hibbs_merge_into_returns <- function(returns_yearly, papers_dir) {
  ref_path <- hibbs_reference_path(papers_dir)
  message("  Hibbs reference: ", basename(ref_path))
  ref <- hibbs_read_reference(ref_path)

  # Election years in returns but not yet in the bundled CSV (should be rare).
  extra_years <- setdiff(returns_yearly$year, ref$year)
  extra_years <- extra_years[extra_years >= 1952L & extra_years %% 4L == 0L]
  computed <- if (length(extra_years) > 0L) {
    message(
      "  WARNING: computing Popw16p from FRED for years missing from ",
      basename(ref_path), ": ", paste(sort(extra_years), collapse = ", "),
      "\n  Add rows to hibbs_election_covariates.csv to make the CSV complete."
    )
    hibbs_compute_popw16p(extra_years, papers_dir) %>%
      mutate(hibbs_fatalities_thousands = 0)
  } else {
    NULL
  }

  hibbs_cov <- dplyr::bind_rows(ref, computed) %>%
    dplyr::distinct(year, .keep_all = TRUE)

  returns_yearly %>%
    dplyr::left_join(hibbs_cov, by = "year")
}

hibbs_load_ebma_forecasts <- function(
    csv_path = file.path(normalizePath(getwd()), "input", "data",
                         "mhw_ebma_presidential_forecasts_1952_2008.csv")) {
  if (!file.exists(csv_path)) {
    stop("Missing EBMA validation CSV: ", csv_path, call. = FALSE)
  }
  readr::read_csv(csv_path, show_col_types = FALSE) %>%
    dplyr::filter(model == "Hibbs") %>%
    dplyr::transmute(
      year          = as.integer(year),
      ebma_forecast = forecast_pct
    )
}

hibbs_compare_ebma <- function(
    train_max_year = 2004L,
    eval_max_year = 2008L,
    papers_dir = file.path(normalizePath(getwd()), "input", "replication_papers")) {
  cov <- hibbs_read_reference(hibbs_reference_path(papers_dir))
  ebma <- hibbs_load_ebma_forecasts()
  ebma_actual <- readr::read_csv(
    file.path(normalizePath(getwd()), "input", "data",
              "mhw_ebma_presidential_forecasts_1952_2008.csv"),
    show_col_types = FALSE
  ) %>%
    dplyr::filter(model == "Actual") %>%
    dplyr::transmute(year = as.integer(year), vote = forecast_pct)

  train2 <- cov %>%
    dplyr::filter(year <= train_max_year) %>%
    dplyr::inner_join(ebma_actual, by = "year")
  fit2 <- stats::lm(
    vote ~ hibbs_popw16p + hibbs_fatalities_thousands,
    data = train2
  )

  out <- cov %>%
    dplyr::filter(
      year <= eval_max_year,
      !is.na(hibbs_popw16p),
      !is.na(hibbs_fatalities_thousands)
    ) %>%
    dplyr::left_join(ebma_actual, by = "year") %>%
    dplyr::mutate(
      hibbs_pred_fixed = as.numeric(stats::predict(
        fit2,
        newdata = data.frame(
          hibbs_popw16p = hibbs_popw16p,
          hibbs_fatalities_thousands = hibbs_fatalities_thousands
        )
      ))
    ) %>%
    dplyr::left_join(ebma, by = "year") %>%
    dplyr::mutate(
      err_ebma = abs(hibbs_pred_fixed - ebma_forecast),
      err_vote = abs(hibbs_pred_fixed - vote)
    )

  list(
    coefs    = stats::coef(fit2),
    n_train  = nrow(train2),
    mae_ebma = mean(out$err_ebma, na.rm = TRUE),
    mae_vote = mean(out$err_vote, na.rm = TRUE),
    rows     = out
  )
}
