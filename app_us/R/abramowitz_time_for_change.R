# Abramowitz (2008) time-for-change model — helpers for app_us pipeline.
# Covariates are compiled from UCSB Gallup + FRED (not the paper's hand-entered tables).
# See input/replication_papers/abramowitz/README.md for sources and why minor
# discrepancies vs Abramowitz (2008) / EBMAforecast are expected.

abramowitz_table5_coefs <- function() {
  c(
    intercept = 51.417,
    juneapp   = 0.109,
    q2gdp     = 0.604,
    term      = -4.265
  )
}

abramowitz_election_years <- function() {
  seq(1948L, 2024L, by = 4L)
}

#' President in office in mid-year of a presidential election year (UCSB page slug).
abramowitz_ucsb_slug_for_year <- function(year) {
  dplyr::case_when(
    year <= 1952L ~ "harry-s-truman-public-approval",
    year <= 1960L ~ "dwight-d-eisenhower-public-approval",
    year %in% 1964L:1968L ~ "lyndon-b-johnson-public-approval",
    year == 1972L ~ "richard-m-nixon-public-approval",
    year == 1976L ~ "gerald-r-ford-public-approval",
    year == 1980L ~ "jimmy-carter-public-approval",
    year %in% c(1984L, 1988L) ~ "ronald-reagan-public-approval",
    year == 1992L ~ "george-bush-public-approval",
    year <= 2000L ~ "william-j-clinton-public-approval",
    year <= 2008L ~ "george-w-bush-public-approval",
    year <= 2016L ~ "barack-obama-public-approval",
    year == 2020L ~ "donald-j-trump-public-approval",
    year == 2024L ~ "joseph-r-biden-public-approval",
    TRUE ~ NA_character_
  )
}

abramowitz_ucsb_president_slugs <- function() {
  unique(abramowitz_ucsb_slug_for_year(abramowitz_election_years()))
}

abramowitz_fetch_ucsb_president <- function(slug, cache_dir = NULL) {
  if (is.na(slug) || !nzchar(slug)) {
    return(tibble::tibble())
  }
  cache_path <- if (!is.null(cache_dir)) {
    file.path(cache_dir, paste0(slug, ".csv"))
  } else {
    NA_character_
  }
  if (!is.na(cache_path) && file.exists(cache_path)) {
    out <- readr::read_csv(cache_path, show_col_types = FALSE)
    return(out %>% dplyr::mutate(
      start_date = as.Date(start_date),
      end_date = as.Date(end_date)
    ))
  }
  if (!requireNamespace("rvest", quietly = TRUE)) {
    stop("Package 'rvest' is required to scrape UCSB approval tables.", call. = FALSE)
  }
  url <- paste0("https://www.presidency.ucsb.edu/statistics/data/", slug)
  pg <- tryCatch(
    rvest::read_html(url),
    error = function(e) {
      stop("UCSB fetch failed for ", slug, ": ", conditionMessage(e), call. = FALSE)
    }
  )
  tabs <- rvest::html_elements(pg, "table")
  if (!length(tabs)) {
    warning("No approval table found at ", url)
    return(tibble::tibble())
  }
  tb <- rvest::html_table(tabs[[1]], fill = TRUE)
  names(tb) <- make.names(names(tb), unique = TRUE)
  parse_ucsb_date <- function(x) {
    x <- trimws(as.character(x))
    out <- as.Date(x, format = "%m/%d/%Y")
    miss <- is.na(out) & nzchar(x)
    if (any(miss)) {
      out[miss] <- as.Date(x[miss], format = "%m/%e/%Y")
    }
    miss <- is.na(out) & nzchar(x)
    if (any(miss)) {
      out[miss] <- lubridate::parse_date_time(x[miss], orders = c("mdy", "dmy", "ymd")) %>%
        as.Date()
    }
    out
  }
  out <- tb %>%
    dplyr::transmute(
      slug = slug,
      start_date = parse_ucsb_date(.data$Start.Date),
      end_date = parse_ucsb_date(.data$End.Date),
      approving = as.integer(.data$Approving),
      disapproving = as.integer(.data$Disapproving),
      net_approval = approving - disapproving
    ) %>%
    dplyr::filter(!is.na(end_date))
  if (!is.na(cache_path)) {
    if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
    readr::write_csv(out, cache_path)
  }
  out
}

abramowitz_fetch_all_ucsb <- function(cache_dir) {
  slugs <- abramowitz_ucsb_president_slugs()
  out <- vector("list", length(slugs))
  for (i in seq_along(slugs)) {
    if (i > 1L) Sys.sleep(0.4)
    out[[i]] <- abramowitz_fetch_ucsb_president(slugs[[i]], cache_dir = cache_dir)
  }
  dplyr::bind_rows(out)
}

#' Mid-year net approval: poll end date closest to 15 July in the election year.
abramowitz_juneapp_for_year <- function(year, ucsb_polls) {
  slug <- abramowitz_ucsb_slug_for_year(year)
  target <- as.Date(paste0(year, "-07-15"))
  ucsb_polls %>%
    dplyr::filter(slug == !!slug, lubridate::year(end_date) == year) %>%
    dplyr::mutate(dist = abs(as.numeric(end_date - target))) %>%
    dplyr::slice_min(dist, n = 1, with_ties = FALSE) %>%
    dplyr::transmute(
      year = year,
      juneapp = net_approval,
      poll_end = end_date,
      approving,
      disapproving
    )
}

abramowitz_fetch_q2gdp_fred <- function(gdpc1_path = NULL, fred_csv_path = NULL) {
  if (!is.null(fred_csv_path) && file.exists(fred_csv_path)) {
    raw <- readr::read_csv(fred_csv_path, show_col_types = FALSE)
    names(raw) <- c("date", "q2gdp")
    return(
      raw %>%
        dplyr::mutate(
          date = as.Date(date),
          year = lubridate::year(date),
          quarter = lubridate::quarter(date)
        ) %>%
        dplyr::filter(quarter == 2L) %>%
        dplyr::transmute(year, q2gdp = q2gdp)
    )
  }
  url <- "https://fred.stlouisfed.org/graph/fredgraph.csv?id=A191RL1Q225SBEA"
  raw <- NULL
  for (attempt in 1:3) {
    raw <- tryCatch(
      readr::read_csv(url, show_col_types = FALSE),
      error = function(e) NULL
    )
    if (!is.null(raw)) break
    Sys.sleep(1)
  }
  if (is.null(raw)) {
    tmp <- tempfile(fileext = ".csv")
    status <- tryCatch(
      utils::download.file(url, tmp, quiet = TRUE, mode = "wb"),
      error = function(e) 1L
    )
    if (identical(status, 0L) && file.exists(tmp)) {
      raw <- readr::read_csv(tmp, show_col_types = FALSE)
    }
  }
  if (is.null(raw) && !is.null(gdpc1_path) && file.exists(gdpc1_path)) {
    message("FRED download failed; computing Q2 annualized growth from local GDPC1 levels.")
    g <- readr::read_csv(gdpc1_path, show_col_types = FALSE)
    names(g) <- c("date", "gdpc1")
    g <- g %>%
      dplyr::mutate(
        date = as.Date(date),
        year = lubridate::year(date),
        quarter = lubridate::quarter(date)
      )
    q2 <- g %>% dplyr::filter(quarter == 2L)
    q1 <- g %>% dplyr::filter(quarter == 1L)
    raw <- dplyr::inner_join(
      q2 %>% dplyr::select(year, gdpc1_q2 = gdpc1),
      q1 %>% dplyr::select(year, gdpc1_q1 = gdpc1),
      by = "year"
    ) %>%
      dplyr::mutate(
        observation_date = as.Date(paste0(year, "-04-01")),
        A191RL1Q225SBEA = ((gdpc1_q2 / gdpc1_q1)^4 - 1) * 100
      ) %>%
      dplyr::select(observation_date, A191RL1Q225SBEA)
  }
  if (is.null(raw)) {
    stop("Could not load Q2 GDP from FRED or local GDPC1.", call. = FALSE)
  }
  names(raw) <- c("date", "q2gdp")
  raw %>%
    dplyr::mutate(
      date = as.Date(date),
      year = lubridate::year(date),
      quarter = lubridate::quarter(date)
    ) %>%
    dplyr::filter(quarter == 2L) %>%
    dplyr::transmute(year, q2gdp = q2gdp)
}

abramowitz_q2gdp_for_election_years <- function(gdp_q2) {
  yrs <- abramowitz_election_years()
  gdp_q2 %>% dplyr::filter(year %in% yrs)
}

#' TERM = 1 if the incumbent party has held the White House for 2+ consecutive elections.
abramowitz_term_from_incumbent_party <- function(years, incumbent_party) {
  n <- length(years)
  term <- integer(n)
  for (i in seq_len(n)) {
    p <- incumbent_party[i]
    k <- 1L
    j <- i - 1L
    while (j >= 1L && identical(incumbent_party[j], p)) {
      k <- k + 1L
      j <- j - 1L
    }
    term[i] <- as.integer(k >= 2L)
  }
  term
}

abramowitz_fixed_predict <- function(juneapp, q2gdp, term, coefs = abramowitz_table5_coefs()) {
  coefs[["intercept"]] +
    coefs[["juneapp"]] * juneapp +
    coefs[["q2gdp"]] * q2gdp +
    coefs[["term"]] * term
}

abramowitz_predictor_vars <- function() {
  c("abramowitz_juneapp", "abramowitz_q2gdp", "abramowitz_term")
}

abramowitz_incumbent_lm_formula <- function(
  y = "algara_dep_incumbent_party_twoparty_vote"
) {
  stats::as.formula(paste(
    y,
    "~ abramowitz_juneapp + abramowitz_q2gdp + abramowitz_term"
  ))
}

#' Build Abramowitz covariates and left-join onto the yearly returns table.
abramowitz_merge_into_returns <- function(returns_yearly, papers_dir) {
  if (!requireNamespace("lubridate", quietly = TRUE)) {
    stop("Package 'lubridate' is required for Abramowitz covariates.", call. = FALSE)
  }
  ab_dir     <- file.path(papers_dir, "abramowitz")
  cache_dir  <- file.path(ab_dir, "ucsb_cache")
  fred_csv   <- file.path(ab_dir, "fred_A191RL1Q225SBEA.csv")
  gdpc1_path <- file.path(papers_dir, "algara", "GDPC1-2.csv")

  pres_years <- returns_yearly$year[returns_yearly$year >= 1940L &
    returns_yearly$year <= 2024L &
    (returns_yearly$year %% 4L) == 0L]
  pres_years <- sort(unique(pres_years))

  message("  UCSB Gallup approval (cached under replication_papers/abramowitz/ucsb_cache/) ...")
  ucsb_all <- abramowitz_fetch_all_ucsb(cache_dir)

  message("  FRED Q2 real GDP growth (A191RL1Q225SBEA) ...")
  gdp_q2 <- abramowitz_fetch_q2gdp_fred(
    gdpc1_path = gdpc1_path,
    fred_csv_path = fred_csv
  )

  juneapp <- dplyr::bind_rows(
    lapply(pres_years, abramowitz_juneapp_for_year, ucsb_polls = ucsb_all)
  )

  ab_cov <- returns_yearly %>%
    dplyr::filter(year %in% pres_years) %>%
    dplyr::arrange(year) %>%
    dplyr::transmute(
      year,
      incumbent_party = algara_dem_incumbent_party
    ) %>%
    dplyr::left_join(
      juneapp %>% dplyr::rename(abramowitz_juneapp = juneapp),
      by = "year"
    ) %>%
    dplyr::left_join(
      abramowitz_q2gdp_for_election_years(gdp_q2) %>%
        dplyr::rename(abramowitz_q2gdp = q2gdp),
      by = "year"
    ) %>%
    dplyr::mutate(
      abramowitz_term = abramowitz_term_from_incumbent_party(year, incumbent_party)
    ) %>%
    dplyr::select(
      year,
      abramowitz_juneapp,
      abramowitz_q2gdp,
      abramowitz_term
    )

  returns_yearly %>%
    dplyr::left_join(ab_cov, by = "year")
}
