#!/usr/bin/env Rscript
#
# Germany pipeline shared setup — sourced by 01–05 / 04b.
# Loads tidyverse, brms, loo, rstan; defines party labels, DLM helper
# process_election_data(), and numeric utilities (log_sum_exp, ALR helpers).
# EBMA WoC also needs EBMAforecast (checked in R/de_ebma_woc.R).
#

options(warn = 1)  # show warnings immediately, not collected at end

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

# ============================================================
# Packages
# ============================================================

p_needed <- c("tidyverse", "brms", "loo", "rstan")

# Packages are installed once by install_packages.R (repo root / `make setup`),
# not mid-pipeline: an R upgrade leaves the new library empty, and installing
# rstan / brms from inside a pipeline step takes long and fails silently.
p_missing <- p_needed[!vapply(p_needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(p_missing) > 0) {
  stop("Missing R packages: ", paste(p_missing, collapse = ", "),
       ". Run `Rscript install_packages.R` (or `make setup`) from the repo root.",
       call. = FALSE)
}
suppressPackageStartupMessages(
  invisible(lapply(p_needed, library, character.only = TRUE))
)
rm(p_needed, p_missing)

# ============================================================
# Helper functions
# ============================================================

party_labeller_eng <- function(variable, value) {
  party_names <- list(
    'cdu' = "CDU/CSU",
    'fdp' = "FDP",
    'gru' = "B'90/The Greens",
    'lin' = "The Left",
    'spd' = "SPD",
    "afd" = "AfD",
    "bsw" = "BSW",
    "oth" = "Other"
  )
  return(party_names[as.character(value)])
}

# Left-to-right party order (political spectrum) for x-axes and facet strips.
de_party_order <- c("lin", "bsw", "spd", "gru", "fdp", "cdu", "afd", "oth")

de_party_labels <- c(
  lin = "The Left",
  bsw = "BSW",
  spd = "SPD",
  gru = "B'90/The Greens",
  fdp = "FDP",
  cdu = "CDU/CSU",
  afd = "AfD",
  oth = "Other"
)

de_party_levels <- function(parties = de_party_order) {
  parties <- parties[parties %in% names(de_party_labels)]
  unname(de_party_labels[parties])
}

de_party_label_factor <- function(party, parties = de_party_order) {
  parties <- parties[parties %in% names(de_party_labels)]
  factor(unname(de_party_labels[party]), levels = de_party_levels(parties))
}

# Estimate latent party support via a DLM Stan model for a single election.
process_election_data <- function(elec,
                                  btw_elections, btw_polls,
                                  parties_to_include_all = c("cdu", "spd", "fdp", "gru", "lin", "afd", "bsw"),
                                  mdl_code = "input/model_code/random_walk_dlm_missing.stan",
                                  days_prior_to_election = 365,
                                  Nchains = 10, Niter = 200) {
  require(dplyr)
  require(tidyr)
  require(rstan)

  start_date <- elec - days_prior_to_election

  parties_in_elec <- btw_elections %>%
    filter(election_date == !!elec) %>%
    pull(party) %>% as.vector()
  parties_to_include <- parties_to_include_all[parties_to_include_all %in% parties_in_elec]
  K <- length(parties_to_include)

  polls <- btw_polls %>%
    filter(date < elec & date > start_date) %>%
    arrange(date)

  all_dates <- seq.Date(from = start_date, to = elec, by = "1 day")
  polls$t <- match(polls$date, all_dates)

  polls <- polls %>%
    group_by(t, days_to_election, date) %>%
    summarise(
      across(all_of(parties_to_include), ~ mean(.x, na.rm = TRUE)),
      sample_size = sum(sample_size),
      n_polls = n()
    ) %>%
    ungroup() %>%
    arrange(t)

  time_line       <- 1:days_prior_to_election
  are_there_polls <- as.numeric(time_line %in% polls$t)
  y               <- t(as.matrix(polls[, parties_to_include]))
  time            <- polls$t
  y[is.na(y)]     <- 0

  N      <- ncol(y)
  T      <- max(time_line)
  t_to_obs        <- rep(0, T)
  t_to_obs[time]  <- 1:N

  stan_data <- list(
    T = T, N = N, K = K,
    y = y / 100,
    time = time,
    update = t_to_obs,
    m0 = rep(1 / K, K),
    C0 = diag(rep(10, K)),
    run_backward_sampling = 0
  )

  fit <- stan(
    file   = mdl_code,
    data   = stan_data,
    chains = Nchains,
    cores  = Nchains,
    iter   = Niter,
    seed   = 1233452
  )

  post <- extract(fit)
  m    <- apply(post$m, c(2, 3), mean)
  colnames(m) <- parties_to_include

  m_df <- as.data.frame(m) %>%
    mutate(t = row_number()) %>%
    pivot_longer(cols = -t, names_to = "party", values_to = "value") %>%
    rename("days_prior_to_elec" = t) %>%
    mutate(
      election      = year(elec),
      election_date = elec,
      date_poll     = rep(all_dates, K)
    )

  return(m_df)
}

# ============================================================
# Numeric utilities
# ============================================================

log_sum_exp <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(-Inf)
  m <- max(x); m + log(sum(exp(x - m)))
}

log_mean_exp <- function(x) {
  log_sum_exp(x) - log(length(x))
}

sum_log_ratios <- function(loglik, ids = NULL) {
  if (!is.null(ids)) loglik <- loglik[, ids, drop = FALSE]
  rowSums(loglik)
}

rbind_print <- function(...) round(rbind(...), digits = 2)

inverse_alr <- function(alr_values) {
  exp_values  <- exp(alr_values)
  denominator <- 1 + sum(exp_values)
  c(exp_values / denominator)
}
