#!/usr/bin/env Rscript
#
# US pipeline step 2 — leave-future-out (LFO) estimation for all nine component
# models. Slow (hours): one brms Gaussian refit per model × held-out election.
#
# Run from app_us/:
#   Rscript 02_estimation.R
#   L_MIN=8 Rscript 02_estimation.R   # optional override (default 10)
#
# Inputs:
#   input/data/yearly_returns_and_covariates.csv   (from 01_prepare_data.R)
#
# Outputs (under output/mdl_est/):
#   us_brms_lfo_draws_common_Lmin_{L}_S{ndraws}.rds
#       nested list: model -> year -> numeric vector of posterior predictive draws
#   us_brms_lfo_lpd_common_Lmin_{L}.csv
#       one row per model × holdout year: observed, lpd, WAIC pieces, n_train
#
# LFO design:
#   Elections are ordered chronologically. For holdout index e = L_min+1 … E,
#   each model is fit on years 1:(e-1) (complete cases for that model only) and
#   used to predict year e. The first L_min elections are training-only (no score).
#   With L_min=10 and 1940…2024, the first scored holdout is 1980.
#
# Shared outcome (all nine models):
#   algara_dep_incumbent_party_twoparty_vote
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(brms)
  library(tibble)
})

options(warn = 1)  # show warnings immediately, not collected at end

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

# --- Parameters (03_post_estimation.R / figures must use the same L_min, ndraws) ---
L_min  <- as.integer(Sys.getenv("L_MIN", unset = "10"))  # min training elections
ndraws <- 2000  # posterior predictive draws stored per held-out election
seed   <- 123
iter   <- 2000
warmup <- 1000

repo_root <- normalizePath(getwd())
in_path   <- file.path(repo_root, "input", "data", "yearly_returns_and_covariates.csv")
out_dir   <- file.path(repo_root, "output", "mdl_est")
fair_r    <- file.path(repo_root, "R", "fair_presidential.R")
if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
if (!file.exists(fair_r)) stop("Missing Fair helpers: ", fair_r)
source(fair_r, local = TRUE)

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 02 Estimation (LFO, brms)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

df        <- readr::read_csv(in_path, show_col_types = FALSE) %>% arrange(year)
# Fair: keep fair_I numeric ±1 so interactions are products (Fair 2009), not
# factor×covariate expansions. Main effect fair_I is the same linear contrast.
years_all <- sort(unique(df$year))
E         <- length(years_all)
if (E <= L_min) stop("Need E > L_min; got E=", E, " L_min=", L_min)

message(sprintf("  L_min=%d  ndraws=%d  seed=%d  iter=%d  warmup=%d",
                L_min, ndraws, seed, iter, warmup))
message(sprintf("  Elections: %d total, %d held-out (LFO)", E, E - L_min))

# --- Model specs: same DV, published linear predictors, Gaussian likelihood ---
y_common <- "algara_dep_incumbent_party_twoparty_vote"

source(file.path(repo_root, "R", "abramowitz_time_for_change.R"), local = TRUE)
source(file.path(repo_root, "R", "erikson_wlezien_presidential.R"), local = TRUE)
source(file.path(repo_root, "R", "hibbs_bread_peace.R"), local = TRUE)
source(file.path(repo_root, "R", "campbell_trial_heat.R"), local = TRUE)

models_brms <- list(
  algara = list(
    y          = y_common,
    predictors = c(
      "algara_incumbent_party_generic_ballot",
      "algara_bootstrapped_pres_approval"
    ),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      algara_incumbent_party_generic_ballot +
                      algara_bootstrapped_pres_approval)
  ),
  lockerbie = list(
    y          = y_common,
    predictors = c(
      "lockerbie_indep_expectation_economic_NYWorseJ",
      "lockerbie_indep_log_time_party_in_power_presidency"
    ),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      lockerbie_indep_expectation_economic_NYWorseJ +
                      lockerbie_indep_log_time_party_in_power_presidency)
  ),
  tien = list(
    y          = y_common,
    predictors = c("tien_indep_julypop", "tien_indep_gnpchan"),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      tien_indep_julypop + tien_indep_gnpchan)
  ),
  saeki = list(
    y          = y_common,
    predictors = c(
      "saeki_indep_approval",
      "saeki_indep_gdp_truncated",
      "saeki_indep_partisan_shift"
    ),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      saeki_indep_approval + saeki_indep_gdp_truncated +
                      saeki_indep_partisan_shift)
  ),
  fair = list(
    y          = y_common,
    predictors = fair_predictor_vars(),
    # fair_I numeric ±1; interactions match Fair (2009) OLS structure
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      fair_G + fair_P + fair_Z +
                      fair_DPER:fair_I + fair_DUR:fair_I + fair_WAR:fair_I +
                      fair_I)
  ),
  abramowitz = list(
    y          = y_common,
    predictors = abramowitz_predictor_vars(),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      abramowitz_juneapp + abramowitz_q2gdp + abramowitz_term)
  ),
  erikson_wlezien = list(
    y          = y_common,
    predictors = erikson_wlezien_predictor_vars(),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      erikson_wlezien_poll + erikson_wlezien_lei)
  ),
  hibbs = list(
    y          = y_common,
    predictors = hibbs_predictor_vars(),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      hibbs_popw16p + hibbs_fatalities_thousands)
  ),
  campbell = list(
    y          = y_common,
    predictors = campbell_predictor_vars(),
    formula    = bf(algara_dep_incumbent_party_twoparty_vote ~
                      campbell_trialheat + campbell_q2gdp)
  )
)
model_names <- names(models_brms)

fit_once <- function(train_df, spec) {
  brm(
    formula = spec$formula,
    data    = train_df,
    family  = gaussian(),
    chains  = 4,
    iter    = iter,
    warmup  = warmup,
    seed    = seed,
    refresh = 0
  )
}

# Stable log-sum-exp / log-mean-exp for averaging log-likelihood draws into lpd.
log_sum_exp <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(-Inf)
  m <- max(x)
  m + log(sum(exp(x - m)))
}

log_mean_exp <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  log_sum_exp(x) - log(length(x))
}

# Compile Stan once on the earliest L_min elections; later folds use update().
# Models with <3 complete training rows in that window are skipped entirely.
log_section("Compiling base fits on earliest training window (brms)")
base_fits        <- list()
base_train_years <- years_all[1:L_min]
for (m in names(models_brms)) {
  spec   <- models_brms[[m]]
  needed <- c("year", spec$y, spec$predictors)
  base_train <- df %>%
    filter(year %in% base_train_years) %>%
    select(any_of(needed)) %>%
    filter(if_all(all_of(needed), ~ !is.na(.)))
  if (nrow(base_train) < 3) {
    base_fits[[m]] <- NULL
    next
  }
  message(sprintf("  [%s]   compiling: %s  (n=%d)",
                  format(Sys.time(), "%H:%M:%S"), m, nrow(base_train)))
  base_fits[[m]] <- fit_once(base_train, spec)
}

draws    <- setNames(vector("list", length(model_names)), model_names)
for (m in names(draws)) draws[[m]] <- list()
lpd_rows <- list()

log_section("Sequential LFO refits (brms)")
n_holdout <- E - L_min
for (e_idx in (L_min + 1):E) {
  y_oos      <- years_all[[e_idx]]
  years_past <- years_all[1:(e_idx - 1)]
  e_num      <- e_idx - L_min
  message(sprintf("[%s] Election %d/%d — hold-out: %d  (training on %d elections)",
                  format(Sys.time(), "%H:%M:%S"), e_num, n_holdout, y_oos, length(years_past)))

  for (m in names(models_brms)) {
    spec <- models_brms[[m]]
    if (is.null(base_fits[[m]])) next

    needed  <- c("year", spec$y, spec$predictors)
    # Complete-case filter is *per model*: early missing covariates just shrink
    # that model's training n; the fold is skipped only if train < 3 or test ≠ 1.
    train_m <- df %>%
      filter(year %in% years_past) %>%
      select(any_of(needed)) %>%
      filter(if_all(all_of(needed), ~ !is.na(.)))
    test_m <- df %>%
      filter(year == y_oos) %>%
      select(any_of(needed)) %>%
      filter(if_all(all_of(needed), ~ !is.na(.)))

    if (nrow(train_m) < 3 || nrow(test_m) != 1) next

    message(sprintf("  [%s]   model: %-16s  n_train=%d",
                    format(Sys.time(), "%H:%M:%S"), m, nrow(train_m)))
    fit        <- update(base_fits[[m]], newdata = train_m, recompile = FALSE)
    pred_draws <- as.numeric(
      brms::posterior_predict(fit, newdata = test_m, ndraws = ndraws, seed = seed)
    )
    draws[[m]][[as.character(y_oos)]] <- pred_draws

    # Pointwise LFO lpd = log mean predictive density of the observed outcome.
    # p_waic = Var_s(log_lik_s) so 03 can form WAIC-lfo weights (elpd = lpd - p_waic).
    ll_draws <- as.numeric(brms::log_lik(fit, newdata = test_m))
    observed <- as.numeric(test_m[[spec$y]][[1]])
    lpd_val  <- log_mean_exp(ll_draws)
    p_waic   <- stats::var(ll_draws)
    lpd_rows[[length(lpd_rows) + 1]] <- tibble::tibble(
      year            = y_oos,
      model           = m,
      outcome         = spec$y,
      observed        = observed,
      lpd             = lpd_val,
      pd              = exp(lpd_val),
      p_waic          = p_waic,
      elpd_waic_point = lpd_val - p_waic,
      n_train         = nrow(train_m)
    )
  }
}

draws_path <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
lpd_path   <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))

log_section("Writing outputs")
saveRDS(draws, draws_path)
readr::write_csv(bind_rows(lpd_rows), lpd_path)

message("Wrote: ", draws_path)
message("Wrote: ", lpd_path)

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
