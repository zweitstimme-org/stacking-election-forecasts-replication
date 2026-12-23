#!/usr/bin/env Rscript
#
# Germany pipeline step 4 — Dirichlet brms LFO + per-lead stacking / combiners.
# Very slow (many hours): fundamental + one poll model per lead, refit each LFO fold.
#
# Run from app_germany/:
#   Rscript 04_estimation.R
#
# Input:  output/data/model_data.rds
# Outputs (output/mdl_est/): de_loglik_*.rds, de_pred_*.rds, de_weights_by_lead.rds,
#   de_elpd_by_model.csv, de_woc_by_lead.rds, coef draws, …
#
# Design (see R/de_lfo_estimation.R):
#   • Two model types stacked per lead: fundamentals vs poll-at-lead.
#   • L = minimum training elections; first holdout is election index L+1.
#   • Weights (stacking / Pseudo-BMA(+) / WAIC / WoC) are fit once per lead on
#     all LFO holdouts — not fully prospective at scoring time.
#   • Revision: Bayesian stacking and the expanding-window design (weights fit
#     on earlier holdouts only) are computed in the separately runnable, fast
#     step 04c_weights_designs.R from the RDS written here (no refit needed).
#

source("setup.R")
source("input/model_code/dirichlet_family.R")
source("R/de_lfo_estimation.R")
source("R/de_ebma_woc.R")

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 04 Estimation (LFO)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

# ============================================================
# Parameters
# ============================================================

L          <- 10    # min training elections; holdouts = elections (L+1):N
seed       <- 123
iter       <- 1000
warmup     <- 500
chains     <- 4

# Must match 03_prepare_model_data.R lead grid.
desired_leads <- c(seq(2, 163, by = 7), 82, 165)

# ============================================================
# Load data
# ============================================================

log_section("Loading data")
dat_cbn <- readRDS("output/data/model_data.rds")

elecs <- sort(unique(dat_cbn$election))
N     <- length(elecs)
n_lfo <- N - L

message(sprintf("  L=%d  seed=%d  iter=%d  warmup=%d  chains=%d", L, seed, iter, warmup, chains))
message(sprintf("  Elections: %d total, %d held-out (LFO)", N, n_lfo))
message(sprintf("  Forecast leads: %d", length(desired_leads)))

# ============================================================
# Fit base models on full data (Stan compile once; LFO uses update())
# ============================================================

log_section("Compiling base fundamental model")
# Fundamentals: lagged vote + chancellor + long-run polls (200–230 days).
# Log-link Dirichlet includes intercept: α = exp(α0 + Xβ). α0 scales
# concentration (cancels in the mean); there is no separate precision ψ.
brm_fund_model <- brm_dirich(
  voteshare | vint(Ke) ~ lr_voteshare_l1 + chancellor_party + lr_polls_200_230,
  stanvars = stanvars,
  data     = dat_cbn,
  iter     = iter, warmup = warmup, chains = chains, seed = seed
)

log_section(sprintf("Compiling base poll models (%d leads)", length(desired_leads)))
# Poll-at-lead: ALR/log-ratio of DLM latent support at that horizon only.
# Same log-link Dirichlet with intercept: α = exp(α0 + δ P^l).
brm_poll_model_list <- vector("list", length(desired_leads))
for (i in seq_along(desired_leads)) {
  mt_string <- paste("lr_mt", desired_leads[i], sep = "_")
  mdl_form  <- as.formula(paste("voteshare | vint(Ke) ~", mt_string))

  if (i == 1) {
    message(sprintf("  [%s]   compiling lead %d (lead %d/%d)",
                    format(Sys.time(), "%H:%M:%S"), desired_leads[i], i, length(desired_leads)))
    brm_poll_model_list[[i]] <- brm_dirich(
      mdl_form, stanvars = stanvars, data = dat_cbn,
      iter = iter, warmup = warmup, chains = chains, seed = seed
    )
  } else {
    message(sprintf("  [%s]   updating lead %d (%d/%d)",
                    format(Sys.time(), "%H:%M:%S"), desired_leads[i], i, length(desired_leads)))
    brm_poll_model_list[[i]] <- update(
      brm_poll_model_list[[1]],
      newdata  = dat_cbn,
      formula. = mdl_form,
      recompile = FALSE
    )
  }
}

# ============================================================
# LFO loop — log-likelihoods, predictions, coefficients, weights
# ============================================================

log_section("Sequential LFO refits")
run_de_lfo(
  L = L,
  dat_cbn = dat_cbn,
  desired_leads = desired_leads,
  tag = "",
  brm_fund_model = brm_fund_model,
  brm_poll_model_list = brm_poll_model_list,
  iter = iter,
  warmup = warmup,
  chains = chains,
  seed = seed
)

log_section("Writing outputs")
message("Wrote: output/mdl_est/de_loglik_fund.rds")
message("Wrote: output/mdl_est/de_loglik_poll.rds")
message("Wrote: output/mdl_est/de_weights_by_lead.rds")
message("Wrote: output/mdl_est/de_elpd_by_model.csv")
message("(plus pred / draws / coef RDS — see run_de_lfo)")

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
