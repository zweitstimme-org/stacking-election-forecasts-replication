#!/usr/bin/env Rscript
#
# Germany pipeline step 2 — random-walk DLM latent poll estimates per election.
# Slow (hours): one Stan fit per BTW in the 365 days before election day.
#
# Run from app_germany/:
#   Rscript 02_dlm_estimation.R
#
# Input:  output/data/btw_data.RData (from 01)
# Output: output/dlm_est/res_dlm_elec_YYYY.rds  (long party × day latent shares)
#
# Always refits all elections (no skip-if-exists). Stan model:
#   input/model_code/random_walk_dlm_missing.stan via setup.R::process_election_data().
# "oth" is not estimated here; residual mass is filled in 03_prepare_model_data.R.
#

source("setup.R")

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 02 DLM Estimation", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

log_section("Loading data")
load("output/data/btw_data.RData")
election_dates <- as.Date(unique(btw_elections$election_date))
message(sprintf("  %d elections to process", length(election_dates)))

if (!dir.exists("output/dlm_est")) dir.create("output/dlm_est", recursive = TRUE)

log_section("Estimating DLM per election")
for (i in seq_along(election_dates)) {
  yr <- year(election_dates[i])
  message(sprintf("[%s] Election %d/%d — %d",
                  format(Sys.time(), "%H:%M:%S"), i, length(election_dates), yr))

  mdl <- process_election_data(
    election_dates[i],
    btw_elections        = btw_elections,
    btw_polls            = btw_polls,
    mdl_code             = "input/model_code/random_walk_dlm_missing.stan",
    days_prior_to_election = 365,
    Nchains              = 10,
    Niter                = 200
  )

  out_path <- file.path("output/dlm_est", paste0("res_dlm_elec_", yr, ".rds"))
  saveRDS(mdl, file = out_path)
  message(sprintf("  [%s]   wrote: %s", format(Sys.time(), "%H:%M:%S"), out_path))
}

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
