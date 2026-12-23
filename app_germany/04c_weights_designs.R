#!/usr/bin/env Rscript
#
# Germany step 4c — combiner weights per lead under two designs (fast, no brms).
#
# Separately runnable weighting step: reads the stored LFO log-lik / prediction
# RDS from 04_estimation.R (L = 10, untagged) and 04b_L_robustness.R (_L8, _L12)
# and computes, for every lead, Bayesian stacking (alpha = 1),
# stacking, EBMA (WoC), Pseudo-BMA(+), equal weights and best model so far
#   • expanding window: weights for election e fit on earlier holdouts only
#                       (>= 4 calibration elections)  — main evaluation
#   • pooled:           weights fit on the scored elections — in-sample description
#                       (plain stacking is an upper bound there by construction)
# Both designs are scored on the same elections (2005–2025 at L = 10).
# Also runs the alpha sweep for Bayesian stacking (expanding window).
#
# Run from app_germany/:  Rscript 04c_weights_designs.R
#
# Outputs (output/mdl_est/, tag "" = L10, "_L8", "_L12"):
#   de_bs_designs_scores{tag}.csv    lead × election × method × design
#   de_bs_designs_weights{tag}.csv   weights (+ BS importance-sampling ESS)
#   de_bs_designs_by_lead{tag}.csv   elpd / RMSE per lead
#   de_bs_designs_averaged{tag}.csv  averaged over leads (+ #leads beating poll)
#   de_bs_alpha_sweep{tag}.csv       alpha sweep, by lead × election
#   de_bs_alpha_sweep_averaged.csv   alpha sweep averaged over leads (all L)

source("setup.R")
source("R/de_expanding_weights.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 04c weights (expanding + pooled)",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

mdl_dir    <- "output/mdl_est"
min_prior  <- 4L
ebma_const <- 0.05
alphas     <- c(0.05, 0.1, 0.25, 0.5, 1, 2, 4)
# L = 10 uses the main 04 outputs (untagged), as in 04b_L_robustness.R.
runs <- c(L10 = "", L8 = "_L8", L12 = "_L12")
alpha_runs <- c("L10", "L12")

alpha_avg <- list()
for (nm in names(runs)) {
  tag <- runs[[nm]]
  log_section(sprintf("%s (tag '%s')", nm, tag))
  rd <- function(x) readRDS(file.path(mdl_dir, paste0(x, tag, ".rds")))
  need <- file.path(mdl_dir, paste0(c("de_loglik_fund", "de_loglik_poll", "de_pred_fund",
                                      "de_pred_poll"), tag, ".rds"))
  if (!all(file.exists(need))) {
    if (nzchar(tag)) {
      message("Skipping ", nm, ": LFO outputs missing (run 04b_L_robustness.R): ",
              paste(basename(need[!file.exists(need)]), collapse = ", "))
      next
    }
    stop("Missing L = 10 LFO outputs; run 04_estimation.R first.", call. = FALSE)
  }
  loglik_fund <- rd("de_loglik_fund"); loglik_poll <- rd("de_loglik_poll")
  pred_fund   <- rd("de_pred_fund");   pred_poll   <- rd("de_pred_poll")

  res <- compute_de_weights_designs(loglik_fund, loglik_poll, pred_fund, pred_poll,
                                    min_prior = min_prior, ebma_const = ebma_const)
  sm <- summarise_de_scores(res$scores)
  out <- function(x, base) {
    p <- file.path(mdl_dir, paste0(base, tag, ".csv"))
    write_csv(x, p); message("Wrote: ", p)
  }
  out(res$scores, "de_bs_designs_scores")
  out(res$weights, "de_bs_designs_weights")
  out(sm$by_lead, "de_bs_designs_by_lead")
  out(sm$averaged %>% mutate(L = as.integer(sub("L", "", nm))), "de_bs_designs_averaged")
  print(as.data.frame(sm$averaged), digits = 4)
  # Pooled plain stacking is fit on the scored elections, so at every lead it
  # must reach the highest in-sample elpd among all fixed-weight schemes.
  chk <- sm$by_lead %>% filter(design == "pooled", !method %in% c("poll", "fundamental")) %>%
    group_by(lead) %>%
    summarise(gap = max(elpd[method != "stacking"]) - elpd[method == "stacking"], .groups = "drop")
  message(sprintf("  pooled stacking upper bound: max gap to best other scheme %.2e (%d leads violate)",
                  max(chk$gap), sum(chk$gap > 1e-8)))
  message(sprintf("  min BS ESS: %.0f",
                  min(res$weights$bs_ess, na.rm = TRUE)))

  if (nm %in% alpha_runs) {
    sw <- de_alpha_sweep(loglik_fund, loglik_poll, pred_fund, pred_poll,
                         alphas = alphas, min_prior = min_prior)
    out(sw, "de_bs_alpha_sweep")
    alpha_avg[[nm]] <- sw %>%
      group_by(alpha, lead) %>%
      summarise(elpd = sum(lpd), rmse = sqrt(sum(sse) / sum(n_parties)) * 100,
                w_poll = mean(w_poll), min_ess = min(ess), .groups = "drop") %>%
      group_by(alpha) %>%
      summarise(elpd = mean(elpd), rmse = mean(rmse), min_ess = min(min_ess),
                .groups = "drop") %>%
      mutate(L = as.integer(sub("L", "", nm)))
  }
}

alpha_tbl <- bind_rows(alpha_avg)
write_csv(alpha_tbl, file.path(mdl_dir, "de_bs_alpha_sweep_averaged.csv"))
print(as.data.frame(alpha_tbl), digits = 4)

elapsed <- proc.time() - .t_start
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
