#!/usr/bin/env Rscript
#
# US appendix — EBMA scored natively (SM robustness sentence).
#
# The main tables apply the EBMA (wisdom-of-crowds) weights to the mixture of
# component brms predictives, like every other scheme. Here EBMA is scored as
# defined by Montgomery et al. (2015): the normal mixture
# sum_k w_k N(mu_k, sigma2) at the component LFO point forecasts, with weights
# and shared variance from the same EM fit. Expanding window only (weights and
# sigma2 fit on earlier complete holdouts, >= 4), same scored elections.
# The point forecast (and so the RMSE) is the same in both versions.
#
# Run from app_us/ after 03 (and 02 for L_min = 8, 12, 14):
#   Rscript 04h_ebma_native.R
# Output: output/mdl_est/us_ebma_native_expanding.csv (one row per L_min)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})
source(file.path("R", "us_combiners.R"))
us_source_shared()

L_mins <- c(8L, 10L, 12L, 14L)
rows <- list()
for (L in L_mins) {
  f <- file.path("output", "mdl_est", paste0("us_brms_lfo_lpd_common_Lmin_", L, ".csv"))
  if (!file.exists(f)) { message("Skipping L_min = ", L, " (no LFO output)"); next }
  P <- us_load_panel(L)
  for (e in P$eval_years) {
    tr <- as.character(P$keep_years[P$keep_years < e]); ee <- as.character(e)
    fit <- fit_ebma_woc_holdout(
      pred_cal = P$mean[tr, P$models, drop = FALSE],
      outcome_cal = as.numeric(P$obs[tr]),
      pred_test = P$mean[ee, P$models, drop = FALSE],
      model_names = P$models, const = resolve_ebma_woc_const())
    w <- fit$weights[P$models] / sum(fit$weights)
    y <- P$obs[[ee]]
    rows[[length(rows) + 1L]] <- tibble(
      L_min = L, year = e, sigma = sqrt(fit$sigma2),
      lpd_native = ebma_normal_lpd(y, P$mean[ee, P$models], w, fit$sigma2),
      lpd_hybrid = uc_log_sum_exp(log(w) + P$lpd[ee, P$models]),
      pred_mean = sum(w * P$mean[ee, P$models]), observed = y)
  }
}
out <- bind_rows(rows) |>
  group_by(L_min) |>
  summarise(n_years = n(), elpd_native = sum(lpd_native), elpd_hybrid = sum(lpd_hybrid),
            rmse = sqrt(mean((pred_mean - observed)^2)),
            sigma_min = min(sigma), sigma_max = max(sigma), .groups = "drop")
path <- file.path("output", "mdl_est", "us_ebma_native_expanding.csv")
write_csv(out, path)
print(as.data.frame(out), digits = 4)
message("Wrote: ", path)
