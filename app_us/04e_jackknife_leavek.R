#!/usr/bin/env Rscript
#
# Appendix: jackknife leave-k-out stacking plots (k = 1, 2, 3).
# For each leave-k subset of the nine-model pool, recompute stacking RMSE/ELPD
# and overlay against the full-pool stacking reference from 03.
#
# Run from app_us/ after 03_post_estimation.R:
#   Rscript 04e_jackknife_leavek.R
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

options(warn = 1)

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

L_min    <- as.integer(Sys.getenv("L_MIN", unset = "10"))
ndraws   <- 2000L
seed     <- 123L
leave_ks <- c(1L, 2L, 3L)

repo_root <- normalizePath(getwd())
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

source(file.path(repo_root, "R", "performance_subsets.R"), local = TRUE)

draws_path   <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
lpd_path     <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))
results_path <- file.path(out_dir, paste0("us_brms_results_table_common_Lmin_", L_min, ".csv"))
eval_path    <- file.path(out_dir, paste0("us_brms_eval_years_common_Lmin_", L_min, ".csv"))

stopifnot(file.exists(draws_path), file.exists(lpd_path), file.exists(results_path))

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04e Jackknife leave-k plots", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))

draws       <- readRDS(draws_path)
lpd_long    <- read_csv(lpd_path, show_col_types = FALSE) |>
  filter(is.finite(lpd)) |>
  mutate(year = as.integer(year))
results_tbl <- read_csv(results_path, show_col_types = FALSE)
all_models  <- sort(names(draws))

eval_years <- if (file.exists(eval_path)) {
  read_csv(eval_path, show_col_types = FALSE) |>
    filter(combiner) |>
    pull(year) |>
    sort()
} else {
  NULL
}

ref_tbl <- results_tbl |>
  filter(name == "Stacking") |>
  transmute(name, rmse, elpd_lfo)

n_pool     <- length(all_models)
ref_label  <- paste0("Full pool (stacking, ", n_pool, " models)")

jackknife_rows <- list()

for (k in leave_ks) {
  log_section(sprintf("Leave-%d-out (%d subsets)", k, choose(n_pool, k)))
  eval_k <- eval_jackknife_leavek(
    all_models = all_models,
    leave_k    = k,
    draws      = draws,
    lpd_long   = lpd_long,
    ndraws     = ndraws,
    seed       = seed,
    eval_years = eval_years
  )
  if (is.null(eval_k)) {
    message("No valid subsets for leave_k=", k)
    next
  }
  jackknife_rows[[length(jackknife_rows) + 1L]] <- eval_k

  perf_xlim <- perf_axis_limits(-c(ref_tbl$rmse, eval_k$rmse))
  perf_ylim <- perf_axis_limits(c(ref_tbl$elpd_lfo, eval_k$elpd_lfo))
  fig_path  <- file.path(fig_dir, paste0("fig_usapp_jackknife_leave", k, ".pdf"))

  save_jackknife_leavek_plot(
    subset_results = eval_k,
    reference_tbl  = ref_tbl,
    fig_path       = fig_path,
    leave_k        = k,
    n_pool         = n_pool,
    ref_label      = ref_label,
    perf_xlim      = perf_xlim,
    perf_ylim      = perf_ylim
  )
  message("Wrote: ", fig_path)
}

if (length(jackknife_rows)) {
  jack_out <- bind_rows(jackknife_rows) |>
    mutate(
      models = vapply(models, function(x) paste(x, collapse = "+"), character(1))
    )
  csv_path <- file.path(out_dir, paste0("us_brms_jackknife_leavek_common_Lmin_", L_min, ".csv"))
  write_csv(jack_out, csv_path)
  message("Wrote: ", csv_path)
}

message("Done.")
