#!/usr/bin/env Rscript
#
# Appendix: performance of every non-empty model subset under stacking /
# Pseudo-BMA(+) / WAIC (leave-subset-out style enumeration).
# Requires 02 + 03 outputs. Run from app_us/:
#   Rscript 04b_performance_subsets.R
#
# Writes fig_usapp_performance_subsets*.pdf and us_brms_subset_eval_*.csv.
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(tidyr)
  library(loo)
})

options(warn = 1)

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

# --- Parameters (must match 02/03) ---
L_min        <- as.integer(Sys.getenv("L_MIN", unset = "10"))
ndraws       <- 2000L
seed         <- 123L
update_every <- 2L

repo_root <- normalizePath(getwd())
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

source(file.path(repo_root, "R", "performance_subsets.R"), local = TRUE)

draws_path   <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
lpd_path     <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))
results_path <- file.path(out_dir, paste0("us_brms_results_table_common_Lmin_", L_min, ".csv"))
eval_path    <- file.path(out_dir, paste0("us_brms_eval_years_common_Lmin_", L_min, ".csv"))
fig_path     <- file.path(fig_dir, "fig_usapp_performance_subsets.pdf")
csv_path     <- file.path(out_dir, paste0("us_brms_subset_eval_common_Lmin_", L_min, ".csv"))

stopifnot(file.exists(draws_path), file.exists(lpd_path), file.exists(results_path))

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04b Performance subsets", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

draws       <- readRDS(draws_path)
lpd_long    <- read_csv(lpd_path, show_col_types = FALSE) |>
  filter(is.finite(lpd)) |>
  mutate(year = as.integer(year))
results_tbl <- read_csv(results_path, show_col_types = FALSE)
all_models  <- sort(names(draws))

# Same scored years as 03_post_estimation.R so subset RMSE/ELPD match the
# reference points from us_brms_results_table_*.csv.
eval_years <- if (file.exists(eval_path)) {
  read_csv(eval_path, show_col_types = FALSE) |>
    filter(combiner) |>
    pull(year) |>
    sort()
} else {
  NULL
}
if (!is.null(eval_years)) {
  message("Eval years (from 03): ", paste(eval_years, collapse = ", "))
}

ref_tbl <- results_tbl |>
  filter(name %in% c("Stacking", "Pseudo-BMA", "Pseudo-BMA+", "WAIC")) |>
  transmute(name, rmse, elpd_lfo)

perf_xlim <- perf_axis_limits(-ref_tbl$rmse)
perf_ylim <- perf_axis_limits(ref_tbl$elpd_lfo)

subset_rows  <- list()
seen_keys    <- character()
n_subset_done <- 0L

add_subset_rows <- function(
    eval_tbl,
    phase,
    left_out = NA_character_,
    highlight = FALSE,
    label = NULL) {
  if (is.null(eval_tbl) || nrow(eval_tbl) == 0L) {
    return(invisible(0L))
  }
  added <- 0L
  for (i in seq_len(nrow(eval_tbl))) {
    row_i <- eval_tbl[i, ]
    key_i <- subset_method_key(row_i$models[[1L]], row_i$method[[1L]])
    if (key_i %in% seen_keys) {
      next
    }
    seen_keys <<- c(seen_keys, key_i)
    label_i <- if (!is.null(label) && row_i$method[[1L]] == "stacking") {
      label
    } else if (highlight) {
      paste0(combined_method_label(row_i$method[[1L]]), " · full pool")
    } else {
      NA_character_
    }
    subset_rows[[length(subset_rows) + 1L]] <<- tibble::tibble(
      subset_key  = row_i$subset_key[[1L]],
      models      = row_i$models,
      n_models    = row_i$n_models[[1L]],
      method      = row_i$method[[1L]],
      method_name = row_i$method_name[[1L]],
      n_years     = row_i$n_years[[1L]],
      rmse        = row_i$rmse[[1L]],
      elpd_lfo    = row_i$elpd_lfo[[1L]],
      phase       = phase,
      left_out    = left_out,
      label       = label_i,
      highlight   = highlight
    )
    added <- added + 1L
  }
  invisible(added)
}

maybe_save_plot <- function(progress_label, force = FALSE) {
  if (length(subset_rows) == 0L) {
    return(invisible(NULL))
  }
  if (!force && n_subset_done %% update_every != 0L) {
    return(invisible(NULL))
  }
  sub_tbl <- bind_rows(subset_rows)
  save_performance_subsets_plot(
    subset_results   = sub_tbl,
    reference_tbl    = ref_tbl,
    fig_path         = fig_path,
    progress_label   = progress_label,
    perf_xlim        = perf_xlim,
    perf_ylim        = perf_ylim
  )
  message("Updated plot: ", fig_path)
}

evaluate_subset <- function(models, phase, left_out = NA_character_, highlight = FALSE, label = NULL) {
  eval_tbl <- eval_combined_subset(
    models,
    draws      = draws,
    lpd_long   = lpd_long,
    ndraws     = ndraws,
    seed       = seed,
    eval_years = eval_years
  )
  add_subset_rows(eval_tbl, phase, left_out = left_out, highlight = highlight, label = label)
  n_subset_done <<- n_subset_done + 1L
  invisible(eval_tbl)
}

log_section("Phase 1 — jackknife (leave-one-out, all schemes)")

for (m in all_models) {
  evaluate_subset(
    setdiff(all_models, m),
    phase    = "jackknife",
    left_out = m,
    label    = paste0("w/o ", us_model_short(m))
  )
  maybe_save_plot(sprintf(
    "Jackknife: %d / %d subsets (%d rows)",
    n_subset_done,
    length(all_models),
    length(subset_rows)
  ))
}

maybe_save_plot("Jackknife complete", force = TRUE)

log_section("Phase 2 — all subsets (randomized, all schemes)")

all_subsets <- all_model_subsets(all_models)
set.seed(seed)
all_subsets <- sample(all_subsets)
n_total     <- length(all_subsets)
full_key    <- subset_key(all_models)

for (i in seq_along(all_subsets)) {
  models_i <- all_subsets[[i]]
  key_i    <- subset_key(models_i)

  already <- vapply(COMBINED_METHODS, function(meth) {
    subset_method_key(models_i, meth) %in% seen_keys
  }, logical(1L))
  if (all(already)) {
    next
  }

  evaluate_subset(
    models_i,
    phase     = "combination",
    highlight = identical(key_i, full_key)
  )

  maybe_save_plot(sprintf(
    "Combinations: %d subsets done (%d / %d attempted; %d rows)",
    n_subset_done,
    i,
    n_total,
    length(subset_rows)
  ))
}

sub_tbl <- bind_rows(subset_rows) |>
  arrange(phase, method, desc(elpd_lfo))

for (meth in COMBINED_METHODS) {
  best_i <- sub_tbl |>
    filter(phase == "combination", method == meth, !highlight) |>
    slice_max(elpd_lfo, n = 1, with_ties = FALSE)
  if (nrow(best_i) == 1L) {
    idx <- which(
      sub_tbl$subset_key == best_i$subset_key[[1L]] &
        sub_tbl$method == meth &
        sub_tbl$phase == "combination"
    )
    sub_tbl$highlight[idx] <- TRUE
    sub_tbl$label[idx] <- paste0(
      combined_method_label(meth),
      " · best k=",
      best_i$n_models[[1L]]
    )
  }
}

save_performance_subsets_plot(
  subset_results = sub_tbl,
  reference_tbl  = ref_tbl,
  fig_path       = fig_path,
  progress_label = sprintf(
    "Complete: %d subsets (%d jackknife + %d combination) · %d rows (4 schemes each)",
    n_subset_done,
    length(all_models),
    n_subset_done - length(all_models),
    nrow(sub_tbl)
  ),
  perf_xlim = perf_xlim,
  perf_ylim = perf_ylim
)

fig_stacking <- file.path(fig_dir, "fig_usapp_performance_subsets_stacking.pdf")
save_performance_subsets_plot_stacking(
  subset_results = sub_tbl,
  reference_tbl  = ref_tbl,
  fig_path       = fig_stacking,
  progress_label = sprintf(
    "Stacking only · %d subsets",
    n_subset_done
  ),
  perf_xlim = perf_xlim,
  perf_ylim = perf_ylim
)
message("Wrote: ", fig_stacking)

sub_out <- sub_tbl |>
  mutate(
    models = vapply(models, function(x) paste(x, collapse = "+"), character(1)),
    label  = dplyr::coalesce(label, paste0(method_name, " · k=", n_models))
  ) |>
  select(
    subset_key, models, n_models, method, method_name, n_years,
    rmse, elpd_lfo, phase, left_out, label, highlight
  )

write_csv(sub_out, csv_path)

elapsed <- proc.time() - .t_start
message("Wrote: ", fig_path)
message("Wrote: ", csv_path)
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
