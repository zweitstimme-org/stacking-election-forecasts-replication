#!/usr/bin/env Rscript
#
# Appendix: jackknife leave-k-out plots (k = 1, 2, 3) on the expanding window:
# fig_usapp_jackknife_leave{k}_expanding.pdf (Bayesian stacking + stacking,
# full-pool BS / stacking / EW reference markers).
#
# Run from app_us/ (needs 02 outputs):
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

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04e Jackknife leave-k (expanding window)", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))

# For every subset that drops k = 1, 2, 3 components, Bayesian stacking and
# plain stacking are refit before each scored election on earlier holdouts
# only, exactly as in the main expanding-window table. Reference markers: the
# full nine-model pool under Bayesian stacking, stacking and equal weights.
log_section("Expanding-window jackknife (Bayesian stacking + stacking)")
source(file.path(repo_root, "R", "us_combiners.R"))
source(file.path(repo_root, "R", "us_performance_plots.R"))   # theme_pub
us_source_shared(repo_root)
suppressPackageStartupMessages(library(ggplot2))

P_jk <- us_load_panel(L_min, ndraws, repo_root)
jk_methods <- c("bayes_stacking", "stacking", "equal")
full_ref <- us_run_designs(P_jk, designs = "expanding", methods_expanding = jk_methods)$summary |>
  mutate(name = us_method_display(method))

# Greyscale-safe (PSRM): schemes differ by shape (filled circle / circled plus /
# cross) and grey level.
jk_scheme_cols <- c("Bayesian stacking" = "black", "Stacking" = "grey45", "Equal weights" = "grey20")
jk_rows <- list()
for (k in leave_ks) {
  combos <- utils::combn(P_jk$models, length(P_jk$models) - k, simplify = FALSE)
  res <- parallel::mclapply(combos, function(m) {
    left <- setdiff(P_jk$models, m)
    us_run_designs(P_jk, models = m, designs = "expanding",
                   methods_expanding = c("bayes_stacking", "stacking"))$summary |>
      mutate(leave_k = k, left_out = paste(left, collapse = "+"),
             label = paste0("w/o ", paste(us_model_short(left), collapse = ", ")))
  }, mc.cores = as.integer(Sys.getenv("SUBSETS_CORES", "6")))
  jk <- bind_rows(res) |> mutate(name = us_method_display(method))
  jk_rows[[length(jk_rows) + 1L]] <- jk

  # k = 1: label every pool; k >= 2: only the 3 best and 3 worst pools per
  # scheme (labelling all of them overplots the Bayesian-stacking cluster).
  lab_df <- if (k == 1L) jk else
    jk |> group_by(method) |>
      group_modify(~ bind_rows(slice_max(.x, elpd_lfo, n = 3), slice_min(.x, elpd_lfo, n = 3))) |>
      ungroup() |> distinct()
  p <- ggplot(jk, aes(x = -rmse, y = elpd_lfo, colour = name)) +
    geom_point(aes(shape = name), size = 2.6, alpha = 0.85) +
    # white halo so the full-pool markers stand out from the subset cloud in greyscale
    geom_point(data = full_ref, colour = "white", shape = 16, size = 7, show.legend = FALSE) +
    geom_point(data = full_ref, aes(shape = name), size = 4.6, stroke = 1.3, fill = "white") +
    ggrepel::geom_text_repel(data = lab_df, aes(label = label), size = 2.9, colour = "grey20",
                             segment.color = "grey60", max.overlaps = Inf, seed = 42,
                             box.padding = 0.5, min.segment.length = 0, show.legend = FALSE) +
    scale_colour_manual(values = jk_scheme_cols, name = NULL) +
    scale_shape_manual(values = c("Bayesian stacking" = 16, "Stacking" = 10, "Equal weights" = 4),
                       name = NULL) +
    labs(
      title = sprintf("Expanding-window jackknife: leave-%d-out (%d subsets)", k, length(combos)),
      subtitle = if (k == 1L) "Large markers: full nine-model pool; small: pool without the listed model"
                 else "Large markers: full nine-model pool; labels: three best and worst pools per scheme",
      x = "-RMSE (higher is better)", y = "elpd-LFO (higher is better)") +
    theme_pub(base_size = 14) +
    theme(legend.position = "bottom")
  fp <- file.path(fig_dir, paste0("fig_usapp_jackknife_leave", k, "_expanding.pdf"))
  ggsave(fp, p, width = 10.5, height = 7.2)
  message("Wrote: ", fp)
}
jk_all <- bind_rows(jk_rows)
write_csv(jk_all, file.path(out_dir, paste0("us_brms_jackknife_leavek_expanding_common_Lmin_", L_min, ".csv")))
write_csv(full_ref, file.path(out_dir, paste0("us_brms_jackknife_reference_expanding_common_Lmin_", L_min, ".csv")))
print(jk_all |> group_by(leave_k, method) |>
        summarise(min = min(elpd_lfo), median = median(elpd_lfo), max = max(elpd_lfo), .groups = "drop") |>
        as.data.frame(), digits = 4)
print(as.data.frame(full_ref), digits = 4)
message("Done (expanding jackknife).")
