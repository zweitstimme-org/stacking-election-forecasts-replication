#!/usr/bin/env Rscript
#
# Appendix: performance of every model subset with k >= 2 (502 subsets).
#   All subsets under BOTH designs (pooled and expanding window) with Bayesian
#   stacking and all other schemes (R/us_combiners.R), for L_min in SUBSETS_L
#   (default 10,12):
#     -> us_subsets_designs_Lmin_{L}.csv (long), us_subsets_bs_gain_Lmin_{L}.csv
#        (BS - EW per subset, within-subset elpd spread, weak-model flags),
#        output/tables/us_subsets_summary_expanding.tex,
#        output/figures/fig_usapp_subsets_bs_minus_ew_by_k.pdf,
#        output/figures/fig_usapp_subsets_gain_vs_spread.pdf,
#        output/figures/fig_usapp_performance_subsets.pdf          (pooled, all schemes)
#        output/figures/fig_usapp_performance_subsets_stacking.pdf (pooled, BS vs stacking)
# Requires 02 outputs for each L. Run from app_us/:
#   Rscript 04b_performance_subsets.R
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tibble)
  library(tidyr)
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

repo_root <- normalizePath(getwd())
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04b Performance subsets", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

log_section("Subsets under pooled and expanding-window designs")

source(file.path(repo_root, "R", "us_combiners.R"))
source(file.path(repo_root, "R", "us_performance_plots.R"))   # theme_pub, shapes
us_source_shared(repo_root)
tab_dir <- file.path(repo_root, "output", "tables")
dir.create(tab_dir, showWarnings = FALSE, recursive = TRUE)

subsets_L <- as.integer(strsplit(Sys.getenv("SUBSETS_L", "10,12"), ",")[[1]])
n_cores   <- as.integer(Sys.getenv("SUBSETS_CORES", "6"))
weak_models <- c("lockerbie", "fair", "abramowitz")

gain_all <- list()
for (L_sub in subsets_L) {
  P <- us_load_panel(L_sub, ndraws, repo_root)
  subs <- unlist(lapply(2:length(P$models), function(k) utils::combn(P$models, k, simplify = FALSE)),
                 recursive = FALSE)
  message(sprintf("L_min=%d: %d subsets (k >= 2), %d cores", L_sub, length(subs), n_cores))
  t0 <- Sys.time()
  res <- parallel::mclapply(subs, function(m) {
    r <- us_run_designs(P, models = m)
    dplyr::mutate(r$summary, subset_key = paste(m, collapse = "+"), k = length(m))
  }, mc.cores = n_cores, mc.preschedule = FALSE)
  bad <- vapply(res, inherits, logical(1), "try-error")
  if (any(bad)) stop("Subset runs failed: ", sum(bad))
  long <- dplyr::bind_rows(res) |> dplyr::mutate(L_min = L_sub, .before = 1)
  message(sprintf("  done in %.1f min", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  readr::write_csv(long, file.path(out_dir, paste0("us_subsets_designs_Lmin_", L_sub, ".csv")))

  ind <- us_individual_eval(P)
  spread <- vapply(subs, function(m) {
    e <- ind$elpd_lfo[match(m, ind$model)]
    max(e) - min(e)
  }, numeric(1))
  wide <- long |>
    dplyr::mutate(col = paste(design, method, sep = "_")) |>
    dplyr::select(subset_key, k, col, elpd_lfo) |>
    tidyr::pivot_wider(names_from = col, values_from = elpd_lfo)
  gain <- wide |>
    dplyr::mutate(
      L_min = L_sub,
      elpd_spread = spread[match(subset_key, vapply(subs, paste, "", collapse = "+"))],
      bs_minus_ew        = expanding_bayes_stacking - expanding_equal,
      bs_minus_stacking  = expanding_bayes_stacking - expanding_stacking,
      bs_minus_best      = expanding_bayes_stacking - expanding_best_so_far,
      bs_minus_ebma      = expanding_bayes_stacking - expanding_wisdom_of_crowds,
      bs_minus_pbmaplus  = expanding_bayes_stacking - expanding_pseudobma_bb,
      pooled_bs_minus_ew = pooled_bayes_stacking - pooled_equal,
      pooled_stacking_minus_ew = pooled_stacking - pooled_equal,
      has_lockerbie  = grepl("lockerbie", subset_key),
      has_fair       = grepl("fair", subset_key),
      has_abramowitz = grepl("abramowitz", subset_key),
      n_weak = has_lockerbie + has_fair + has_abramowitz
    ) |>
    dplyr::relocate(L_min, subset_key, k, elpd_spread)
  readr::write_csv(gain, file.path(out_dir, paste0("us_subsets_bs_gain_Lmin_", L_sub, ".csv")))
  gain_all[[as.character(L_sub)]] <- gain
  if (L_sub == L_min) long_main <- long
}
gain_all <- dplyr::bind_rows(gain_all)

# --- Summary table by k --------------------------------------------------------
summ_k <- gain_all |>
  dplyr::group_by(L_min, k) |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_bs_minus_ew = mean(bs_minus_ew),
    bs_beats_ew = sum(bs_minus_ew > 0),
    bs_beats_stacking = sum(bs_minus_stacking > 0),
    bs_beats_best = sum(bs_minus_best > 0),
    .groups = "drop")
summ_weak <- gain_all |>
  dplyr::filter(k == 4) |>
  dplyr::group_by(L_min) |>
  dplyr::summarise(
    lockerbie = mean(bs_minus_ew[has_lockerbie]),
    fair = mean(bs_minus_ew[has_fair]),
    abramowitz = mean(bs_minus_ew[has_abramowitz]),
    no_weak = mean(bs_minus_ew[n_weak == 0]),
    n_no_weak = sum(n_weak == 0), .groups = "drop")
readr::write_csv(summ_k, file.path(out_dir, "us_subsets_summary_by_k.csv"))
readr::write_csv(summ_weak, file.path(out_dir, "us_subsets_weak_model_k4.csv"))
print(as.data.frame(summ_k), digits = 3)
print(as.data.frame(summ_weak), digits = 3)

fmt_s <- function(x) sub("^-", "$-$", sprintf("%+.2f", x))
Ls_s <- sort(unique(summ_k$L_min))
tex_s <- c(
  "% Auto-generated by 04b_performance_subsets.R: expanding window, alpha = 1.",
  "% Per k: number of subsets, mean elpd difference Bayesian stacking - equal weights,",
  "% and counts of subsets where Bayesian stacking beats equal weights / stacking / best model so far.",
  paste0("\\begin{tabular}{r", strrep("rrrrr", length(Ls_s)), "}"),
  "\\hline",
  paste0(" & ", paste(sprintf("\\multicolumn{5}{c}{$L_{\\min}=%d$}", Ls_s), collapse = " & "), " \\\\"),
  paste(vapply(seq_along(Ls_s), function(j) sprintf("\\cline{%d-%d}", 5 * j - 3, 5 * j + 1), ""), collapse = ""),
  paste0("$k$ & ", paste(rep("Subsets & BS$-$EW & $>$EW & $>$Stacking & $>$Best", length(Ls_s)), collapse = " & "), " \\\\"),
  "\\hline",
  vapply(sort(unique(summ_k$k)), function(kk) {
    cells <- vapply(Ls_s, function(L) {
      r <- dplyr::filter(summ_k, L_min == L, k == kk)
      sprintf("%d & %s & %d & %d & %d", r$n, fmt_s(r$mean_bs_minus_ew), r$bs_beats_ew,
              r$bs_beats_stacking, r$bs_beats_best)
    }, "")
    paste0(kk, " & ", paste(cells, collapse = " & "), " \\\\")
  }, ""),
  "\\hline",
  "\\end{tabular}"
)
writeLines(tex_s, file.path(tab_dir, "us_subsets_summary_expanding.tex"), useBytes = TRUE)
message("Wrote: us_subsets_summary_expanding.tex")

# --- Figures --------------------------------------------------------------------
if (requireNamespace("ggplot2", quietly = TRUE)) {
  library(ggplot2)
  plot_df <- gain_all |>
    dplyr::filter(k <= 8) |>
    dplyr::mutate(
      L_lab = factor(paste0("L[min] == ", L_min)),
      lockerbie = factor(dplyr::if_else(has_lockerbie, "Contains M2 (Lockerbie)", "Without M2"),
                         levels = c("Contains M2 (Lockerbie)", "Without M2")))
  p1 <- ggplot(plot_df, aes(x = factor(k), y = bs_minus_ew)) +
    geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
    # Greyscale-safe (PSRM): M2 subsets = black filled triangles, others =
    # grey open circles (shape and grey level both differ).
    geom_jitter(aes(colour = lockerbie, shape = lockerbie), width = 0.22, height = 0,
                size = 1.1, stroke = 0.45, alpha = 0.75) +
    geom_boxplot(outlier.shape = NA, fill = NA, width = 0.55, linewidth = 0.5) +
    facet_wrap(~L_lab, labeller = label_parsed) +
    scale_colour_manual(values = c("Contains M2 (Lockerbie)" = "black", "Without M2" = "grey50"),
                        name = NULL) +
    scale_shape_manual(values = c("Contains M2 (Lockerbie)" = 17, "Without M2" = 1),
                       name = NULL) +
    guides(colour = guide_legend(override.aes = list(size = 2.6, alpha = 1, stroke = 0.8))) +
    labs(x = "Number of models in subset (k)",
         y = "elpd-LFO: Bayesian stacking − equal weights") +
    theme_pub(base_size = 13) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold"))
  ggsave(file.path(fig_dir, "fig_usapp_subsets_bs_minus_ew_by_k.pdf"), p1,
         width = 9.5, height = 5, device = grDevices::cairo_pdf)
  message("Wrote: fig_usapp_subsets_bs_minus_ew_by_k.pdf")

  p2 <- ggplot(plot_df, aes(x = elpd_spread, y = bs_minus_ew)) +
    geom_hline(yintercept = 0, linewidth = 0.4, colour = "grey30") +
    geom_point(data = dplyr::filter(plot_df, !has_lockerbie), colour = "grey50",
               shape = 1, size = 1.1, stroke = 0.45, alpha = 0.75) +
    geom_point(data = dplyr::filter(plot_df, has_lockerbie), colour = "black",
               shape = 17, size = 1.2, alpha = 0.75) +
    geom_smooth(aes(group = lockerbie, linetype = lockerbie), method = "lm",
                formula = y ~ x, se = FALSE, colour = "black", linewidth = 0.5) +
    facet_wrap(~L_lab, labeller = label_parsed, scales = "free_x") +
    scale_linetype_manual(values = c("Contains M2 (Lockerbie)" = "solid", "Without M2" = "dashed"),
                          name = NULL) +
    labs(x = "Within-subset spread of individual elpd-LFO (best − worst model)",
         y = "elpd-LFO: Bayesian stacking − equal weights",
         caption = "Black triangles: subsets containing M2 (Lockerbie); grey circles: other subsets. Expanding window, all subsets with 2 ≤ k ≤ 8.") +
    theme_pub(base_size = 13) +
    theme(legend.position = "bottom", strip.text = element_text(face = "bold"))
  ggsave(file.path(fig_dir, "fig_usapp_subsets_gain_vs_spread.pdf"), p2,
         width = 9.5, height = 5, device = grDevices::cairo_pdf)
  message("Wrote: fig_usapp_subsets_gain_vs_spread.pdf")
}

# --- Pooled-design subset scatter (SM): all schemes, and BS vs stacking --------
# Built from the same us_run_designs() results as the table above (L_min main).
if (exists("long_main") && requireNamespace("ggplot2", quietly = TRUE)) {
  scheme_cols <- c("Bayesian stacking" = "#1d4ed8", "Stacking" = "#1b9e77",
                   "EBMA (wisdom of crowds)" = "#7570b3", "Pseudo-BMA" = "#d95f02",
                   "Pseudo-BMA+" = "#e7298a", "Equal weights" = "grey35")
  pl <- long_main |>
    dplyr::filter(design == "pooled") |>
    dplyr::mutate(name = factor(us_method_display(method), levels = names(scheme_cols)),
                  neg_rmse = -rmse)
  n_sub <- dplyr::n_distinct(pl$subset_key)
  full <- dplyr::filter(pl, k == max(k))
  loo1 <- dplyr::filter(pl, k == max(k) - 1L) |>
    dplyr::mutate(left = vapply(strsplit(subset_key, "+", fixed = TRUE),
                                function(m) us_model_short(setdiff(US_MODEL_ORDER, m)), ""),
                  label = paste0("w/o ", left))
  xl <- range(pl$neg_rmse); yl <- range(pl$elpd_lfo)
  xl <- xl + c(-1, 1) * 0.04 * diff(xl); yl <- yl + c(-1, 1) * 0.04 * diff(yl)
  p_all <- ggplot(pl, aes(x = neg_rmse, y = elpd_lfo, colour = name)) +
    geom_point(size = 0.8, alpha = 0.25, shape = 16) +
    geom_point(data = full, aes(shape = name), size = 4.4, stroke = 1.2, fill = "white") +
    scale_colour_manual(values = scheme_cols, name = NULL, drop = FALSE) +
    scale_shape_manual(values = us_combined_shapes, name = NULL, drop = FALSE) +
    coord_cartesian(xlim = xl, ylim = yl) +
    labs(x = "-RMSE (higher is better)", y = "elpd-LFO (higher is better)",
         caption = sprintf("Pooled weights (in sample). Small dots: %d subsets with 2-9 models; large markers: full nine-model pool.", n_sub)) +
    guides(colour = guide_legend(nrow = 2, byrow = TRUE, override.aes = list(size = 3, alpha = 1, shape = unname(us_combined_shapes[names(scheme_cols)]))),
           shape = "none") +
    theme_pub(base_size = 13) +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0, size = rel(0.75)))
  ggsave(file.path(fig_dir, "fig_usapp_performance_subsets.pdf"), p_all, width = 9.5, height = 6.6)
  message("Wrote: fig_usapp_performance_subsets.pdf")

  two <- c("Bayesian stacking", "Stacking")
  pl2 <- dplyr::filter(pl, name %in% two) |> dplyr::mutate(name = factor(name, levels = two))
  full2 <- dplyr::filter(full, name %in% two) |> dplyr::mutate(name = factor(name, levels = two))
  loo2 <- dplyr::filter(loo1, name %in% two) |> dplyr::mutate(name = factor(name, levels = two))
  xl2 <- range(pl2$neg_rmse); yl2 <- range(pl2$elpd_lfo)
  xl2 <- xl2 + c(-1, 1) * 0.06 * diff(xl2); yl2 <- yl2 + c(-1, 1) * 0.06 * diff(yl2)
  p_two <- ggplot(pl2, aes(x = neg_rmse, y = elpd_lfo, colour = name)) +
    geom_point(size = 0.8, alpha = 0.25, shape = 16) +
    geom_point(data = loo2, shape = 17, size = 2.4) +
    geom_point(data = full2, shape = 21, size = 4.4, stroke = 1.3, fill = "white") +
    ggrepel::geom_text_repel(data = loo2, aes(label = label), size = 2.8, colour = "grey20",
                             segment.color = "grey60", max.overlaps = Inf, seed = 42,
                             box.padding = 0.35, min.segment.length = 0) +
    facet_wrap(~name) +
    scale_colour_manual(values = scheme_cols[two], guide = "none") +
    coord_cartesian(xlim = xl2, ylim = yl2) +
    labs(x = "-RMSE (higher is better)", y = "elpd-LFO (higher is better)",
         caption = sprintf("Pooled weights (in sample). Dots: %d subsets; triangles: leave-one-out pools (w/o Mx); open circle: full nine-model pool.", n_sub)) +
    theme_pub(base_size = 13) +
    theme(strip.text = element_text(face = "bold"),
          plot.caption = element_text(hjust = 0, size = rel(0.75)))
  ggsave(file.path(fig_dir, "fig_usapp_performance_subsets_stacking.pdf"), p_two, width = 10, height = 5.4)
  message("Wrote: fig_usapp_performance_subsets_stacking.pdf")
}

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
