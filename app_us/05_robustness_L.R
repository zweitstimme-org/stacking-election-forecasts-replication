#!/usr/bin/env Rscript
#
# Table 1 (expanding window + pooled panels) for L_min ∈ {8, 10, 12, 14}:
# re-runs post-estimation per L (both designs), then writes
#   output/tables/us_table1_Lmin_{L}.tex      (one table per L; L = 10 main text)
#   output/tables/us_table1_by_L.tex          (all L side by side; SM)
#   output/tables/us_results_table_by_L.tex   (legacy: pooled only, by L)
#   output/figures/fig_usapp_performance_combined_by_L{,_expanding}.pdf
#
# Requires separate 02_estimation.R runs for each L (e.g. L_MIN=8 Rscript 02_estimation.R).
# Does not re-fit brms; only calls run_us_post_estimation() per available draws file.
#
# Run from app_us/:
#   Rscript 05_robustness_L.R
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
})

options(warn = 1)

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

L_values <- c(8L, 10L, 12L, 14L)
ndraws   <- 2000L
seed     <- 123L

repo_root <- normalizePath(getwd())
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
tab_dir   <- file.path(repo_root, "output", "tables")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

source(file.path(repo_root, "R", "us_post_estimation.R"), local = TRUE)
source(file.path(repo_root, "R", "us_performance_plots.R"), local = TRUE)

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 05 L_min robustness", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

results_by_L <- list()
designs_by_L <- list()
missing_L    <- integer()

for (L_min in L_values) {
  draws_path <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
  if (!file.exists(draws_path)) {
    message("Skipping L_min=", L_min, " (no draws: ", basename(draws_path), ")")
    missing_L <- c(missing_L, L_min)
    next
  }
  log_section(sprintf("Post-estimation L_min = %d", L_min))
  out_i <- run_us_post_estimation(
    L_min     = L_min,
    ndraws    = ndraws,
    seed      = seed,
    repo_root = repo_root,
    verbose   = TRUE
  )
  results_by_L[[as.character(L_min)]] <- out_i$results_tbl |>
    dplyr::mutate(L_min = L_min)
  designs_by_L[[as.character(L_min)]] <- out_i$results_designs
}

if (!length(results_by_L)) {
  stop(
    "No estimation outputs found for any L in {", paste(L_values, collapse = ", "), "}.\n",
    "Edit L_min in 02_estimation.R and re-run for each value.",
    call. = FALSE
  )
}

robust_tbl <- dplyr::bind_rows(results_by_L) |>
  dplyr::select(L_min, name, rmse, elpd_lfo, best_rmse, best_elpd_lfo)

robust_csv <- file.path(out_dir, "us_brms_results_robustness_L.csv")
readr::write_csv(robust_tbl, robust_csv)
message("Wrote: ", robust_csv)

# Per-L full tables/figures are not written; the paper uses
# us_results_table_by_L.tex (main-text Table 1) and
# fig_usapp_performance_combined_by_L.pdf (SM).

# Single-panel comparison across L (combined models only; no facets)
L_done <- sort(as.integer(names(results_by_L)))
L_levels <- paste0("L = ", L_done)   # factor keys; legend shows L_min (plotmath)

designs_tbl <- dplyr::bind_rows(designs_by_L)
designs_csv <- file.path(out_dir, "us_brms_results_designs_by_L.csv")
readr::write_csv(designs_tbl, designs_csv)
message("Wrote: ", designs_csv)

plot_combined_by_L <- function(comb_long, panel_path, title) {
  if (!nrow(comb_long) || !requireNamespace("ggforce", quietly = TRUE)) return(invisible(NULL))
  perf_xlim <- perf_axis_limits(comb_long$neg_rmse)
  perf_ylim <- perf_axis_limits(comb_long$elpd_lfo)
  # Greyscale-safe (PSRM): windows are told apart by ellipse linetype and a
  # direct label next to each ellipse, not by colour; shape = scheme.
  L_linetypes <- stats::setNames(
    c("solid", "longdash", "dotted", "dotdash")[seq_along(L_levels)],
    L_levels
  )
  L_lab_df <- comb_long |>
    dplyr::group_by(L_label, L_min) |>
    dplyr::slice_max(neg_rmse, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::transmute(L_label, L_min, x = neg_rmse + 0.07 * diff(perf_xlim), y = elpd_lfo) |>
    dplyr::mutate(
      lab = paste0("L[min] == ", L_min)
    )
  p_comb_L <- ggplot2::ggplot(
    comb_long,
    ggplot2::aes(x = neg_rmse, y = elpd_lfo)
  ) +
    ggforce::geom_mark_ellipse(
      ggplot2::aes(group = L_label, linetype = L_label),
      na.rm = TRUE,
      expand = grid::unit(4.5, "mm"),
      fill = NA,
      colour = "grey35",
      linewidth = 0.55,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(ggplot2::aes(shape = name), size = 3.6, stroke = 1.05, colour = "grey5") +
    ggplot2::geom_text(
      data = L_lab_df,
      ggplot2::aes(x = x, y = y, label = lab),
      parse = TRUE, hjust = 0, size = 4.2, colour = "black"
    ) +
    ggplot2::scale_shape_manual(values = us_combined_shapes, name = "Combined model") +
    ggplot2::scale_linetype_manual(values = L_linetypes, guide = "none") +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = perf_xlim, ylim = perf_ylim, clip = "off") +
    ggplot2::labs(
      title = title,
      x = "-RMSE (higher is better)",
      y = "elpd-LFO (higher is better)"
    ) +
    theme_pub(base_size = 14) +
    us_performance_legend_theme() +
    ggplot2::guides(
      shape = ggplot2::guide_legend(
        ncol = 3,
        byrow = TRUE,
        override.aes = list(size = 3.6, stroke = 1, colour = "grey5")
      )
    )
  ggplot2::ggsave(panel_path, p_comb_L, width = 8.5, height = 6.2)
  message("Wrote: ", panel_path)
}

for (des in c("pooled", "expanding")) {
  comb_long <- designs_tbl |>
    dplyr::filter(design == des) |>
    dplyr::mutate(
      name     = factor(name, levels = US_COMBINED_MODELS),
      neg_rmse = -rmse,
      L_label  = factor(paste0("L = ", L_min), levels = L_levels)
    )
  log_section(sprintf("Combined-model panel across L (%s)", des))
  plot_combined_by_L(
    comb_long,
    file.path(fig_dir, if (des == "pooled") "fig_usapp_performance_combined_by_L.pdf"
                       else "fig_usapp_performance_combined_by_L_expanding.pdf"),
    if (des == "pooled") "Pooled weights (in sample)"
    else "Expanding window"
  )
}

# Main-text Table 1: components and ensembles side by side for each L.
# No bold highlighting (journal style). Each L has its
# own evaluation panel, so values are comparable within a column only.
fmt_cell <- function(x) {
  if (length(x) == 0L || is.null(x) || all(is.na(x))) return("---")
  x <- x[[1L]]
  if (is.na(x) || !nzchar(x)) "---" else x
}

get_col <- function(df, nm) {
  if (nm %in% names(df)) df[[nm]] else NA_character_
}

table_rows <- robust_tbl |>
  dplyr::mutate(
    block    = dplyr::if_else(name %in% US_COMBINED_MODELS, "Ensembles", "Individual models"),
    rmse_fmt = formatC(rmse, format = "f", digits = 2),
    # Math-mode minus so negative elpd values typeset as a proper minus sign.
    elpd_fmt = sub("^-", "$-$", formatC(elpd_lfo, format = "f", digits = 2)),
    rmse_fmt = rmse_fmt,  # no bold highlighting (journal style)
    elpd_fmt = elpd_fmt
  ) |>
  tidyr::pivot_wider(
    id_cols = c(block, name),
    names_from = L_min,
    values_from = c(rmse_fmt, elpd_fmt),
    names_glue = "{L_min}_{.value}"
  )

# Components in M1–M9 order; ensembles in the fixed combiner order.
ind_rows <- table_rows |>
  dplyr::filter(block == "Individual models") |>
  dplyr::arrange(readr::parse_number(name))
comb_rows <- table_rows |>
  dplyr::filter(block == "Ensembles") |>
  dplyr::arrange(match(name, US_COMBINED_MODELS))

nL   <- length(L_done)
ncol <- 1L + 2L * nL

tex_row <- function(r) {
  cells <- vapply(
    L_done,
    function(L) {
      paste0(
        fmt_cell(get_col(r, paste0(L, "_rmse_fmt"))),
        " & ",
        fmt_cell(get_col(r, paste0(L, "_elpd_fmt")))
      )
    },
    character(1L)
  )
  paste0(gsub("&", "\\&", r$name, fixed = TRUE), " & ", paste(cells, collapse = " & "), " \\\\")
}

block_lines <- function(rows, label) {
  c(
    sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", ncol, label),
    vapply(seq_len(nrow(rows)), function(i) tex_row(rows[i, ]), character(1L))
  )
}

tex_lines <- c(
  "% Auto-generated by 05_robustness_L.R — components and ensembles by training window",
  paste0("\\begin{tabular}{l", paste(rep("rr", nL), collapse = "@{\\hspace{0.6em}}"), "}"),
  "\\hline",
  paste0(
    " & ",
    paste(vapply(L_done, function(L) sprintf("\\multicolumn{2}{c}{$L_{\\min}=%d$}", L), character(1L)),
          collapse = " & "),
    " \\\\"
  ),
  paste(vapply(seq_len(nL), function(j) sprintf("\\cline{%d-%d}", 2L * j, 2L * j + 1L), character(1L)),
        collapse = ""),
  paste0("Model & ", paste(rep(c("RMSE", "elpd-LFO"), nL), collapse = " & "), " \\\\"),
  "\\hline",
  block_lines(ind_rows, "Individual models"),
  "\\hline",
  block_lines(comb_rows, "Ensembles"),
  "\\hline",
  "\\end{tabular}"
)

tex_path <- file.path(tab_dir, "us_results_table_by_L.tex")
writeLines(tex_lines, tex_path, useBytes = TRUE)
message("Wrote: ", tex_path)

# --- Revised Table 1: expanding-window and pooled panels ---------------------
# Rows: individual models (design-free), Panel A expanding window (out of
# sample at both stages; main), Panel B pooled weights (in sample). No bold
# highlighting (journal style). Each L has its own scored
# elections, so values are comparable within a column only.
table1_methods_exp  <- c("Bayesian stacking", "Stacking", "EBMA (wisdom of crowds)",
                         "Pseudo-BMA", "Pseudo-BMA+", "Equal weights",
                         "Best model so far")
table1_methods_pool <- setdiff(table1_methods_exp, "Best model so far")

fmt_num <- function(x, digits = 2) sub("^-", "$-$", formatC(x, format = "f", digits = digits))
# Plain stacking is reported to one decimal: with few calibration elections its
# objective is flat, so further digits are not meaningful (see table note).
STACKING_DIGITS <- 1L

table1_lines <- function(Ls, with_years = TRUE) {
  nL <- length(Ls)
  ncol_t <- 1L + 2L * nL
  dt <- designs_tbl |> dplyr::filter(L_min %in% Ls)
  block <- function(des, names_in, label, bold) {
    sub <- dt |> dplyr::filter(design == des, name %in% names_in) |>
      dplyr::group_by(L_min) |>
      dplyr::mutate(b_r = bold & rmse == min(rmse), b_e = bold & elpd_lfo == max(elpd_lfo)) |>
      dplyr::ungroup()
    rows <- vapply(names_in, function(nm) {
      cells <- vapply(Ls, function(L) {
        r <- sub |> dplyr::filter(name == nm, L_min == L)
        if (!nrow(r)) return("--- & ---")
        dg <- if (nm == "Stacking") STACKING_DIGITS else 2L
        rr <- fmt_num(r$rmse, dg); ee <- fmt_num(r$elpd_lfo, dg)
        paste(rr, "&", ee)
      }, character(1))
      paste0(gsub("&", "\\&", nm, fixed = TRUE), " & ", paste(cells, collapse = " & "), " \\\\")
    }, character(1))
    c(sprintf("\\multicolumn{%d}{l}{\\textit{%s}} \\\\", ncol_t, label), rows)
  }
  ind_names <- dt |> dplyr::filter(design == "individual") |> dplyr::distinct(name) |>
    dplyr::pull(name)
  ind_names <- ind_names[order(readr::parse_number(ind_names))]
  n_scored <- dt |> dplyr::filter(design == "expanding") |> dplyr::distinct(L_min, n_years) |>
    dplyr::arrange(L_min)
  yrs_line <- paste0(
    "Scored elections & ",
    paste(vapply(Ls, function(L) sprintf("\\multicolumn{2}{c}{%d}", n_scored$n_years[n_scored$L_min == L]),
                 character(1)), collapse = " & "), " \\\\")
  c(
    "% Auto-generated by 05_robustness_L.R (revised Table 1: expanding window + pooled)",
    paste0("\\begin{tabular}{l", paste(rep("rr", nL), collapse = "@{\\hspace{0.8em}}"), "}"),
    "\\hline",
    if (nL > 1L) c(
      paste0(" & ", paste(vapply(Ls, function(L) sprintf("\\multicolumn{2}{c}{$L_{\\min}=%d$}", L), character(1)),
                          collapse = " & "), " \\\\"),
      paste(vapply(seq_len(nL), function(j) sprintf("\\cline{%d-%d}", 2L * j, 2L * j + 1L), character(1)), collapse = "")
    ),
    paste0("Model & ", paste(rep(c("RMSE", "elpd-LFO"), nL), collapse = " & "), " \\\\"),
    "\\hline",
    block("individual", ind_names, "Individual models", FALSE),
    "\\hline",
    block("expanding", table1_methods_exp,
          "Ensembles, expanding window (weights fit on earlier elections only)", TRUE),
    "\\hline",
    block("pooled", table1_methods_pool,
          "Ensembles, pooled weights (fit on all scored elections; in sample)", TRUE),
    "\\hline",
    if (with_years) c(yrs_line, "\\hline"),
    sprintf("\\multicolumn{%d}{l}{\\footnotesize Plain stacking is shown to one decimal: its} \\\\", ncol_t),
    sprintf("\\multicolumn{%d}{l}{\\footnotesize objective is flat with few elections.} \\\\", ncol_t),
    "\\end{tabular}"
  )
}

# Main-text Table 1 for one L, in the layout of the German key-leads table
# (05b_figures_tables_bs.R): booktabs, designs as column groups (elpd-LFO,
# RMSE), component and combination panels. Component forecasts do not depend on
# the design, so their values appear under both. No bold highlighting.
# Notes go in the LaTeX caption.
table1_main_lines <- function(L) {
  dt <- designs_tbl |> dplyr::filter(L_min == L)
  ind_names <- dt |> dplyr::filter(design == "individual") |> dplyr::distinct(name) |>
    dplyr::pull(name)
  ind_names <- ind_names[order(readr::parse_number(ind_names))]
  cell <- function(des, nm) {
    r <- dt |> dplyr::filter(design == des, name == nm)
    if (!nrow(r)) return("\\multicolumn{1}{c}{---} & \\multicolumn{1}{c}{---}")
    dg <- if (nm == "Stacking") STACKING_DIGITS else 2L
    paste(fmt_num(r$elpd_lfo, dg), "&", fmt_num(r$rmse, dg))
  }
  row <- function(nm, des_ind = NULL) {
    lab <- gsub("&", "\\&", nm, fixed = TRUE)
    cells <- if (!is.null(des_ind)) c(cell(des_ind, nm), cell(des_ind, nm))
             else c(cell("expanding", nm), cell("pooled", nm))
    paste0("\\quad ", lab, " & ", paste(cells, collapse = " & "), " \\\\")
  }
  c(
    "% Auto-generated by 05_robustness_L.R (Table 1: expanding window + pooled, booktabs)",
    "\\begin{tabular}{@{}l rr rr@{}}",
    "\\toprule",
    " & \\multicolumn{2}{c}{Expanding window} & \\multicolumn{2}{c}{Pooled (in sample)} \\\\",
    "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
    " & elpd-LFO & RMSE & elpd-LFO & RMSE \\\\",
    "\\midrule",
    "\\multicolumn{5}{@{}l}{\\emph{Component forecasts}} \\\\",
    vapply(ind_names, row, character(1), des_ind = "individual"),
    "\\addlinespace",
    "\\multicolumn{5}{@{}l}{\\emph{Combinations}} \\\\",
    vapply(table1_methods_exp, row, character(1)),
    "\\bottomrule",
    "\\end{tabular}"
  )
}

for (L in L_done) {
  tp <- file.path(tab_dir, paste0("us_table1_Lmin_", L, ".tex"))
  writeLines(table1_main_lines(L), tp, useBytes = TRUE)
  message("Wrote: ", tp)
}
tp <- file.path(tab_dir, "us_table1_by_L.tex")
writeLines(table1_lines(L_done), tp, useBytes = TRUE)
message("Wrote: ", tp)

if (length(missing_L)) {
  message(
    "Note: missing L_min values: ", paste(missing_L, collapse = ", "),
    ". Re-run 02_estimation.R with each L_min to complete the appendix table."
  )
}

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
