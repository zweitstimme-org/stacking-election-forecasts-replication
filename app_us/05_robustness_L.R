#!/usr/bin/env Rscript
#
# Appendix: L_min robustness — re-run post-estimation for L ∈ {8, 10, 12} and
# build a combined performance figure + LaTeX table.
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

L_values <- c(8L, 10L, 12L)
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
# us_results_robustness_L.tex and fig_usapp_performance_combined_by_L.pdf.

# Single-panel comparison across L (combined models only; no facets)
L_done <- sort(as.integer(names(results_by_L)))
L_levels <- paste0("L = ", L_done)

comb_long <- robust_tbl |>
  dplyr::filter(name %in% US_COMBINED_MODELS) |>
  dplyr::mutate(
    neg_rmse = -rmse,
    L_label  = factor(paste0("L = ", L_min), levels = L_levels)
  )

if (nrow(comb_long) > 0L && requireNamespace("ggplot2", quietly = TRUE)) {
  log_section("Combined-model panel across L (no facets)")
  if (!requireNamespace("ggforce", quietly = TRUE)) {
    stop("Package 'ggforce' is required for L ellipses.", call. = FALSE)
  }
  perf_xlim <- perf_axis_limits(comb_long$neg_rmse)
  perf_ylim <- perf_axis_limits(comb_long$elpd_lfo)

  L_colours <- stats::setNames(
    c("#1b9e77", "#d95f02", "#7570b3")[seq_along(L_levels)],
    L_levels
  )

  p_comb_L <- ggplot2::ggplot(
    comb_long,
    ggplot2::aes(x = neg_rmse, y = elpd_lfo, shape = name, colour = L_label)
  ) +
    ggforce::geom_mark_ellipse(
      ggplot2::aes(group = L_label, label = as.character(L_label), colour = L_label),
      na.rm = TRUE,
      expand = grid::unit(4.5, "mm"),
      label.fontsize = 11,
      label.fill = NA,
      label.buffer = grid::unit(2, "mm"),
      con.colour = NA,
      fill = NA,
      linewidth = 0.55,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(size = 3.6, stroke = 1.05) +
    ggplot2::scale_shape_manual(values = us_combined_shapes, name = "Combined model") +
    ggplot2::scale_colour_manual(values = L_colours, guide = "none") +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_cartesian(xlim = perf_xlim, ylim = perf_ylim, clip = "off") +
    ggplot2::labs(
      title = "Combined-model performance across training windows",
      x = "-RMSE (higher is better)",
      y = "elpd-lfo (higher is better)"
    ) +
    theme_pub(base_size = 14) +
    us_performance_legend_theme() +
    ggplot2::guides(
      shape = ggplot2::guide_legend(
        ncol = 3,
        byrow = TRUE,
        override.aes = list(size = 3.6, stroke = 1, colour = "grey20")
      )
    )

  panel_path <- file.path(fig_dir, "fig_usapp_performance_combined_by_L.pdf")
  ggplot2::ggsave(panel_path, p_comb_L, width = 8.5, height = 6.2)
  message("Wrote: ", panel_path)
}

# Appendix LaTeX: all combination schemes across L
appendix_rows <- robust_tbl |>
  dplyr::filter(name %in% US_COMBINED_MODELS) |>
  dplyr::mutate(
    name = factor(name, levels = US_COMBINED_MODELS)
  ) |>
  dplyr::arrange(name) |>
  dplyr::mutate(
    name = as.character(name),
    rmse_fmt = formatC(rmse, format = "f", digits = 2),
    elpd_fmt = formatC(elpd_lfo, format = "f", digits = 2),
    rmse_fmt = dplyr::if_else(best_rmse, paste0("\\textbf{", rmse_fmt, "}"), rmse_fmt),
    elpd_fmt = dplyr::if_else(best_elpd_lfo, paste0("\\textbf{", elpd_fmt, "}"), elpd_fmt)
  ) |>
  tidyr::pivot_wider(
    id_cols = name,
    names_from = L_min,
    values_from = c(rmse_fmt, elpd_fmt),
    names_glue = "{L_min}_{.value}"
  )

fmt_cell <- function(x) {
  if (length(x) == 0L || is.null(x) || all(is.na(x))) return("---")
  x <- x[[1L]]
  if (is.na(x) || !nzchar(x)) "---" else x
}

get_col <- function(df, nm) {
  if (nm %in% names(df)) df[[nm]] else NA_character_
}

nL <- length(L_done)

tex_lines <- c(
  "% Auto-generated by 05_robustness_L.R — training-window sensitivity",
  paste0("\\begin{tabular}{l", paste(rep("r", 2L * nL), collapse = ""), "}"),
  "\\hline",
  paste0(
    " & ",
    paste(vapply(L_done, function(L) sprintf("\\multicolumn{2}{c}{$L=%d$}", L), character(1L)),
          collapse = " & ")
  ),
  " \\\\",
  paste0(
    "Model & ",
    paste(rep(c("RMSE", "elpd-lfo"), nL), collapse = " & "),
    " \\\\"
  ),
  "\\hline"
)

for (i in seq_len(nrow(appendix_rows))) {
  r <- appendix_rows[i, ]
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
  tex_lines <- c(
    tex_lines,
    paste0(
      gsub("&", "\\\\&", r$name, fixed = TRUE),
      " & ",
      paste(cells, collapse = " & "),
      " \\\\"
    )
  )
}

tex_lines <- c(tex_lines, "\\hline", "\\end{tabular}")
tex_path <- file.path(tab_dir, "us_results_robustness_L.tex")
writeLines(tex_lines, tex_path, useBytes = TRUE)
message("Wrote: ", tex_path)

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
