# RMSE vs elpd-LFO performance scatter + LaTeX results tables (US app).
# Used by 04_figures_tables.R and 05_robustness_L.R.
# Combined methods are drawn with distinct shapes; individuals are labelled
# points on the same axes (higher elpd / less negative RMSE = better).

US_COMBINED_MODELS <- c(
  "Bayesian stacking",
  "Stacking",
  "EBMA (wisdom of crowds)",
  "Pseudo-BMA",
  "Pseudo-BMA+",
  "Equal weights",
  "Best model so far"
)

us_combined_shapes <- c(
  "Bayesian stacking"       = 16L,  # filled circle (main scheme)
  "Stacking"                = 10L,  # circle plus
  "EBMA (wisdom of crowds)" = 8L,   # star
  "Pseudo-BMA"              = 17L,  # triangle
  "Pseudo-BMA+"             = 15L,  # square
  "Equal weights"           = 4L,   # cross (untrained benchmark)
  "Best model so far"       = 6L    # open down-triangle (expanding window only)
)

us_combined_sizes <- c(
  "Bayesian stacking"       = 3.8,
  "Stacking"                = 3.6,
  "EBMA (wisdom of crowds)" = 3.6,
  "Pseudo-BMA"              = 3.5,
  "Pseudo-BMA+"             = 3.5,
  "Equal weights"           = 3.4,
  "Best model so far"       = 3.4
)

theme_pub <- function(base_size = 16, base_family = "") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "grey80", linewidth = 0.3),
      axis.line        = ggplot2::element_line(color = "black", linewidth = 0.5),
      axis.ticks       = ggplot2::element_line(color = "black"),
      text             = ggplot2::element_text(color = "black"),
      legend.key       = ggplot2::element_blank(),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      plot.background  = ggplot2::element_rect(fill = "white", color = NA)
    )
}

perf_axis_limits <- function(x, mult = c(0.08, 0.19)) {
  r   <- range(x, na.rm = TRUE)
  pad <- diff(r) * mult
  c(r[1] - pad[1], r[2] + pad[2])
}

#' Bottom legend layout shared by US performance scatter plots.
us_performance_legend_theme <- function() {
  ggplot2::theme(
    legend.position = "bottom",
    legend.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.82)),
    legend.text = ggplot2::element_text(size = ggplot2::rel(0.72)),
    legend.key.width = grid::unit(0.65, "cm"),
    legend.key.height = grid::unit(0.45, "cm"),
    legend.box = "vertical",
    legend.box.just = "center",
    legend.box.spacing = grid::unit(0.15, "cm"),
    plot.margin = ggplot2::margin(8, 14, 18, 14)
  )
}

us_performance_shape_guide <- function() {
  ggplot2::guides(
    shape = ggplot2::guide_legend(
      ncol = 3,
      byrow = TRUE,
      override.aes = list(size = 3.6, stroke = 1)
    )
  )
}

us_results_prepare_plot <- function(results_tbl) {
  results_tbl |>
    dplyr::mutate(
      # Accept legacy display labels from older post-estimation CSVs
      name = dplyr::recode(
        as.character(name),
        "Wisdom of crowds" = "EBMA (wisdom of crowds)",
        "BMA (wisdom of crowds)" = "EBMA (wisdom of crowds)"
      ),
      model_class = dplyr::if_else(
        name %in% US_COMBINED_MODELS,
        "Combined",
        "Individual"
      ),
      point_shape = dplyr::if_else(
        name %in% US_COMBINED_MODELS,
        as.character(name),
        "Individual"
      ),
      neg_rmse = -rmse,
      label = as.character(name)
    ) |>
    dplyr::mutate(
      point_shape = factor(
        point_shape,
        levels = c("Individual", US_COMBINED_MODELS)
      )
    )
}

#' RMSE vs elpd-LFO scatter: open circles for components; distinct symbols per combiner.
save_us_performance_plot <- function(
    results_tbl,
    fig_path,
    title = NULL,
    subtitle = NULL,
    perf_font_scale = 1.3,
    perf_xlim = NULL,
    perf_ylim = NULL,
    label_combined_only = FALSE) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  if (!requireNamespace("ggrepel", quietly = TRUE)) {
    stop("Package 'ggrepel' is required.", call. = FALSE)
  }
  if (!requireNamespace("ggforce", quietly = TRUE)) {
    stop("Package 'ggforce' is required.", call. = FALSE)
  }

  perf_base_size <- 16 * perf_font_scale
  p_tbl_data     <- us_results_prepare_plot(results_tbl)

  ind <- p_tbl_data |> dplyr::filter(.data$model_class == "Individual")
  comb <- p_tbl_data |> dplyr::filter(.data$model_class == "Combined")

  shape_vals <- c("Individual" = 1L, us_combined_shapes)
  size_lookup <- c("Individual" = 3.2, us_combined_sizes) * perf_font_scale

  p_tbl_data <- p_tbl_data |>
    dplyr::mutate(
      pt_size = size_lookup[as.character(.data$point_shape)] *
        dplyr::if_else(.data$model_class == "Combined", 1.08, 1)
    )

  if (is.null(perf_xlim)) {
    perf_xlim <- perf_axis_limits(p_tbl_data$neg_rmse)
  }
  if (is.null(perf_ylim)) {
    perf_ylim <- perf_axis_limits(p_tbl_data$elpd_lfo)
  }

  label_df <- if (label_combined_only) {
    comb
  } else {
    p_tbl_data
  }

  p <- ggplot2::ggplot(p_tbl_data, ggplot2::aes(x = neg_rmse, y = elpd_lfo)) +
    ggforce::geom_mark_ellipse(
      data = ind,
      ggplot2::aes(group = 1, label = "Individual models"),
      label.buffer = grid::unit(12, "mm"),
      na.rm = TRUE,
      expand = grid::unit(6, "mm"),
      label.fontsize = 10 * perf_font_scale,
      label.fill = NA,
      label.colour = "grey30",
      con.colour = "grey60",
      colour = "grey40",
      fill = NA,
      linewidth = 0.45,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = ind,
      shape = 1L,
      size = 3.2 * perf_font_scale,
      stroke = 0.9,
      colour = "grey15",
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = comb,
      ggplot2::aes(shape = point_shape),
      size = 3.8 * perf_font_scale,
      stroke = 1.05,
      colour = "grey10",
      na.rm = TRUE
    ) +
    ggrepel::geom_text_repel(
      data = label_df,
      ggplot2::aes(label = label),
      size = 3.6 * perf_font_scale,
      show.legend = FALSE,
      na.rm = TRUE,
      box.padding = 0.7,
      point.padding = 0.5,
      min.segment.length = 0,
      force = 2,
      segment.color = "grey50",
      max.overlaps = Inf,
      seed = 42
    ) +
    ggplot2::scale_shape_manual(
      values = shape_vals,
      name = "Combined models",
      drop = TRUE
    ) +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_cartesian(
      xlim = perf_xlim,
      ylim = perf_ylim,
      clip = "on",
      expand = FALSE
    ) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = "-RMSE (higher is better)",
      y = "elpd-LFO (higher is better)",
      caption = paste(
        "Open circles: individual models;",
        "filled symbols: combined forecasts (shape = scheme)."
      )
    ) +
    theme_pub(base_size = perf_base_size) +
    us_performance_legend_theme() +
    us_performance_shape_guide()

  ggplot2::ggsave(fig_path, p, width = 11, height = 7.8)
  invisible(p)
}

write_us_results_tex <- function(results_tbl, tex_path) {
  if (!requireNamespace("glue", quietly = TRUE)) {
    stop("Package 'glue' is required.", call. = FALSE)
  }

  tex_tbl <- results_tbl |>
    dplyr::mutate(
      name = dplyr::recode(
        as.character(name),
        "Wisdom of crowds" = "EBMA (wisdom of crowds)",
        "BMA (wisdom of crowds)" = "EBMA (wisdom of crowds)"
      ),
      name     = gsub("&", "\\&", name, fixed = TRUE),
      rmse_fmt = ifelse(is.na(rmse), "", formatC(rmse, format = "f", digits = 2)),
      elpd_fmt = ifelse(is.na(elpd_lfo), "", formatC(elpd_lfo, format = "f", digits = 2)),
      rmse_fmt = rmse_fmt,  # no bold highlighting (journal style)
      elpd_fmt = elpd_fmt
    ) |>
    dplyr::select(name, rmse_fmt, elpd_fmt)

  tex_lines <- c(
    "\\begin{tabular}{lrr}",
    "\\hline",
    "Model & RMSE & elpd-LFO \\\\",
    "\\hline",
    vapply(
      seq_len(nrow(tex_tbl)),
      function(i) glue::glue("{tex_tbl$name[[i]]} & {tex_tbl$rmse_fmt[[i]]} & {tex_tbl$elpd_fmt[[i]]} \\\\"),
      character(1)
    ),
    "\\hline",
    "\\end{tabular}"
  )

  writeLines(tex_lines, tex_path, useBytes = TRUE)
  invisible(tex_path)
}
