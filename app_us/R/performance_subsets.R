# Combined-model performance over model subsets (jackknife + all combinations).
# Used by 04b_performance_subsets.R and 04e_jackknife_leavek.R.
#
# For each subset of the nine-model pool, recomputes stacking / Pseudo-BMA(+) /
# WAIC weights and scores RMSE + ELPD on the same evaluation years as the main
# post-estimation panel (see eval_years argument). Wisdom-of-crowds is omitted
# here (main comparison is stacking vs pseudo-BMA/WAIC).

us_model_pretty <- function(x) {
  dplyr::case_when(
    x == "algara"           ~ "M1 (Algara et al. 2025)",
    x == "lockerbie"        ~ "M2 (Lockerbie 2001)",
    x == "tien"             ~ "M3 (Tien & Lewis-Beck 2025)",
    x == "saeki"            ~ "M4 (Saeki 2025)",
    x == "fair"             ~ "M5 (Fair 2022)",
    x == "abramowitz"       ~ "M6 (Abramowitz 2008)",
    x == "erikson_wlezien"  ~ "M7 (Erikson & Wlezien 2008)",
    x == "hibbs"            ~ "M8 (Hibbs 2000)",
    x == "campbell"         ~ "M9 (Campbell 2008)",
    TRUE                    ~ as.character(x)
  )
}

us_model_short <- function(x) {
  dplyr::case_when(
    x == "algara"           ~ "M1",
    x == "lockerbie"        ~ "M2",
    x == "tien"             ~ "M3",
    x == "saeki"            ~ "M4",
    x == "fair"             ~ "M5",
    x == "abramowitz"       ~ "M6",
    x == "erikson_wlezien"  ~ "M7",
    x == "hibbs"            ~ "M8",
    x == "campbell"         ~ "M9",
    TRUE                    ~ as.character(x)
  )
}

COMBINED_METHODS <- c("stacking", "pseudobma", "pseudobma_bb", "waic")

combined_method_label <- function(method) {
  dplyr::case_when(
    method == "stacking"     ~ "Stacking",
    method == "pseudobma"    ~ "Pseudo-BMA",
    method == "pseudobma_bb" ~ "Pseudo-BMA+",
    method == "waic"         ~ "WAIC",
    TRUE                     ~ as.character(method)
  )
}

combined_method_palette <- c(
  "Stacking"    = "#1b9e77",
  "Pseudo-BMA"  = "#d95f02",
  "Pseudo-BMA+" = "#7570b3",
  "WAIC"        = "#e7298a"
)

combined_method_shape <- c(
  "Stacking"    = 16L,
  "Pseudo-BMA"  = 17L,
  "Pseudo-BMA+" = 15L,
  "WAIC"        = 18L
)

perf_log_sum_exp <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) {
    return(-Inf)
  }
  m <- max(x)
  m + log(sum(exp(x - m)))
}

perf_normalize_weights <- function(w, eps = 1e-12) {
  w2 <- pmax(as.numeric(w), eps)
  w2 / sum(w2)
}

subset_key <- function(models) {
  paste(sort(models), collapse = "+")
}

subset_method_key <- function(models, method) {
  paste(subset_key(models), method, sep = "|")
}

#' Evaluate stacking / Pseudo-BMA(+) / WAIC on one model subset.
#'
#' @param eval_years Election years to use for weight fitting and scoring.
#'   Should match combiner=TRUE years from 03 (e.g. 1996–2024 at L_min=10).
#'   If NULL, derives them from this subset's complete holdouts with the same
#'   ≥4-prior-holdout rule as run_us_post_estimation().
eval_combined_subset <- function(
    model_subset,
    draws,
    lpd_long,
    ndraws,
    seed = 123L,
    eval_years = NULL) {
  model_subset <- sort(unique(model_subset))
  if (!length(model_subset)) {
    return(NULL)
  }

  lpd_wide <- lpd_long |>
    dplyr::filter(model %in% model_subset, is.finite(lpd)) |>
    dplyr::select(year, model, lpd) |>
    tidyr::pivot_wider(names_from = model, values_from = lpd)

  if (!all(model_subset %in% names(lpd_wide))) {
    return(NULL)
  }

  if (!"elpd_waic_point" %in% names(lpd_long)) {
    stop("lpd_long missing elpd_waic_point; re-run 02_estimation.R.", call. = FALSE)
  }

  waic_wide <- lpd_long |>
    dplyr::filter(model %in% model_subset, is.finite(elpd_waic_point)) |>
    dplyr::select(year, model, elpd_waic_point) |>
    tidyr::pivot_wider(names_from = model, values_from = elpd_waic_point)

  lpd_meta <- lpd_long |>
    dplyr::filter(model == model_subset[[1L]]) |>
    dplyr::select(year, observed) |>
    dplyr::distinct()

  keep <- stats::complete.cases(lpd_wide[, model_subset, drop = FALSE])
  if (sum(keep) < 3L) {
    return(NULL)
  }

  years_complete <- sort(as.integer(lpd_wide$year[keep]))

  # Align with main results table: score only years with enough prior history.
  if (is.null(eval_years)) {
    min_prior <- 4L
    years_kept <- years_complete[vapply(
      years_complete,
      function(yy) sum(years_complete < yy) >= min_prior,
      logical(1L)
    )]
  } else {
    years_kept <- sort(intersect(years_complete, as.integer(eval_years)))
  }
  if (length(years_kept) < 3L) {
    return(NULL)
  }

  # Matrices in years_kept order for weight fitting (same years as scoring).
  lpd_mat   <- as.matrix(lpd_wide[match(years_kept, lpd_wide$year), model_subset, drop = FALSE])
  waic_mat  <- as.matrix(waic_wide[match(years_kept, waic_wide$year), model_subset, drop = FALSE])
  subset_id <- subset_key(model_subset)

  if (ncol(lpd_mat) == 1L) {
    unit_w <- perf_normalize_weights(1)
    names(unit_w) <- model_subset
    weights <- stats::setNames(
      rep(list(unit_w), length(COMBINED_METHODS)),
      COMBINED_METHODS
    )
  } else {
    elpd_waic_total <- colSums(waic_mat)
    waic_w          <- exp(elpd_waic_total - max(elpd_waic_total))
    waic_w          <- perf_normalize_weights(waic_w)
    names(waic_w)   <- model_subset
    weights <- list(
      stacking     = perf_normalize_weights(loo::stacking_weights(lpd_mat)),
      pseudobma    = perf_normalize_weights(loo::pseudobma_weights(lpd_mat, BB = FALSE)),
      pseudobma_bb = perf_normalize_weights(loo::pseudobma_weights(lpd_mat, BB = TRUE)),
      waic         = waic_w
    )
    for (nm in names(weights)) {
      names(weights[[nm]]) <- model_subset
    }
  }

  method_stats <- stats::setNames(
    vector("list", length(COMBINED_METHODS)),
    COMBINED_METHODS
  )
  for (meth in COMBINED_METHODS) {
    method_stats[[meth]] <- list(lpd = numeric(), pred = numeric(), observed = numeric())
  }

  old_seed <- if (exists(".Random.seed", envir = .GlobalEnv)) {
    get(".Random.seed", envir = .GlobalEnv)
  } else {
    NULL
  }
  set.seed(seed)

  for (yy in years_kept) {
    has_draws <- all(vapply(
      model_subset,
      function(m) {
        dd <- draws[[m]][[as.character(yy)]]
        !is.null(dd) && length(dd) == ndraws && !anyNA(dd)
      },
      logical(1L)
    ))
    if (!has_draws) {
      next
    }

    dd <- stats::setNames(
      lapply(model_subset, function(m) draws[[m]][[as.character(yy)]]),
      model_subset
    )
    lpds     <- setNames(as.numeric(lpd_wide[lpd_wide$year == yy, model_subset, drop = FALSE]), model_subset)
    observed <- lpd_meta$observed[lpd_meta$year == yy][[1L]]

    for (meth in COMBINED_METHODS) {
      w <- weights[[meth]]
      k <- sample(model_subset, size = ndraws, replace = TRUE, prob = w)
      pred_draws <- vapply(seq_len(ndraws), function(i) dd[[k[[i]]]][[i]], numeric(1))
      method_stats[[meth]]$lpd <- c(
        method_stats[[meth]]$lpd,
        perf_log_sum_exp(log(w) + lpds)
      )
      method_stats[[meth]]$pred <- c(method_stats[[meth]]$pred, mean(pred_draws))
      method_stats[[meth]]$observed <- c(method_stats[[meth]]$observed, observed)
    }
  }

  if (!is.null(old_seed)) {
    assign(".Random.seed", old_seed, envir = .GlobalEnv)
  }

  out <- list()
  for (meth in COMBINED_METHODS) {
    n_yr <- length(method_stats[[meth]]$lpd)
    if (n_yr < 3L) {
      next
    }
    pred_v <- method_stats[[meth]]$pred
    obs_v  <- method_stats[[meth]]$observed
    out[[length(out) + 1L]] <- tibble::tibble(
      subset_key  = subset_id,
      models      = list(model_subset),
      n_models    = length(model_subset),
      method      = meth,
      method_name = combined_method_label(meth),
      n_years     = n_yr,
      rmse        = sqrt(mean((pred_v - obs_v)^2)),
      elpd_lfo    = sum(method_stats[[meth]]$lpd)
    )
  }

  if (!length(out)) {
    return(NULL)
  }
  dplyr::bind_rows(out)
}

all_model_subsets <- function(models) {
  models <- sort(unique(models))
  out    <- list()
  for (k in seq_along(models)) {
    out <- c(out, utils::combn(models, k, simplify = FALSE))
  }
  out
}

theme_pub <- function(base_size = 16, base_family = "") {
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

#' RMSE vs elpd-lfo: full-pool reference combined methods + subset sweeps by scheme.
save_performance_subsets_plot <- function(
    subset_results,
    reference_tbl,
    fig_path,
    progress_label = NULL,
    perf_xlim = NULL,
    perf_ylim = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  if (!requireNamespace("ggrepel", quietly = TRUE)) {
    stop("Package 'ggrepel' is required.", call. = FALSE)
  }

  ref <- reference_tbl |>
    dplyr::transmute(
      name,
      method_name = name,
      rmse,
      elpd_lfo,
      neg_rmse = -rmse
    )

  sub <- subset_results |>
    dplyr::mutate(neg_rmse = -rmse)

  if (is.null(perf_xlim)) {
    perf_xlim <- perf_axis_limits(c(ref$neg_rmse, sub$neg_rmse))
  }
  if (is.null(perf_ylim)) {
    perf_ylim <- perf_axis_limits(c(ref$elpd_lfo, sub$elpd_lfo))
  }

  label_df <- sub |>
    dplyr::filter(.data$phase == "jackknife", .data$method == "stacking")

  p <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$phase == "combination", !.data$highlight),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, colour = method_name),
      shape = 16,
      size = 0.75,
      alpha = 0.18
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$phase == "jackknife"),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, colour = method_name, shape = method_name),
      size = 2.6,
      alpha = 0.9
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$highlight),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, colour = method_name, shape = method_name),
      size = 3.6,
      stroke = 1.1
    ) +
    ggplot2::geom_point(
      data = ref,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, colour = method_name, shape = method_name),
      size = 3.2,
      stroke = 1.2,
      fill = "white"
    ) +
    ggrepel::geom_text_repel(
      data = label_df,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, label = label),
      size = 3.1,
      colour = "grey20",
      box.padding = 0.4,
      point.padding = 0.2,
      segment.color = "grey60",
      max.overlaps = 20
    ) +
    ggplot2::scale_colour_manual(values = combined_method_palette, name = "Combination scheme") +
    ggplot2::scale_shape_manual(values = combined_method_shape, name = "Combination scheme") +
    ggplot2::scale_x_continuous(expand = c(0, 0)) +
    ggplot2::scale_y_continuous(expand = c(0, 0)) +
    ggplot2::coord_cartesian(
      xlim = perf_xlim,
      ylim = perf_ylim,
      clip = "on",
      expand = FALSE
    ) +
    ggplot2::labs(
      title = "Combined-model performance over model subsets",
      subtitle = progress_label,
      x = "-RMSE (higher is better)",
      y = "elpd-lfo (higher is better)",
      caption = paste(
        "Open markers: full 9-model pool (03_post_estimation.R);",
        "coloured triangles: jackknife leave-one-out by scheme;",
        "faint dots: all other subsets (all four schemes, low alpha);",
        "large markers: full subset or best elpd subset per scheme."
      )
    ) +
    theme_pub(base_size = 14) +
    ggplot2::theme(legend.position = "bottom")

  ggplot2::ggsave(fig_path, p, width = 10.5, height = 7.2)
  invisible(p)
}

#' Stacking-only variant of the subsets performance plot (paper SM).
save_performance_subsets_plot_stacking <- function(
    subset_results,
    reference_tbl,
    fig_path,
    progress_label = NULL,
    perf_xlim = NULL,
    perf_ylim = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  if (!requireNamespace("ggrepel", quietly = TRUE)) {
    stop("Package 'ggrepel' is required.", call. = FALSE)
  }

  stacking_colour <- combined_method_palette[["Stacking"]]

  ref <- reference_tbl |>
    dplyr::transmute(
      name,
      rmse,
      elpd_lfo,
      neg_rmse = -rmse
    )

  sub <- subset_results |>
    dplyr::filter(.data$method == "stacking") |>
    dplyr::mutate(neg_rmse = -rmse)

  if (is.null(perf_xlim)) {
    perf_xlim <- perf_axis_limits(c(ref$neg_rmse, sub$neg_rmse))
  }
  if (is.null(perf_ylim)) {
    perf_ylim <- perf_axis_limits(c(ref$elpd_lfo, sub$elpd_lfo))
  }

  label_df <- sub |>
    dplyr::filter(.data$phase == "jackknife")

  p <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$phase == "combination", !.data$highlight),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 16,
      size = 0.85,
      alpha = 0.22
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$phase == "jackknife"),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 17,
      size = 2.8,
      alpha = 0.9
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(sub, .data$highlight),
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 16,
      size = 3.8,
      stroke = 1.1
    ) +
    ggplot2::geom_point(
      data = ref,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 21,
      size = 3.4,
      stroke = 1.2,
      fill = "white"
    ) +
    ggrepel::geom_text_repel(
      data = label_df,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, label = label),
      size = 3.2,
      colour = "grey20",
      box.padding = 0.4,
      point.padding = 0.2,
      segment.color = "grey60",
      max.overlaps = 20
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
      title = "Stacking performance over model subsets",
      subtitle = progress_label,
      x = "-RMSE (higher is better)",
      y = "elpd-lfo (higher is better)",
      caption = paste(
        "Open marker: full 9-model pool;",
        "triangles: jackknife leave-one-out;",
        "faint dots: other subsets (low alpha)."
      )
    ) +
    theme_pub(base_size = 14) +
    ggplot2::theme(legend.position = "none")

  ggplot2::ggsave(fig_path, p, width = 10.5, height = 7.2)
  invisible(p)
}

#' Jackknife leave-k-out performance (stacking only): full pool reference + subset markers.
save_jackknife_leavek_plot <- function(
    subset_results,
    reference_tbl,
    fig_path,
    leave_k,
    n_pool = NULL,
    ref_label = "Full pool (stacking)",
    perf_xlim = NULL,
    perf_ylim = NULL) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' is required.", call. = FALSE)
  }
  if (!requireNamespace("ggrepel", quietly = TRUE)) {
    stop("Package 'ggrepel' is required.", call. = FALSE)
  }

  stacking_colour <- combined_method_palette[["Stacking"]]

  if (is.null(n_pool)) {
    n_pool <- max(subset_results$n_models, na.rm = TRUE) + leave_k
  }

  sub <- subset_results |>
    dplyr::filter(
      .data$method == "stacking",
      .data$n_models == n_pool - leave_k
    )

  if ("leave_k" %in% names(sub)) {
    sub <- sub |> dplyr::filter(.data$leave_k == leave_k)
  }

  sub <- sub |>
    dplyr::mutate(neg_rmse = -rmse)

  if (nrow(sub) == 0L) {
    stop("No jackknife leave-", leave_k, "-out stacking rows found.", call. = FALSE)
  }

  ref <- reference_tbl |>
    dplyr::transmute(
      name,
      rmse,
      elpd_lfo,
      neg_rmse = -rmse,
      label    = ref_label
    )

  if (is.null(perf_xlim)) {
    perf_xlim <- perf_axis_limits(c(ref$neg_rmse, sub$neg_rmse))
  }
  if (is.null(perf_ylim)) {
    perf_ylim <- perf_axis_limits(c(ref$elpd_lfo, sub$elpd_lfo))
  }

  label_df <- dplyr::bind_rows(
    sub |> dplyr::filter(!is.na(.data$label)),
    ref
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_point(
      data = sub,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 17,
      size = 2.8,
      alpha = 0.9
    ) +
    ggplot2::geom_point(
      data = ref,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo),
      colour = stacking_colour,
      shape = 21,
      size = 3.6,
      stroke = 1.2,
      fill = "white"
    ) +
    ggrepel::geom_text_repel(
      data = label_df,
      ggplot2::aes(x = neg_rmse, y = elpd_lfo, label = label),
      size = 3.1,
      colour = "grey20",
      fontface = ifelse(label_df$label == ref_label, "bold", "plain"),
      box.padding = 0.4,
      point.padding = 0.2,
      segment.color = "grey60",
      max.overlaps = 40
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
      title = sprintf("Stacking jackknife: leave-%d-out (%d subsets)", leave_k, nrow(sub)),
      subtitle = "Open marker: full model pool; triangles: stacking without listed component(s)",
      x = "-RMSE (higher is better)",
      y = "elpd-lfo (higher is better)",
      caption = paste0(
        "Each triangle drops ", leave_k, " component model",
        if (leave_k > 1L) "s" else "",
        "; reference is stacking on all ", n_pool, " models."
      )
    ) +
    theme_pub(base_size = 14) +
    ggplot2::theme(legend.position = "none")

  ggplot2::ggsave(fig_path, p, width = 10.5, height = 7.2)
  invisible(p)
}

#' Evaluate stacking on all subsets that omit exactly leave_k models.
eval_jackknife_leavek <- function(
    all_models,
    leave_k,
    draws,
    lpd_long,
    ndraws,
    seed = 123L,
    eval_years = NULL) {
  if (leave_k < 1L || leave_k >= length(all_models)) {
    return(NULL)
  }
  combos <- utils::combn(all_models, length(all_models) - leave_k, simplify = FALSE)
  rows   <- list()
  for (models_i in combos) {
    left_out <- setdiff(all_models, models_i)
    eval_tbl <- eval_combined_subset(
      models_i,
      draws      = draws,
      lpd_long   = lpd_long,
      ndraws     = ndraws,
      seed       = seed,
      eval_years = eval_years
    )
    if (is.null(eval_tbl)) next
    stk <- eval_tbl |> dplyr::filter(.data$method == "stacking")
    if (nrow(stk) != 1L) next
    label <- if (leave_k == 1L) {
      paste0("w/o ", us_model_short(left_out[[1L]]))
    } else {
      paste0("w/o ", paste(vapply(left_out, us_model_short, character(1L)), collapse = ", "))
    }
    rows[[length(rows) + 1L]] <- stk |>
      dplyr::mutate(
        phase     = "jackknife",
        leave_k   = leave_k,
        left_out  = paste(left_out, collapse = "+"),
        label     = label,
        highlight = FALSE
      )
  }
  if (!length(rows)) return(NULL)
  dplyr::bind_rows(rows)
}
