#!/usr/bin/env Rscript
#
# Appendix: LFO predictive distributions by held-out election
# (component models + combined forecasts). Combined forecasts use the
# EXPANDING-WINDOW weights (main design): for each scored election the weights
# were fit on earlier LFO holdouts only (03: *_expanding_* draws / lpd / forecasts).
#
# Run from app_us/ after 03_post_estimation.R:
#   Rscript 04f_forecasts_appendix.R
#
# Uses combiner=TRUE years from us_brms_eval_years_*.csv when present so facets
# match the scored panel in the results table (1996–2024 at L_min=10).
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(ggplot2)
  library(forcats)
  library(scales)
})

options(warn = 1)

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

L_min  <- as.integer(Sys.getenv("L_MIN", unset = "10"))
ndraws <- 2000L

repo_root <- normalizePath(getwd())
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)

source(file.path(repo_root, "R", "us_post_estimation.R"), local = TRUE)

draws_path <- file.path(out_dir, paste0("us_brms_lfo_draws_common_Lmin_", L_min, "_S", ndraws, ".rds"))
lpd_path   <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))
eval_path  <- file.path(out_dir, paste0("us_brms_eval_years_common_Lmin_", L_min, ".csv"))
comb_draws_path <- file.path(
  out_dir, paste0("us_brms_combined_draws_expanding_common_Lmin_", L_min, "_S", ndraws, ".rds")
)
comb_lpd_path <- file.path(out_dir, paste0("us_brms_combined_lpd_expanding_common_Lmin_", L_min, ".csv"))

stopifnot(file.exists(draws_path), file.exists(lpd_path))
stopifnot(file.exists(comb_draws_path), file.exists(comb_lpd_path))

theme_pub <- function(base_size = 12, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey80", linewidth = 0.3),
      axis.line        = element_line(color = "black", linewidth = 0.5),
      text             = element_text(color = "black"),
      legend.key       = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA),
      strip.text       = element_text(face = "bold")
    )
}

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04f Forecast appendix", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))

draws         <- readRDS(draws_path)
combined_draws <- readRDS(comb_draws_path)
lpd_long <- read_csv(lpd_path, show_col_types = FALSE) |>
  filter(is.finite(lpd)) |>
  mutate(year = as.integer(year))
comb_lpd <- read_csv(comb_lpd_path, show_col_types = FALSE) |>
  filter(is.finite(lpd)) |>
  mutate(year = as.integer(year))

eval_years <- if (file.exists(eval_path)) {
  read_csv(eval_path, show_col_types = FALSE) |>
    filter(combiner) |>
    pull(year) |>
    sort()
} else {
  sort(unique(lpd_long$year))
}

model_names <- sort(names(draws))
comb_methods <- intersect(c(COMBINED_METHODS_ALL, "best_so_far"), names(combined_draws))

interval_rows <- list()
for (yy in eval_years) {
  obs <- lpd_long |>
    filter(year == yy, model == model_names[[1L]]) |>
    pull(observed)
  if (!length(obs)) next
  obs <- obs[[1L]]

  for (m in model_names) {
    dd <- draws[[m]][[as.character(yy)]]
    if (is.null(dd) || anyNA(dd)) next
    lpd_val <- lpd_long |>
      filter(year == yy, model == m) |>
      pull(lpd)
    if (!length(lpd_val)) next

    interval_rows[[length(interval_rows) + 1L]] <- tibble(
      year      = yy,
      model     = us_model_display(m),
      model_key = m,
      model_class = "Individual",
      observed  = obs,
      pred_mean = mean(dd),
      pred_lo   = unname(stats::quantile(dd, probs = 1 / 12)),
      pred_hi   = unname(stats::quantile(dd, probs = 11 / 12)),
      lpd       = lpd_val[[1L]]
    )
  }

  for (meth in comb_methods) {
    dd <- combined_draws[[meth]][[as.character(yy)]]
    if (is.null(dd) || anyNA(dd)) next
    comb_row <- comb_lpd |>
      filter(year == yy, method == meth)
    if (!nrow(comb_row)) next
    lpd_val <- comb_row$lpd

    # Point = exact mixture mean (matches the results table); interval from draws.
    interval_rows[[length(interval_rows) + 1L]] <- tibble(
      year      = yy,
      model     = combined_method_display(meth),
      model_key = meth,
      model_class = "Combined",
      observed  = obs,
      pred_mean = comb_row$pred_mean[[1L]],
      pred_lo   = unname(stats::quantile(dd, probs = 1 / 12)),
      pred_hi   = unname(stats::quantile(dd, probs = 11 / 12)),
      lpd       = lpd_val[[1L]]
    )
  }
}

# Within each year: Combined block above Individual; within block, sort by lpd (best at top).
interval_df <- bind_rows(interval_rows) |>
  mutate(
    model_class = factor(model_class, levels = c("Combined", "Individual"))
  ) |>
  group_by(year) |>
  arrange(model_class, desc(lpd), .by_group = TRUE) |>
  mutate(
    model = factor(
      as.character(model),
      levels = rev(unique(as.character(model)))
    )
  ) |>
  ungroup() |>
  mutate(
    year = factor(year, levels = eval_years)
  )

obs_df <- interval_df |>
  distinct(year, observed)

p_all <- ggplot(interval_df, aes(y = model)) +
  geom_vline(
    data = obs_df,
    aes(xintercept = observed),
    inherit.aes = FALSE,
    colour = "grey25",
    linewidth = 0.9
  ) +
  geom_linerange(
    aes(xmin = pred_lo, xmax = pred_hi, colour = model_class),
    linewidth = 0.7,
    show.legend = FALSE
  ) +
  geom_point(
    aes(x = pred_mean, colour = model_class, shape = model_class),
    size = 2.2
  ) +
  facet_wrap(~year, ncol = 4, scales = "free_x") +
  scale_colour_manual(
    # Greyscale-safe (PSRM): combined = black triangles, individual = grey circles
    values = c("Individual" = "grey55", "Combined" = "black"),
    name = NULL
  ) +
  scale_shape_manual(
    values = c("Individual" = 16, "Combined" = 17),
    name = NULL
  ) +
  scale_x_continuous(
    labels = label_number(accuracy = 0.1),
    expand = expansion(mult = c(0.04, 0.04))
  ) +
  labs(
    title = NULL,
    subtitle = NULL,
    caption = paste0(
      "Combined forecasts use expanding-window weights. Within each year: combined above individual,\n",
      "each block ordered by log predictive density (best at top). Vertical line: observed; bars: 5/6 central predictive intervals."
    ),
    x = "Incumbent-party two-party vote (%)",
    y = NULL
  ) +
  theme_pub() +
  theme(
    axis.text.y = element_text(size = rel(0.68)),
    panel.spacing = unit(1.1, "lines"),
    legend.position = "bottom",
    plot.caption = element_text(hjust = 0, size = rel(0.8))
  )

fig_all <- file.path(fig_dir, "fig_usapp_forecasts_appendix.pdf")
# Taller: 9 components + 6 combiners per facet
ggsave(fig_all, p_all, width = 13, height = 11.5)
message("Wrote: ", fig_all)

# Non-faceted companion: combined methods + observed only
fc_path <- file.path(out_dir, paste0("us_brms_forecasts_expanding_common_Lmin_", L_min, ".csv"))
if (file.exists(fc_path)) {
  comb_names <- c(
    "Observed", "Bayesian stacking", "Stacking", "EBMA (wisdom of crowds)",
    "Pseudo-BMA", "Pseudo-BMA+", "Equal weights", "Best model so far"
  )
  plot_comb <- read_csv(fc_path, show_col_types = FALSE) |>
    mutate(
      year = as.integer(year),
      # Accept legacy CSV labels from older post-estimation runs
      forecaster = dplyr::recode(
        forecaster,
        "Wisdom of crowds" = "EBMA (wisdom of crowds)",
        "BMA (wisdom of crowds)" = "EBMA (wisdom of crowds)"
      )
    ) |>
    filter(forecaster %in% comb_names, year %in% eval_years) |>
    mutate(forecaster = fct_relevel(forecaster, comb_names))

  # Greyscale-safe (PSRM): one panel per combination scheme (solid black line,
  # filled points) against the observed outcome (dashed grey line, open
  # circles), instead of eight coloured lines in one panel.
  obs_comb <- plot_comb |>
    filter(forecaster == "Observed") |>
    select(year, observed = forecast)
  comb_only <- plot_comb |>
    filter(forecaster != "Observed") |>
    mutate(forecaster = factor(as.character(forecaster), levels = comb_names[-1]))
  obs_rep <- tidyr::crossing(obs_comb, forecaster = factor(comb_names[-1], levels = comb_names[-1]))
  p_comb <- ggplot(comb_only, aes(x = year)) +
    geom_line(data = obs_rep, aes(y = observed, linetype = "Observed"),
              colour = "grey45", linewidth = 0.6) +
    geom_point(data = obs_rep, aes(y = observed, shape = "Observed"),
               colour = "grey45", size = 1.9, stroke = 0.7) +
    geom_line(aes(y = forecast, linetype = "Combined forecast"), colour = "black", linewidth = 0.8) +
    geom_point(aes(y = forecast, shape = "Combined forecast"), colour = "black", size = 1.9) +
    facet_wrap(~forecaster, ncol = 4) +
    scale_linetype_manual(values = c("Combined forecast" = "solid", "Observed" = "22"), name = NULL) +
    scale_shape_manual(values = c("Combined forecast" = 16, "Observed" = 1), name = NULL) +
    scale_x_continuous(breaks = sort(unique(plot_comb$year))) +
    scale_y_continuous(labels = label_number(accuracy = 0.1)) +
    labs(
      title = NULL,
      subtitle = bquote("Expanding-window weights, scored elections, " * L[min] == .(L_min)),
      x = "Election year",
      y = "Incumbent-party two-party vote (%)"
    ) +
    theme_pub(base_size = 13) +
    theme(
      legend.position = c(0.875, 0.22),
      legend.key.width = unit(1.2, "cm"),
      legend.text = element_text(size = rel(0.9)),
      axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.75)),
      strip.text = element_text(face = "bold"),
      panel.spacing.x = unit(0.9, "lines")
    )

  fig_comb <- file.path(fig_dir, "fig_usapp_forecasts_combined_appendix.pdf")
  ggsave(fig_comb, p_comb, width = 11, height = 6.4)
  message("Wrote: ", fig_comb)
}

message("Done.")
