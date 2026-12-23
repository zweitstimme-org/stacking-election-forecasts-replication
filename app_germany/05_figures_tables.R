#!/usr/bin/env Rscript
#
# Germany pipeline step 5 — figures and LaTeX tables. Fast; no Stan/brms.
#
# Run from app_germany/ after 04_estimation.R and 04c_weights_designs.R:
#   Rscript 05_figures_tables.R
#
# Writes
#   1. fig_de_coef_estimates.pdf          posterior coefficients (base models)
#   2. fig_de_forecasts_stacking_panel.pdf forecasts for the scored elections at
#      165/82/2 days: fundamental, poll and the Bayesian-stacking mixture with
#      expanding-window weights (04c), 5/6 intervals from the density mixture
#   3. everything in 05b_figures_tables_bs.R (main BS tables / figures)
#
# The Nov-2026 legacy outputs built on the pooled per-lead weights of 04
# (de_weights_by_lead.rds: plain stacking / WAIC / ... on all holdouts) were
# removed in the revision; all combination results now come from 04c / 05b.

source("setup.R")

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
})

options(warn = 1)

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 05 Figures & Tables", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

fig_dir <- "output/figures"
tab_dir <- "output/tables"
mdl_dir <- "output/mdl_est"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

req_core <- file.path(mdl_dir, c("de_pred_fund.rds", "de_pred_poll.rds",
                                 "de_pred_draws_fund.rds", "de_pred_draws_poll.rds",
                                 "de_bs_designs_weights.csv"))
missing_core <- req_core[!file.exists(req_core)]
if (length(missing_core) > 0)
  stop("Missing required files (run 04_estimation.R and 04c_weights_designs.R first):\n  ",
       paste(missing_core, collapse = "\n  "))

pred_fund  <- readRDS(file.path(mdl_dir, "de_pred_fund.rds"))
pred_poll  <- readRDS(file.path(mdl_dir, "de_pred_poll.rds"))
draws_fund <- readRDS(file.path(mdl_dir, "de_pred_draws_fund.rds"))
draws_poll <- readRDS(file.path(mdl_dir, "de_pred_draws_poll.rds"))
bs_weights <- read_csv(file.path(mdl_dir, "de_bs_designs_weights.csv"), show_col_types = FALSE)

theme_pub <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(color = "grey80", linewidth = 0.3),
      axis.line           = element_line(color = "black", linewidth = 0.5),
      axis.ticks          = element_line(color = "black"),
      text                = element_text(color = "black"),
      legend.key          = element_blank(),
      panel.background    = element_rect(fill = "white", color = NA),
      plot.background     = element_rect(fill = "white", color = NA)
    )
}

# ============================================================
# 1. LFO coefficient estimates (supplementary)
# ============================================================

log_section("1. Coefficient estimates figure")

key_leads_coef <- c(165L, 82L, 2L)

# Labels match SM log-link Dirichlet: α = exp(α0 + η). α0 scales concentration.
fund_param_labels <- c(
  Intercept        = "Intercept (\u03b1\u2080)",
  lr_voteshare_l1  = "Lagged vote share",
  chancellor_party = "Chancellor party",
  lr_polls_200_230 = "Long-run polls"
)

label_coef_param <- function(param) {
  if (param %in% names(fund_param_labels)) return(unname(fund_param_labels[param]))
  if (grepl("^lr_mt_", param)) return("Latent support (\u03b4)")
  if (param == "Intercept") return("Intercept (\u03b1\u2080)")
  param
}

has_coef_draws <- file.exists("output/mdl_est/de_coef_draws.rds")
if (!has_coef_draws) {
  message("  Note: de_coef_draws.rds not found — rerun 04_estimation.R for coefficient figure.")
} else {
  coef_draws <- readRDS("output/mdl_est/de_coef_draws.rds")

  coef_plot_df <- coef_draws %>%
    filter(model == "Fundamental" | lead %in% key_leads_coef) %>%
    mutate(
      param_label = vapply(param, label_coef_param, character(1)),
      model       = factor(model, levels = c("Fundamental", "Poll-based")),
      lead_label  = if_else(
        model == "Fundamental",
        NA_character_,
        paste0(lead, "d")
      )
    )

  # One forest plot: Fundamental block, then Poll rows by lead × parameter.
  coef_sum <- coef_plot_df %>%
    group_by(model, param_label, lead_label) %>%
    summarise(
      est = median(value),
      lo  = unname(quantile(value, probs = 1 / 12)),
      hi  = unname(quantile(value, probs = 11 / 12)),
      .groups = "drop"
    ) %>%
    mutate(
      row_label = if_else(
        model == "Fundamental",
        as.character(param_label),
        paste0(param_label, " (", lead_label, ")")
      )
    )

  fund_levels <- unname(fund_param_labels)
  poll_levels <- paste0(
    rep(c("Intercept (\u03b1\u2080)", "Latent support (\u03b4)"), times = 3L),
    " (",
    rep(c("165d", "82d", "2d"), each = 2L),
    ")"
  )
  # ggplot draws first factor level at the bottom → reverse so Fundamental is on top
  row_levels <- rev(c(fund_levels, poll_levels))

  coef_sum <- coef_sum %>%
    mutate(row_label = factor(row_label, levels = row_levels)) %>%
    filter(!is.na(row_label))

  # Separator between Fundamental (top) and Poll-based (bottom) blocks
  y_sep <- length(poll_levels) + 0.5

  # Greyscale-safe (PSRM): models differ by marker shape and grey level.
  p_coef <- ggplot(coef_sum, aes(x = est, y = row_label, colour = model, shape = model)) +
    geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.35) +
    geom_hline(yintercept = y_sep, colour = "grey80", linewidth = 0.45, linetype = "22") +
    geom_pointrange(
      aes(xmin = lo, xmax = hi),
      linewidth = 0.55,
      size = 0.7
    ) +
    scale_colour_manual(
      values = c("Fundamental" = "black", "Poll-based" = "grey40"),
      name = NULL
    ) +
    scale_shape_manual(
      values = c("Fundamental" = 16, "Poll-based" = 17),
      name = NULL
    ) +
    labs(
      title = "Posterior coefficient estimates (base models only)",
      subtitle = paste0(
        "Fundamental (top) pooled across LFO refits; poll-based (bottom) at 165/82/2 days.\n",
        "Intercept \u03b1\u2080 is common log-concentration (cancels in means; scales precision). ",
        "Points = medians; bars = 5/6 intervals."
      ),
      x = "Coefficient value",
      y = NULL
    ) +
    theme_pub(base_size = 12) +
    theme(
      legend.position = "bottom",
      axis.text.y = element_text(size = rel(0.95)),
      plot.subtitle = element_text(size = 9.5, colour = "grey30")
    )

  ggsave(
    file.path(fig_dir, "fig_de_coef_estimates.pdf"),
    p_coef,
    width = 8.5,
    height = 7,
    device = grDevices::cairo_pdf
  )
  message("Wrote: ", file.path(fig_dir, "fig_de_coef_estimates.pdf"))
}

# ============================================================
# 2. Forecast panel: scored elections x 3 leads x 3 models
# ============================================================

log_section("2. Forecast panel (scored elections, BS expanding window)")
panel_leads <- c(165L, 82L, 2L)
bs_exp <- bs_weights %>% filter(design == "expanding", method == "bayes_stacking")
panel_elections <- sort(unique(bs_exp$year))
q_lo <- function(M) apply(M, 2, stats::quantile, probs = 1 / 12)
q_hi <- function(M) apply(M, 2, stats::quantile, probs = 11 / 12)

panel_rows <- list()
for (yr in panel_elections) {
  ek <- paste0("election_", yr)
  pf <- pred_fund[[ek]]
  for (lead in panel_leads) {
    ln <- paste0("lead_", lead)
    fd <- draws_fund[[ek]][, pf$party, drop = FALSE]
    pd <- draws_poll[[ln]][[ek]][, pf$party, drop = FALSE]
    S  <- min(nrow(fd), nrow(pd))
    w_poll <- bs_exp$w_poll[bs_exp$year == yr & bs_exp$lead == lead]
    stopifnot(length(w_poll) == 1L)
    # Density mixture (as in the scores and 05b coverage): each draw comes
    # from the poll model with probability w_poll.
    set.seed(5000 + yr + lead)
    from_poll <- stats::runif(S) < w_poll
    M <- fd[seq_len(S), , drop = FALSE]
    M[from_poll, ] <- pd[seq_len(S), , drop = FALSE][from_poll, ]
    mk <- function(X, model, mean_vec) tibble(
      party = pf$party, observed = pf$observed, predicted = mean_vec,
      pred_lo = q_lo(X), pred_hi = q_hi(X), model = model)
    panel_rows[[length(panel_rows) + 1L]] <- bind_rows(
      mk(fd, "Fundamental", colMeans(fd)),
      mk(pd, "Poll-based", colMeans(pd)),
      # point = exact mixture mean, interval from mixture draws
      mk(M, "Bayesian stacking", (1 - w_poll) * colMeans(fd) + w_poll * colMeans(pd))
    ) %>% mutate(election = yr, lead = lead)
  }
}

panel_df <- bind_rows(panel_rows) %>%
  mutate(
    party_label   = de_party_label_factor(party),
    observed_pct  = observed * 100,
    predicted_pct = predicted * 100,
    pred_lo_pct   = pred_lo * 100,
    pred_hi_pct   = pred_hi * 100,
    in_interval   = observed_pct >= pred_lo_pct & observed_pct <= pred_hi_pct,
    election      = factor(election, levels = panel_elections),
    lead          = factor(lead, levels = panel_leads, labels = paste0(panel_leads, "d")),
    model         = factor(model, levels = c("Fundamental", "Poll-based", "Bayesian stacking"))
  )
obs_bg <- panel_df %>% distinct(election, party, party_label, observed_pct)
dodge_w <- 0.65

p_panel <- ggplot(panel_df, aes(x = party_label, group = lead)) +
  geom_col(data = obs_bg, aes(x = party_label, y = observed_pct), inherit.aes = FALSE,
           fill = "grey85", width = 0.82) +
  geom_linerange(aes(y = predicted_pct, ymin = pred_lo_pct, ymax = pred_hi_pct, color = lead),
                 position = position_dodge(width = dodge_w), linewidth = 0.55) +
  geom_point(aes(y = predicted_pct, color = lead, shape = lead),
             position = position_dodge(width = dodge_w), size = 2) +
  # Greyscale-safe (PSRM): leads differ by shape and grey level; misses are
  # marked by black open rings at the observed share.
  geom_point(aes(y = observed_pct, alpha = !in_interval), shape = 1, color = "black",
             stroke = 1.0, size = 3.2, position = position_dodge(width = dodge_w),
             show.legend = FALSE) +
  scale_color_manual(values = c("165d" = "grey60", "82d" = "grey35", "2d" = "black"),
                     name = "Days before election") +
  scale_shape_manual(values = c("165d" = 15, "82d" = 17, "2d" = 16),
                     name = "Days before election") +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0), guide = "none") +
  facet_grid(election ~ model, scales = "free_y") +
  scale_x_discrete(drop = TRUE) +
  scale_y_continuous(name = "Vote share (%)", expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL,
       caption = paste0(
         "Grey bars: observed. Points and lines: predictive mean and 5/6 interval at 165, 82 and 2 days (dodged).\n",
         "Open rings: observed share outside that interval. Bayesian stacking: expanding-window weights (fit on earlier elections).")) +
  theme_pub(base_size = 10) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.75)),
        strip.text = element_text(face = "bold"), legend.position = "bottom",
        plot.caption = element_text(hjust = 0))

ggsave(file.path(fig_dir, "fig_de_forecasts_stacking_panel.pdf"), p_panel,
       width = 12, height = 2.3 * length(panel_elections) + 2)
message("Wrote: ", file.path(fig_dir, "fig_de_forecasts_stacking_panel.pdf"))

# ============================================================
# 3. Bayesian stacking: expanding window + pooled (05b)
# ============================================================

if (file.exists("output/mdl_est/de_bs_designs_by_lead.csv")) {
  log_section("3. Bayesian stacking figures/tables (05b)")
  source("05b_figures_tables_bs.R")
} else {
  message("  Note: run 04c_weights_designs.R for the Bayesian-stacking outputs (05b).")
}

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
