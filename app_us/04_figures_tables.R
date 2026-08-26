#!/usr/bin/env Rscript
#
# US pipeline step 4 — main-text / core SM figures and LaTeX results table.
# Fast; re-run freely after 03_post_estimation.R without touching estimation.
#
# Run from app_us/:
#   Rscript 04_figures_tables.R
#
# Reads (output/mdl_est/, L_min must match 02/03):
#   us_brms_weights_common_Lmin_{L}.csv
#   us_brms_results_table_common_Lmin_{L}.csv
#   us_brms_lfo_lpd_common_Lmin_{L}.csv
#   input/data/yearly_returns_and_covariates.csv
#
# Writes:
#   output/tables/us_results_table_common_Lmin_{L}.tex
#   output/figures/fig_usapp_{weights,weights_stacked,performance,lpd,coverage}.pdf
#

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(tidyr)
  library(glue)
  library(ggplot2)
  library(scales)
  library(forcats)
  library(ggrepel)
  library(ggh4x)
  library(ggforce)
})

options(warn = 1)  # show warnings immediately, not collected at end

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

# --- Parameters (must match 02_estimation.R / 03_post_estimation.R) ---
L_min <- as.integer(Sys.getenv("L_MIN", unset = "10"))

repo_root <- normalizePath(getwd())
source(file.path(repo_root, "R", "us_performance_plots.R"), local = TRUE)
out_dir   <- file.path(repo_root, "output", "mdl_est")
fig_dir   <- file.path(repo_root, "output", "figures")
tab_dir   <- file.path(repo_root, "output", "tables")
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

weights_path <- file.path(out_dir, paste0("us_brms_weights_common_Lmin_", L_min, ".csv"))
results_path <- file.path(out_dir, paste0("us_brms_results_table_common_Lmin_", L_min, ".csv"))
lpd_path     <- file.path(out_dir, paste0("us_brms_lfo_lpd_common_Lmin_", L_min, ".csv"))
cov_path     <- file.path(repo_root, "input", "data", "yearly_returns_and_covariates.csv")

req <- c(weights = weights_path, results = results_path, lpd = lpd_path, covariates = cov_path)
miss <- req[!file.exists(req)]
if (length(miss) > 0) {
  stop(
    "Missing input file(s) for 04_figures_tables.R:\n",
    paste0("  - ", miss, collapse = "\n"),
    "\n\nFigures need outputs under output/mdl_est/ from the estimation pipeline.\n",
    "From this directory (app_us/), run in order:\n",
    "  Rscript 01_prepare_data.R   # if yearly_returns_and_covariates.csv is missing\n",
    "  Rscript 02_estimation.R     # slow: LFO brms fits + draws + lpd CSV\n",
    "  Rscript 03_post_estimation.R  # weights, combined eval, results CSV\n",
    "  Rscript 04_figures_tables.R\n",
    call. = FALSE
  )
}

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 04 Figures & Tables", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

weights_tbl <- readr::read_csv(weights_path, show_col_types = FALSE)
results_tbl <- readr::read_csv(results_path, show_col_types = FALSE)
lpd_long    <- readr::read_csv(lpd_path,     show_col_types = FALSE) %>% mutate(year = as.integer(year))
cov         <- readr::read_csv(cov_path,     show_col_types = FALSE) %>% arrange(year)

# Match `03_post_estimation.R` — display names only (CSV `model` keys stay short)
us_model_pretty <- function(x) {
  dplyr::case_when(
    x == "algara"    ~ "M1 (Algara et al. 2025)",
    x == "lockerbie" ~ "M2 (Lockerbie 2001)",
    x == "tien"      ~ "M3 (Tien & Lewis-Beck 2025)",
    x == "saeki"     ~ "M4 (Saeki 2025)",
    x == "fair"       ~ "M5 (Fair 2022)",
    x == "abramowitz"      ~ "M6 (Abramowitz 2008)",
    x == "erikson_wlezien" ~ "M7 (Erikson & Wlezien 2008)",
    x == "hibbs"           ~ "M8 (Hibbs 2000)",
    x == "campbell"        ~ "M9 (Campbell 2008)",
    TRUE                   ~ as.character(x)
  )
}

us_fig_model_levels <- c(
  "M1 (Algara et al. 2025)",
  "M2 (Lockerbie 2001)",
  "M3 (Tien & Lewis-Beck 2025)",
  "M4 (Saeki 2025)",
  "M5 (Fair 2022)",
  "M6 (Abramowitz 2008)",
  "M7 (Erikson & Wlezien 2008)",
  "M8 (Hibbs 2000)",
  "M9 (Campbell 2008)"
)

cov_component_levels <- c(
  "Observed incumbent-party two-party vote",
  "M1 (Algara et al. 2025)",
  "M2 (Lockerbie 2001)",
  "M3 (Tien & Lewis-Beck 2025)",
  "M4 (Saeki 2025)",
  "M5 (Fair 2022)",
  "M6 (Abramowitz 2008)",
  "M7 (Erikson & Wlezien 2008)",
  "M8 (Hibbs 2000)",
  "M9 (Campbell 2008)"
)


# GGplot Theme
theme_pub <- function(base_size = 16, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      # Remove minor clutter
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey80", size = 0.3),
      
      # Stronger axis lines for print
      axis.line        = element_line(color = "black", size = 0.5),
      axis.ticks       = element_line(color = "black"),
      
      # Black text everywhere
      text             = element_text(color = "black"),
      
      # Legend tweaks
      legend.key       = element_blank(),
      
      # Background: pure white for print
      panel.background = element_rect(fill = "white", color = NA),
      plot.background  = element_rect(fill = "white", color = NA)
    )
}

log_section("1. LaTeX results table")

write_us_results_tex(results_tbl, tex_path <- file.path(tab_dir, paste0("us_results_table_common_Lmin_", L_min, ".tex")))
message("Wrote: ", tex_path)

us_model_fill_est <- c(
  "M1 (Algara et al. 2025)"     = "grey15",
  "M2 (Lockerbie 2001)"         = "grey30",
  "M3 (Tien & Lewis-Beck 2025)" = "grey45",
  "M4 (Saeki 2025)"             = "grey60",
  "M5 (Fair 2022)"              = "grey75",
  "M6 (Abramowitz 2008)"         = "grey75",
  "M7 (Erikson & Wlezien 2008)" = "grey82",
  "M8 (Hibbs 2000)"             = "grey88",
  "M9 (Campbell 2008)"          = "grey92"
)

log_section("2. Weight bar chart")

weights_est <- weights_tbl %>%
  mutate(model = us_model_pretty(model)) %>%
  pivot_longer(
    cols = c(stacking, pseudobma, pseudobma_bb, waic, wisdom_of_crowds),
    names_to = "method", values_to = "weight"
  ) %>%
  mutate(
    method = recode(method,
                    pseudobma = "Pseudo-BMA",
                    pseudobma_bb = "Pseudo-BMA+",
                    waic = "WAIC",
                    stacking = "Stacking",
                    wisdom_of_crowds = "Wisdom of crowds"
    ),
    method = factor(method, levels = c(
      "Stacking", "Wisdom of crowds", "Pseudo-BMA", "Pseudo-BMA+", "WAIC"
    )),
    model = factor(model, levels = us_fig_model_levels)
  )

fmt_weight_label <- function(w) {
  dplyr::case_when(
    w == 0    ~ "0%",
    w < 0.001 ~ "<0.1%",
    w < 0.01  ~ paste0(formatC(100 * w, format = "f", digits = 1), "%"),
    TRUE      ~ paste0(formatC(100 * w, format = "f", digits = 0), "%")
  )
}

p_w_data <- weights_est %>%
  mutate(weight_lbl = fmt_weight_label(weight))

p_w <- ggplot(p_w_data, aes(x = model, y = weight)) +
  geom_col(width = 0.65, fill = "grey45") +
  geom_text(
    aes(label = weight_lbl),
    vjust = -0.85,
    size = 3.1,
    colour = "grey20"
  ) +
  facet_wrap(~method, ncol = 2) +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    x = NULL,
    y = "Weight"
  ) +
  theme_pub() +
  theme(
    strip.background = element_blank(),
    strip.text = element_text(face = "bold"),
    panel.grid.major = element_line(color = "grey75", linewidth = 0.4),
    axis.text.x = element_text(angle = 38, hjust = 1, size = rel(0.85)),
    legend.position = "bottom"
  )

ggsave(file.path(fig_dir, "fig_usapp_weights.pdf"), p_w, width = 12, height = 5.2 * 1.4)

# Stacked bars: weights are compositional (sum to 1 per scheme), so a single
# stacked bar per method shows the full ensemble allocation on the simplex.
# Better than grouped bars across facets for comparing schemes at a glance.
log_section("2b. Weight composition plot (stacked)")

weights_stack_lbl <- weights_est %>%
  dplyr::mutate(
    model_tag = paste0("M", as.integer(readr::parse_number(as.character(model)))),
    stack_lbl = paste0(model_tag, " ", scales::percent(weight, accuracy = 1)),
    label_colour = dplyr::if_else(weight >= 0.15, "white", "grey15")
  ) %>%
  dplyr::filter(weight >= 0.03)

p_w_stack <- ggplot(weights_est, aes(x = method, y = weight, fill = model)) +
  geom_col(position = "stack", width = 0.62, color = "white", linewidth = 0.35) +
  geom_text(
    data = weights_stack_lbl,
    aes(label = stack_lbl, colour = label_colour),
    position = position_stack(vjust = 0.5),
    size = 3.1,
    fontface = "bold",
    show.legend = FALSE
  ) +
  scale_colour_identity(guide = "none") +
  scale_y_continuous(
    labels = scales::percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_fill_manual(values = us_model_fill_est, name = NULL) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(
    x = NULL,
    y = "Ensemble weight"
  ) +
  theme_pub() +
  theme(
    legend.position = "bottom",
    legend.key.height = unit(0.4, "cm"),
    legend.key.width = unit(0.55, "cm"),
    legend.text = element_text(size = rel(0.78)),
    legend.box.spacing = unit(0.4, "cm"),
    axis.text.x = element_text(face = "bold"),
    plot.margin = margin(5.5, 12, 12, 12)
  )

ggsave(
  file.path(fig_dir, "fig_usapp_weights_stacked.pdf"),
  p_w_stack,
  width = 10,
  height = 5.4
)

log_section("3. RMSE vs elpd-lfo scatter")

save_us_performance_plot(
  results_tbl = results_tbl,
  fig_path    = file.path(fig_dir, "fig_usapp_performance.pdf"),
  subtitle    = paste0("Training window L_min = ", L_min)
)
message("Wrote: ", file.path(fig_dir, "fig_usapp_performance.pdf"))

log_section("4. Per-year elpd by model")

lpd_rng <- range(lpd_long$lpd, na.rm = TRUE)

lpd_plot <- lpd_long %>%
  dplyr::select(year, model, lpd) %>%
  mutate(model = factor(us_model_pretty(model), levels = us_fig_model_levels))

p_lpd <- ggplot(lpd_plot, aes(x = year, y = lpd)) +
  geom_line(linewidth = 0.85, na.rm = TRUE) +
  geom_point(size = 1.35, na.rm = TRUE) +
  facet_wrap(~model, nrow = 3, ncol = 3, scales = "fixed") +
  scale_x_continuous(breaks = sort(unique(lpd_long$year))) +
  scale_y_continuous(limits = lpd_rng, expand = ggplot2::expansion(mult = 0.06)) +
  labs(
    x = "Election year",
    y = "log predictive density"
  ) +
  theme_pub() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(0.8)))

ggsave(file.path(fig_dir, "fig_usapp_lpd.pdf"), p_lpd, width = 12, height = 9)

# =============================================================================
# 5. Data availability heatmap (all nine stacked models + observed DV)
# =============================================================================
# Grey = complete covariate set for that model in that presidential year;
# black = missing. Matches the complete-case gates used in 02_estimation.R.

cov_avail_est <- cov %>%
  transmute(
    year,
    `Observed incumbent-party two-party vote` = !is.na(algara_dep_incumbent_party_twoparty_vote),
    `M1 (Algara et al. 2025)` = !is.na(algara_incumbent_party_generic_ballot) &
      !is.na(algara_bootstrapped_pres_approval),
    `M2 (Lockerbie 2001)` = !is.na(lockerbie_indep_expectation_economic_NYWorseJ) &
      !is.na(lockerbie_indep_log_time_party_in_power_presidency),
    `M3 (Tien & Lewis-Beck 2025)` = !is.na(tien_indep_julypop) & !is.na(tien_indep_gnpchan),
    `M4 (Saeki 2025)` = !is.na(saeki_indep_approval) &
      !is.na(saeki_indep_gdp_truncated) &
      !is.na(saeki_indep_partisan_shift),
    `M5 (Fair 2022)` = !is.na(fair_G) & !is.na(fair_P) & !is.na(fair_Z) &
      !is.na(fair_I) & !is.na(fair_DPER) & !is.na(fair_DUR) & !is.na(fair_WAR),
    `M6 (Abramowitz 2008)` = !is.na(abramowitz_juneapp) &
      !is.na(abramowitz_q2gdp) & !is.na(abramowitz_term),
    `M7 (Erikson & Wlezien 2008)` = !is.na(erikson_wlezien_poll) &
      !is.na(erikson_wlezien_lei),
    `M8 (Hibbs 2000)` = !is.na(hibbs_popw16p) & !is.na(hibbs_fatalities_thousands),
    `M9 (Campbell 2008)` = !is.na(campbell_trialheat) & !is.na(campbell_q2gdp)
  ) %>%
  pivot_longer(-year, names_to = "component", values_to = "complete") %>%
  mutate(
    component = factor(component, levels = cov_component_levels),
    status = dplyr::if_else(!complete, "Missing", "Complete")
  ) %>%
  dplyr::select(year, component, status)

cov_plot <- cov_avail_est

p_miss <- ggplot(cov_plot, aes(x = year, y = fct_rev(component), fill = status)) +
  geom_tile(color = "white", linewidth = 0.2) +
  scale_fill_manual(
    values = c(
      "Complete" = "gray85",
      "Missing" = "black"
    ),
    name = NULL
  ) +
  labs(
    title = "Data availability for incumbent-party presidential vote models",
    subtitle = "Grey = complete covariate set; black = missing.",
    x = "Election year",
    y = NULL
  ) +
  theme_pub() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(file.path(fig_dir, "fig_usapp_coverage.pdf"), p_miss, width = 10, height = 5.2)

message("Wrote figures to: ", fig_dir)
message("Wrote tables to:  ", tab_dir)
