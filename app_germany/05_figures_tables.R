#!/usr/bin/env Rscript
#
# Germany pipeline step 5 — figures and LaTeX tables.
# Fast; re-run after 04 without touching Stan/brms.
#
# Run from app_germany/:
#   Rscript 05_figures_tables.R
#
# Metric notes (see also R/de_ebma_woc.R):
#   • Combined ELPD uses log-sum-exp mixture of fund/poll LFO lpds with
#     scheme weights (proper density mixture).
#   • Combined RMSE uses a *linear* combination of posterior-mean vote shares
#     (not a Dirichlet mixture) — intentional approximation for the tables.
#   • Weight vectors are global per lead (from 04); applied to all LFO holdouts.
#

source("setup.R")
source("R/de_ebma_woc.R")

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(forcats)
  library(ggrepel)
  library(ggforce)
  library(patchwork)
  library(glue)
  library(scales)
})

options(warn = 1)

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 05 Figures & Tables", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

fig_dir <- "output/figures"
tab_dir <- "output/tables"
if (!dir.exists(fig_dir)) dir.create(fig_dir, recursive = TRUE)
if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

req_core <- c(
  "output/mdl_est/de_weights_by_lead.rds",
  "output/mdl_est/de_loglik_fund.rds",
  "output/mdl_est/de_loglik_poll.rds",
  "output/mdl_est/de_elpd_by_model.csv"
)
missing_core <- req_core[!file.exists(req_core)]
if (length(missing_core) > 0)
  stop("Missing required files (run 04_estimation.R first):\n  ",
       paste(missing_core, collapse = "\n  "))

has_preds <- all(file.exists(c("output/mdl_est/de_pred_fund.rds",
                                "output/mdl_est/de_pred_poll.rds")))
if (!has_preds)
  message("  Note: prediction files not found — RMSE omitted from table.\n",
          "  Rerun 04_estimation.R to generate de_pred_fund.rds / de_pred_poll.rds.")

# ============================================================
# Load outputs
# ============================================================

log_section("Loading outputs")
# Backfill WoC onto weights if an older 04 run lacked it (uses pred RDS only).
if (has_preds) {
  message("Ensuring EBMA wisdom-of-crowds weights (c=0.05) ...")
  ensure_de_woc_weights(mdl_dir = "output/mdl_est", tag = "", const = 0.05, force = FALSE)
}

weights_by_lead <- readRDS("output/mdl_est/de_weights_by_lead.rds")
loglik_fund     <- readRDS("output/mdl_est/de_loglik_fund.rds")
loglik_poll     <- readRDS("output/mdl_est/de_loglik_poll.rds")
elpd_raw        <- read_csv("output/mdl_est/de_elpd_by_model.csv", show_col_types = FALSE)

if (has_preds) {
  pred_fund <- readRDS("output/mdl_est/de_pred_fund.rds")
  pred_poll <- readRDS("output/mdl_est/de_pred_poll.rds")
  has_draws <- all(file.exists(c(
    "output/mdl_est/de_pred_draws_fund.rds",
    "output/mdl_est/de_pred_draws_poll.rds"
  )))
  if (has_draws) {
    draws_fund <- readRDS("output/mdl_est/de_pred_draws_fund.rds")
    draws_poll <- readRDS("output/mdl_est/de_pred_draws_poll.rds")
  } else {
    has_draws <- FALSE
  }
}

# Parsed weight table: one row per lead × schemes
lead_names   <- names(weights_by_lead)
lead_ids     <- as.integer(sub("lead_", "", lead_names))
scheme_names <- c("stacking", "wisdom_of_crowds", "pseudobma", "pseudobma_bb", "waic")
missing_woc  <- any(vapply(weights_by_lead, function(w) is.null(w$wisdom_of_crowds), logical(1)))
if (missing_woc) {
  stop("weights_by_lead missing wisdom_of_crowds; run ensure_de_woc_weights() first.",
       call. = FALSE)
}

weights_df <- data.frame(
  lead_name    = lead_names,
  lead         = lead_ids,
  w_stacking   = sapply(weights_by_lead, function(w) w$stacking[2]),
  w_woc        = sapply(weights_by_lead, function(w) w$wisdom_of_crowds[2]),
  w_pseudobma  = sapply(weights_by_lead, function(w) w$pseudobma[2]),
  w_pbma_bb    = sapply(weights_by_lead, function(w) w$pseudobma_bb[2]),
  w_waic       = sapply(weights_by_lead, function(w) w$waic[2])
)

# ============================================================
# Shared ggplot theme
# ============================================================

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
# 1. Poll model weights by forecast lead
# Main: stacking only. Appendix: all combiner schemes.
# ============================================================

log_section("1. Poll model weights figures")

p_weights_main <- ggplot(weights_df, aes(x = lead, y = w_stacking)) +
  geom_hline(yintercept = 0.5, color = "grey60", linetype = "dashed", linewidth = 0.4) +
  geom_smooth(linewidth = 0.8, se = FALSE, color = "grey30") +
  geom_point(size = 1.5, color = "grey30") +
  scale_x_reverse(
    name   = "Days before election",
    breaks = c(165, 120, 80, 40, 2)
  ) +
  scale_y_continuous(
    name   = "Stacking weight on poll model",
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  theme_pub()

fig_weights_path <- file.path(fig_dir, "fig_de_poll_weights.pdf")
ggsave(fig_weights_path, p_weights_main, width = 7, height = 4)
message("Wrote: ", fig_weights_path)

weights_long <- tidyr::pivot_longer(
  weights_df,
  cols      = c(w_stacking, w_woc, w_pseudobma, w_pbma_bb, w_waic),
  names_to  = "scheme",
  values_to = "w_poll"
) %>%
  mutate(scheme = factor(scheme,
    levels = c("w_stacking", "w_woc", "w_pseudobma", "w_pbma_bb", "w_waic"),
    labels = c("Stacking", "Wisdom of crowds", "Pseudo-BMA", "Pseudo-BMA+", "WAIC")
  ))

p_weights_app <- ggplot(weights_long, aes(x = lead, y = w_poll)) +
  geom_hline(yintercept = 0.5, color = "grey60", linetype = "dashed", linewidth = 0.4) +
  geom_smooth(linewidth = 0.8, se = FALSE, color = "grey30") +
  geom_point(size = 1.5, color = "grey30") +
  facet_wrap(~scheme, ncol = 3) +
  scale_x_reverse(
    name   = "Days before election",
    breaks = c(165, 120, 80, 40, 2)
  ) +
  scale_y_continuous(
    name   = "Weight on poll model",
    limits = c(0, 1),
    labels = scales::percent_format(accuracy = 1)
  ) +
  theme_pub() +
  theme(
    strip.background = element_blank(),
    strip.text       = element_text(face = "bold"),
    legend.position  = "none"
  )

fig_weights_app_path <- file.path(fig_dir, "fig_de_poll_weights_appendix.pdf")
ggsave(fig_weights_app_path, p_weights_app, width = 9, height = 5)
message("Wrote: ", fig_weights_app_path)

# ============================================================
# 2. Performance table (ELPD + RMSE by lead)
# ============================================================

log_section("2. Performance table")

# -- ELPD -------------------------------------------------

elpd_fund <- elpd_raw$elpd[elpd_raw$model == "fundamental"]

elpd_poll_named <- setNames(
  elpd_raw$elpd[elpd_raw$model != "fundamental"],
  sub("lead_", "", elpd_raw$model[elpd_raw$model != "fundamental"])
)
elpd_poll_vec <- elpd_poll_named[as.character(lead_ids)]

# Combined ELPD: mixture log-predictive density for each weight scheme.
# All columns of log_lik() for a single Dirichlet election share the same value;
# take the first column as the election-level log-likelihood draws.
llf_vec <- lapply(loglik_fund, function(m) m[, 1])

elpd_comb_one <- function(ln, scheme) {
  w_f     <- weights_by_lead[[ln]][[scheme]][1]
  w_p     <- weights_by_lead[[ln]][[scheme]][2]
  llp_vec <- lapply(loglik_poll[[ln]], function(m) m[, 1])
  elecs   <- names(llf_vec)
  sum(mapply(function(lf, lp) {
    log_sum_exp(c(log(w_f) + log_mean_exp(lf), log(w_p) + log_mean_exp(lp)))
  }, llf_vec[elecs], llp_vec[elecs]))
}

elpd_comb <- lapply(setNames(scheme_names, scheme_names), function(s)
  vapply(lead_names, function(ln) elpd_comb_one(ln, s), numeric(1))
)

# -- RMSE -------------------------------------------------

if (has_preds) {

  # Overall RMSE for the fundamental model (same for all leads/schemes)
  rmse_fund <- {
    all_df <- bind_rows(pred_fund)
    sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
  }

  # Overall RMSE for the poll model per lead
  rmse_poll_vec <- vapply(lead_names, function(ln) {
    all_df <- bind_rows(lapply(names(pred_fund), function(e) pred_poll[[ln]][[e]]))
    sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
  }, numeric(1))

  # Overall RMSE for the combined model per lead × scheme
  rmse_comb <- lapply(setNames(scheme_names, scheme_names), function(s) {
    vapply(lead_names, function(ln) {
      w_f   <- weights_by_lead[[ln]][[s]][1]
      w_p   <- weights_by_lead[[ln]][[s]][2]
      all_df <- bind_rows(lapply(names(pred_fund), function(e) {
        pf <- pred_fund[[e]]
        pp <- pred_poll[[ln]][[e]]
        data.frame(observed  = pf$observed,
                   predicted = w_f * pf$predicted + w_p * pp$predicted)
      }))
      sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
    }, numeric(1))
  })

}

# -- Assemble data frame ----------------------------------

perf_tbl <- data.frame(
  lead             = lead_ids,
  w_stacking       = weights_df$w_stacking,
  w_woc            = weights_df$w_woc,
  w_pseudobma      = weights_df$w_pseudobma,
  w_pbma_bb        = weights_df$w_pbma_bb,
  w_waic           = weights_df$w_waic,
  elpd_fund        = elpd_fund,
  elpd_poll        = as.numeric(elpd_poll_vec),
  elpd_comb_stacking         = as.numeric(elpd_comb[["stacking"]]),
  elpd_comb_wisdom_of_crowds = as.numeric(elpd_comb[["wisdom_of_crowds"]]),
  elpd_comb_pseudobma        = as.numeric(elpd_comb[["pseudobma"]]),
  elpd_comb_pbma_bb          = as.numeric(elpd_comb[["pseudobma_bb"]]),
  elpd_comb_waic             = as.numeric(elpd_comb[["waic"]]),
  stringsAsFactors = FALSE
)
if (has_preds) {
  perf_tbl$rmse_fund                    <- rmse_fund
  perf_tbl$rmse_poll                    <- as.numeric(rmse_poll_vec)
  perf_tbl$rmse_comb_stacking           <- as.numeric(rmse_comb[["stacking"]])
  perf_tbl$rmse_comb_wisdom_of_crowds   <- as.numeric(rmse_comb[["wisdom_of_crowds"]])
  perf_tbl$rmse_comb_pseudobma          <- as.numeric(rmse_comb[["pseudobma"]])
  perf_tbl$rmse_comb_pbma_bb            <- as.numeric(rmse_comb[["pseudobma_bb"]])
  perf_tbl$rmse_comb_waic               <- as.numeric(rmse_comb[["waic"]])
}

write_csv(perf_tbl, "output/mdl_est/de_performance_by_lead.csv")
message("Wrote: output/mdl_est/de_performance_by_lead.csv")

# -- LaTeX table ------------------------------------------

fmt2 <- function(x) formatC(x, format = "f", digits = 2)
fmt_pct <- function(x) formatC(x * 100, format = "f", digits = 0)

# Scheme label abbreviations for column headers
scheme_labels <- c(
  stacking = "Stk.", wisdom_of_crowds = "WoC",
  pseudobma = "PBMA", pseudobma_bb = "PBMA+", waic = "WAIC"
)

write_perf_lead_tex <- function(tbl, path, stacked = TRUE) {
  tbl <- tbl %>% arrange(desc(lead))

  data_rows_w <- vapply(seq_len(nrow(tbl)), function(i) {
    r <- tbl[i, ]
    paste(
      r$lead,
      fmt_pct(r$w_stacking), fmt_pct(r$w_woc), fmt_pct(r$w_pseudobma),
      fmt_pct(r$w_pbma_bb), fmt_pct(r$w_waic),
      sep = " & "
    ) |> paste0(" \\\\")
  }, character(1))

  data_rows_elpd <- vapply(seq_len(nrow(tbl)), function(i) {
    r <- tbl[i, ]
    paste(
      r$lead,
      fmt2(r$elpd_fund), fmt2(r$elpd_poll),
      fmt2(r$elpd_comb_stacking), fmt2(r$elpd_comb_wisdom_of_crowds),
      fmt2(r$elpd_comb_pseudobma), fmt2(r$elpd_comb_pbma_bb),
      fmt2(r$elpd_comb_waic),
      sep = " & "
    ) |> paste0(" \\\\")
  }, character(1))

  if (stacked) {
    tab_dir_path <- dirname(path)
    base_name    <- tools::file_path_sans_ext(basename(path))

    weights_tex <- c(
      "\\begin{tabular}{r|rrrrr}",
      "\\hline",
      "Lead & Stk. & WoC & PBMA & PBMA+ & WAIC \\\\",
      "\\hline",
      data_rows_w,
      "\\hline",
      "\\end{tabular}"
    )
    writeLines(weights_tex,
               file.path(tab_dir_path, paste0(base_name, "_weights.tex")),
               useBytes = TRUE)

    elpd_tex <- c(
      "\\begin{tabular}{r|rrrrrrr}",
      "\\hline",
      "Lead & Fund. & Poll & Stk. & WoC & PBMA & PBMA+ & WAIC \\\\",
      "\\hline",
      data_rows_elpd,
      "\\hline",
      "\\end{tabular}"
    )
    writeLines(elpd_tex,
               file.path(tab_dir_path, paste0(base_name, "_elpd.tex")),
               useBytes = TRUE)

    if (has_preds) {
      data_rows_rmse <- vapply(seq_len(nrow(tbl)), function(i) {
        r <- tbl[i, ]
        paste(
          r$lead,
          fmt2(r$rmse_fund), fmt2(r$rmse_poll),
          fmt2(r$rmse_comb_stacking), fmt2(r$rmse_comb_wisdom_of_crowds),
          fmt2(r$rmse_comb_pseudobma), fmt2(r$rmse_comb_pbma_bb),
          fmt2(r$rmse_comb_waic),
          sep = " & "
        ) |> paste0(" \\\\")
      }, character(1))
      rmse_tex <- c(
        "\\begin{tabular}{r|rrrrrrr}",
        "\\hline",
        "Lead & Fund. & Poll & Stk. & WoC & PBMA & PBMA+ & WAIC \\\\",
        "\\hline",
        data_rows_rmse,
        "\\hline",
        "\\end{tabular}"
      )
      writeLines(rmse_tex,
                 file.path(tab_dir_path, paste0(base_name, "_rmse.tex")),
                 useBytes = TRUE)
    }
    return(invisible(NULL))
  }

  invisible(NULL)
}

write_perf_key_leads_tex <- function(tbl, path) {
  data_rows <- vapply(seq_len(nrow(tbl)), function(i) {
    r <- tbl[i, ]
    paste(
      r$lead,
      fmt_pct(r$w_stacking),
      fmt2(r$elpd_fund), fmt2(r$elpd_poll), fmt2(r$elpd_comb_stacking),
      fmt2(r$rmse_fund), fmt2(r$rmse_poll), fmt2(r$rmse_comb_stacking),
      sep = " & "
    ) |> paste0(" \\\\")
  }, character(1))

  tex_lines <- c(
    "\\begin{tabular}{r r rrr rrr}",
    "\\hline",
    paste(
      "Lead & $w_{\\mathrm{poll}}$ &",
      "\\multicolumn{3}{c}{ELPD-LFO} &",
      "\\multicolumn{3}{c}{RMSE (ppt)} \\\\"
    ),
    paste(
      "& (Stk., \\%) & Fund. & Poll & Stk. & Fund. & Poll & Stk. \\\\"
    ),
    "\\hline",
    data_rows,
    "\\hline",
    "\\end{tabular}"
  )
  writeLines(tex_lines, path, useBytes = TRUE)
}

# Full-by-lead .tex tables are not used in the paper (key-leads + appendix
# figures cover that material). Keep write_perf_lead_tex() for optional use.

key_leads <- c(165L, 82L, 2L)
perf_tbl_key <- perf_tbl %>%
  filter(lead %in% key_leads) %>%
  arrange(desc(lead))

write_csv(perf_tbl_key, "output/mdl_est/de_performance_key_leads.csv")
message("Wrote: output/mdl_est/de_performance_key_leads.csv")

tex_key_path <- file.path(tab_dir, "de_performance_key_leads.tex")
write_perf_key_leads_tex(perf_tbl_key, tex_key_path)
message("Wrote: ", tex_key_path)

# ============================================================
# 3. Per-election metrics (ELPD + RMSE)
# ============================================================

log_section("3. Per-election metrics")

metric_rows <- list()

add_row <- function(election, lead, model, metric, value) {
  metric_rows[[length(metric_rows) + 1]] <<- data.frame(
    election = election, lead = lead, model = model,
    metric = metric, value = value,
    stringsAsFactors = FALSE
  )
}

elec_names <- names(llf_vec)   # "election_XXXX" — LFO held-out only

# ELPD per election: fundamental
for (e in elec_names) {
  add_row(sub("election_", "", e), NA_integer_, "fundamental",
          "elpd", log_mean_exp(llf_vec[[e]]))
}

# ELPD per election: poll per lead, combined per lead × scheme
for (ln in lead_names) {
  lid     <- as.integer(sub("lead_", "", ln))
  llp_vec <- lapply(loglik_poll[[ln]], function(m) m[, 1])
  for (e in elec_names) {
    lpd_f <- log_mean_exp(llf_vec[[e]])
    lpd_p <- log_mean_exp(llp_vec[[e]])
    add_row(sub("election_", "", e), lid, "poll", "elpd", lpd_p)
    for (s in scheme_names) {
      w_f <- weights_by_lead[[ln]][[s]][1]
      w_p <- weights_by_lead[[ln]][[s]][2]
      lpd_c <- log_sum_exp(c(log(w_f) + lpd_f, log(w_p) + lpd_p))
      add_row(sub("election_", "", e), lid, paste0("combined_", s), "elpd", lpd_c)
    }
  }
}

# RMSE per election (requires prediction files)
if (has_preds) {
  for (e in names(pred_fund)) {
    df <- pred_fund[[e]]
    add_row(sub("election_", "", e), NA_integer_, "fundamental",
            "rmse_ppt", sqrt(mean((df$predicted - df$observed)^2, na.rm = TRUE)) * 100)
  }

  for (ln in lead_names) {
    lid <- as.integer(sub("lead_", "", ln))
    for (e in names(pred_fund)) {
      df <- pred_poll[[ln]][[e]]
      add_row(sub("election_", "", e), lid, "poll",
              "rmse_ppt", sqrt(mean((df$predicted - df$observed)^2, na.rm = TRUE)) * 100)
      for (s in scheme_names) {
        w_f <- weights_by_lead[[ln]][[s]][1]
        w_p <- weights_by_lead[[ln]][[s]][2]
        pf  <- pred_fund[[e]]
        pc  <- w_f * pf$predicted + w_p * df$predicted
        add_row(sub("election_", "", e), lid, paste0("combined_", s),
                "rmse_ppt", sqrt(mean((pc - pf$observed)^2, na.rm = TRUE)) * 100)
      }
    }
  }
}

metrics_by_election <- bind_rows(metric_rows)
write_csv(metrics_by_election, "output/mdl_est/de_metrics_by_election.csv")
message("Wrote: output/mdl_est/de_metrics_by_election.csv")

# ============================================================
# 4. Results summary table (analogous to US results table)
# ============================================================

log_section("4. Results summary table")

# Mean RMSE and mean ELPD-LFO across all leads (summarises performance
# averaged over all forecast horizons).
summary_rows <- list(
  data.frame(name = "Fundamental",  type = "Individual",
             rmse = if (has_preds) perf_tbl$rmse_fund[1]           else NA_real_,
             elpd = perf_tbl$elpd_fund[1]),
  data.frame(name = "Poll",         type = "Individual",
             rmse = if (has_preds) mean(perf_tbl$rmse_poll)        else NA_real_,
             elpd = mean(perf_tbl$elpd_poll)),
  data.frame(name = "Stacking",     type = "Combined",
             rmse = if (has_preds) mean(perf_tbl$rmse_comb_stacking)   else NA_real_,
             elpd = mean(perf_tbl$elpd_comb_stacking)),
  data.frame(name = "Wisdom of crowds", type = "Combined",
             rmse = if (has_preds) mean(perf_tbl$rmse_comb_wisdom_of_crowds) else NA_real_,
             elpd = mean(perf_tbl$elpd_comb_wisdom_of_crowds)),
  data.frame(name = "Pseudo-BMA",   type = "Combined",
             rmse = if (has_preds) mean(perf_tbl$rmse_comb_pseudobma)  else NA_real_,
             elpd = mean(perf_tbl$elpd_comb_pseudobma)),
  data.frame(name = "Pseudo-BMA+",  type = "Combined",
             rmse = if (has_preds) mean(perf_tbl$rmse_comb_pbma_bb)    else NA_real_,
             elpd = mean(perf_tbl$elpd_comb_pbma_bb)),
  data.frame(name = "WAIC",         type = "Combined",
             rmse = if (has_preds) mean(perf_tbl$rmse_comb_waic)       else NA_real_,
             elpd = mean(perf_tbl$elpd_comb_waic))
)
summary_tbl <- bind_rows(summary_rows) %>%
  mutate(
    best_rmse = !is.na(rmse) & rmse == min(rmse, na.rm = TRUE),
    best_elpd = elpd == max(elpd, na.rm = TRUE)
  )

tex_sum <- summary_tbl %>%
  mutate(
    rmse_fmt = ifelse(is.na(rmse), "", formatC(rmse, format = "f", digits = 2)),
    elpd_fmt = formatC(elpd, format = "f", digits = 2),
    rmse_fmt = ifelse(best_rmse, paste0("\\textbf{", rmse_fmt, "}"), rmse_fmt),
    elpd_fmt = ifelse(best_elpd, paste0("\\textbf{", elpd_fmt, "}"), elpd_fmt)
  )

sum_tex_lines <- c(
  "\\begin{tabular}{llrr}",
  "\\hline",
  "Type & Model & RMSE (ppt) & ELPD-LFO \\\\",
  "\\hline",
  vapply(seq_len(nrow(tex_sum)), function(i) {
    glue("{tex_sum$type[i]} & {tex_sum$name[i]} & {tex_sum$rmse_fmt[i]} & {tex_sum$elpd_fmt[i]} \\\\")
  }, character(1)),
  "\\hline",
  "\\multicolumn{4}{l}{\\footnotesize RMSE and ELPD-LFO averaged across all forecast leads.} \\\\",
  "\\end{tabular}"
)

sum_tex_path <- file.path(tab_dir, "de_results_table.tex")
writeLines(sum_tex_lines, sum_tex_path, useBytes = TRUE)
message("Wrote: ", sum_tex_path)

# ============================================================
# 5. Performance figure (analogous to US scatter)
# ============================================================

log_section("5. Performance figure")

perf_font_scale     <- 1.3
perf_base_size      <- 14 * perf_font_scale
perf_path_linewidth <- 0.8 * perf_font_scale
perf_path_linetype  <- "solid"
# ggplot shapes 0–14 are open (stroke only); 15+ are filled.
de_model_shapes <- c(
  "Fundamental"      = 1,
  "Poll-based"       = 0,
  "Stacking"         = 3,
  "Wisdom of crowds" = 2,
  "Pseudo-BMA"       = 5,
  "Pseudo-BMA+"      = 8,
  "WAIC"             = 4
)
de_model_colors <- c(
  "Fundamental"      = "grey30",
  "Poll-based"       = "grey40",
  "Stacking"         = "black",
  "Wisdom of crowds" = "grey25",
  "Pseudo-BMA"       = "grey35",
  "Pseudo-BMA+"      = "grey50",
  "WAIC"             = "grey65"
)
de_model_sizes <- c(
  "Fundamental"      = 3.5,
  "Poll-based"       = 2.0,
  "Stacking"         = 2.5,
  "Wisdom of crowds" = 2.5,
  "Pseudo-BMA"       = 2.5,
  "Pseudo-BMA+"      = 2.5,
  "WAIC"             = 2.5
) * perf_font_scale

if (has_preds) {

  perf_scatter <- bind_rows(
    data.frame(lead = NA_integer_, model = "Fundamental",
               type = "Individual models",
               rmse = perf_tbl$rmse_fund[1], elpd = perf_tbl$elpd_fund[1]),
    data.frame(lead = perf_tbl$lead, model = "Poll-based",
               type = "Individual models",
               rmse = perf_tbl$rmse_poll, elpd = perf_tbl$elpd_poll),
    data.frame(lead = perf_tbl$lead, model = "Stacking",
               type = "Combined models",
               rmse = perf_tbl$rmse_comb_stacking,  elpd = perf_tbl$elpd_comb_stacking),
    data.frame(lead = perf_tbl$lead, model = "Wisdom of crowds",
               type = "Combined models",
               rmse = perf_tbl$rmse_comb_wisdom_of_crowds,
               elpd = perf_tbl$elpd_comb_wisdom_of_crowds),
    data.frame(lead = perf_tbl$lead, model = "Pseudo-BMA",
               type = "Combined models",
               rmse = perf_tbl$rmse_comb_pseudobma, elpd = perf_tbl$elpd_comb_pseudobma),
    data.frame(lead = perf_tbl$lead, model = "Pseudo-BMA+",
               type = "Combined models",
               rmse = perf_tbl$rmse_comb_pbma_bb,   elpd = perf_tbl$elpd_comb_pbma_bb),
    data.frame(lead = perf_tbl$lead, model = "WAIC",
               type = "Combined models",
               rmse = perf_tbl$rmse_comb_waic,      elpd = perf_tbl$elpd_comb_waic)
  ) %>%
    mutate(
      type  = factor(type, levels = c("Individual models", "Combined models")),
      model = fct_inorder(model),
      rmse  = -rmse
    )

  # Label the lead endpoints of path models and the Fundamental point.
  # max(lead) = furthest from election (first point); min(lead) = closest (last point).
  make_path_labels <- function(dat) {
    bind_rows(
      dat %>% filter(is.na(lead)) %>% mutate(label = as.character(model)),
      dat %>% filter(!is.na(lead)) %>%
        group_by(model) %>%
        filter(lead == min(lead) | lead == max(lead)) %>%
        mutate(label = paste0(model, " (", lead, "d)")) %>%
        ungroup()
    )
  }

  # ── Main figure: Fundamental + Poll-based + Stacking ──────────

  dat_main <- filter(perf_scatter, model %in% c("Fundamental", "Poll-based", "Stacking"))
  lbl_main <- make_path_labels(dat_main)
  dat_main_bg <- filter(dat_main, model != "Fundamental")
  dat_main_fg <- filter(dat_main, model == "Fundamental")
  lbl_main_bg <- filter(lbl_main, model != "Fundamental")
  lbl_main_fg <- filter(lbl_main, model == "Fundamental")

  p_perf <- ggplot(dat_main, aes(x = rmse, y = elpd)) +
    geom_path(
      data = filter(dat_main, model %in% c("Poll-based", "Stacking")),
      aes(color = model, group = model),
      linewidth = perf_path_linewidth,
      linetype  = perf_path_linetype
    ) +
    geom_point(
      data = dat_main_bg,
      aes(shape = model, color = model, size = model),
      stroke = 0.9
    ) +
    geom_point(
      data = dat_main_fg,
      aes(shape = model, color = model, size = model),
      stroke = 0.9
    ) +
    scale_shape_manual(values = de_model_shapes, guide = "none") +
    scale_color_manual(values = de_model_colors, guide = "none") +
    scale_size_manual(values = de_model_sizes, guide = "none") +
    geom_text_repel(
      data               = lbl_main_bg,
      aes(label          = label),
      size               = 3.5 * perf_font_scale,
      box.padding        = 2,
      point.padding      = 1.2,
      segment.color      = "grey55",
      min.segment.length = 0,
      max.overlaps       = Inf,
      show.legend        = FALSE
    ) +
    geom_text_repel(
      data               = lbl_main_fg,
      aes(label          = label),
      size               = 3.5 * perf_font_scale,
      box.padding        = 2,
      point.padding      = 1.2,
      segment.color      = "grey55",
      min.segment.length = 0,
      max.overlaps       = Inf,
      show.legend        = FALSE
    ) +
    labs(
      x = expression(paste(-RMSE, " (ppt, higher is better)")),
      y = "ELPD-LFO (higher is better)"
    ) +
    theme_pub(base_size = perf_base_size)

  ggsave(file.path(fig_dir, "fig_de_performance.pdf"), p_perf, width = 8, height = 6)
  message("Wrote: ", file.path(fig_dir, "fig_de_performance.pdf"))

  
  # ── Appendix figure: all four combined methods ─────────────────

  dat_ind  <- filter(perf_scatter, type == "Individual models")
  dat_comb <- filter(perf_scatter, type == "Combined models")
  lbl_app  <- bind_rows(
    make_path_labels(dat_comb),
    filter(dat_ind, is.na(lead)) %>% mutate(label = as.character(model))
  )

  p_perf_app <- ggplot(mapping = aes(x = rmse, y = elpd)) +
    geom_path(
      data = filter(dat_ind, !is.na(lead)),
      linewidth = perf_path_linewidth,
      linetype  = perf_path_linetype,
      color     = de_model_colors["Poll-based"]
    ) +
    geom_path(
      data = dat_comb,
      aes(color = model, group = model),
      linewidth = perf_path_linewidth,
      linetype  = perf_path_linetype
    ) +
    geom_point(
      data = bind_rows(filter(dat_ind, !is.na(lead)), dat_comb),
      aes(shape = model, color = model, size = model),
      stroke = 0.9
    ) +
    geom_point(
      data = filter(dat_ind, is.na(lead)),
      aes(shape = model, color = model, size = model),
      stroke = 0.9
    ) +
    facet_wrap(type ~ model) +
    geom_text_repel(
      data               = lbl_app,
      aes(label          = label),
      size               = 3.5 * perf_font_scale,
      box.padding        = 1.5,
      point.padding      = 1.4,
      segment.color      = "grey55",
      min.segment.length = 0,
      max.overlaps       = Inf,
      show.legend        = FALSE
    ) +
    scale_color_manual(values = de_model_colors, guide = "none") +
    scale_shape_manual(values = de_model_shapes, guide = "none") +
    scale_size_manual(values = de_model_sizes, guide = "none") +
    labs(
      x = expression(paste(-RMSE, " (ppt, higher is better)")),
      y = "ELPD-LFO (higher is better)"
    ) +
    theme_pub(base_size = perf_base_size) +
    theme(legend.position = "none")

  ggsave(file.path(fig_dir, "fig_de_performance_appendix.pdf"), p_perf_app, width = 10, height = 6)
  message("Wrote: ", file.path(fig_dir, "fig_de_performance_appendix.pdf"))

} else {
  message("  Note: prediction files not found — performance figure skipped.")
}

# ============================================================
# 6. LFO coefficient estimates (supplementary)
# ============================================================

log_section("6. Coefficient estimates figure")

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

  p_coef <- ggplot(coef_sum, aes(x = est, y = row_label, colour = model)) +
    geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.35) +
    geom_hline(yintercept = y_sep, colour = "grey80", linewidth = 0.45, linetype = "22") +
    geom_pointrange(
      aes(xmin = lo, xmax = hi),
      linewidth = 0.55,
      size = 0.7
    ) +
    scale_colour_manual(
      values = c("Fundamental" = "grey25", "Poll-based" = "#1b9e77"),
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
# 7. L robustness table (from 04b_L_robustness.R)
# ============================================================

log_section("7. L robustness table")
robust_csv <- "output/mdl_est/de_robustness_L.csv"
robust_tex <- file.path(tab_dir, "de_robustness_L.tex")
if (file.exists(robust_csv)) {
  message("  Found: ", robust_csv)
  if (!file.exists(robust_tex))
    message("  Note: ", robust_tex, " missing — rerun 04b_L_robustness.R for LaTeX.")
} else {
  message("  Note: ", robust_csv, " not found — rerun 04b_L_robustness.R.")
}

# ============================================================
# 8–10. Forecast appendix figures
# ============================================================

if (has_preds) {

  log_section("8. Forecast panel (5 elections x 3 leads x 3 models)")

  nearest_lead <- function(target, available) {
    available[which.min(abs(available - target))]
  }
  available_leads <- as.integer(sub("lead_", "", names(pred_poll)))
  appendix_leads_target <- c(165L, 82L, 2L)
  appendix_leads <- vapply(appendix_leads_target, nearest_lead,
                         integer(1), available = available_leads)
  names(appendix_leads) <- as.character(appendix_leads_target)

  elec_years      <- sort(as.integer(sub("election_", "", names(pred_fund))))
  panel_elections <- tail(elec_years, 5L)

  has_intervals <- all(c("pred_lo", "pred_hi") %in% names(pred_fund[[1]]))

  build_panel_pred <- function(elec_key, lead) {
    ln  <- paste0("lead_", lead)
    pf  <- pred_fund[[elec_key]]
    pp  <- pred_poll[[ln]][[elec_key]]
    w_f <- weights_by_lead[[ln]]$stacking[1]
    w_p <- weights_by_lead[[ln]]$stacking[2]

    stk <- pf %>%
      transmute(party, observed, predicted, pred_lo, pred_hi, model = "Stacking")

    if (has_draws && !is.null(draws_fund[[elec_key]]) &&
        !is.null(draws_poll[[ln]][[elec_key]])) {
      fd <- draws_fund[[elec_key]]
      pd <- draws_poll[[ln]][[elec_key]]
      S  <- min(nrow(fd), nrow(pd))
      comb <- w_f * fd[seq_len(S), , drop = FALSE] +
              w_p * pd[seq_len(S), , drop = FALSE]
      stk$predicted <- vapply(stk$party, function(p) mean(comb[, p]), numeric(1))
      stk$pred_lo   <- vapply(stk$party, function(p) {
        stats::quantile(comb[, p], probs = 1 / 12)
      }, numeric(1))
      stk$pred_hi   <- vapply(stk$party, function(p) {
        stats::quantile(comb[, p], probs = 11 / 12)
      }, numeric(1))
    } else if (has_intervals) {
      idx <- match(pf$party, pp$party)
      stk$predicted <- w_f * pf$predicted + w_p * pp$predicted[idx]
      stk$pred_lo   <- w_f * pf$pred_lo + w_p * pp$pred_lo[idx]
      stk$pred_hi   <- w_f * pf$pred_hi + w_p * pp$pred_hi[idx]
    }

    bind_rows(
      pf %>% transmute(party, observed, predicted, pred_lo, pred_hi,
                       model = "Fundamental"),
      pp %>% transmute(party, observed, predicted, pred_lo, pred_hi,
                       model = "Poll-based"),
      stk
    )
  }

  panel_rows <- list()
  for (yr in panel_elections) {
    ek <- paste0("election_", yr)
    for (lead in appendix_leads) {
      df <- build_panel_pred(ek, lead)
      df$election <- yr
      df$lead     <- lead
      panel_rows[[length(panel_rows) + 1]] <- df
    }
  }

  panel_df <- bind_rows(panel_rows) %>%
    mutate(
      party_label    = de_party_label_factor(party),
      observed_pct   = observed * 100,
      predicted_pct  = predicted * 100,
      pred_lo_pct    = pred_lo * 100,
      pred_hi_pct    = pred_hi * 100,
      election       = factor(election, levels = panel_elections),
      lead           = factor(lead, levels = appendix_leads,
                              labels = paste0(names(appendix_leads), "d")),
      model          = factor(model,
                              levels = c("Fundamental", "Poll-based", "Stacking"))
    )

  obs_bg <- panel_df %>%
    distinct(election, party, party_label, observed_pct)

  dodge_w <- 0.65

  if (has_intervals) {
    panel_df <- panel_df %>%
      mutate(in_interval = observed_pct >= pred_lo_pct & observed_pct <= pred_hi_pct)
    cov_tbl <- panel_df %>%
      group_by(election, lead, model) %>%
      summarise(coverage = mean(in_interval, na.rm = TRUE), .groups = "drop")
    write_csv(cov_tbl, "output/mdl_est/de_forecast_ci_coverage.csv")
    message("Wrote: output/mdl_est/de_forecast_ci_coverage.csv")

    cov_overall <- mean(panel_df$in_interval, na.rm = TRUE)
    message(sprintf("  5/6 interval coverage overall: %.0f%%", 100 * cov_overall))

    cov_by_lead <- panel_df %>%
      group_by(lead, model) %>%
      summarise(coverage = mean(in_interval, na.rm = TRUE), .groups = "drop") %>%
      mutate(
        lead  = as.character(lead),
        model = as.character(model)
      )
    cov_by_model <- panel_df %>%
      group_by(model) %>%
      summarise(coverage = mean(in_interval, na.rm = TRUE), .groups = "drop") %>%
      mutate(model = as.character(model))
    write_csv(cov_by_lead, "output/mdl_est/de_forecast_ci_coverage_by_lead.csv")

    write_coverage_tex <- function(tbl, overall_tbl, path) {
      lead_order  <- c("165d", "82d", "2d")
      model_order <- c("Fundamental", "Poll-based", "Stacking")
      fmt_cov <- function(x) formatC(100 * x, format = "f", digits = 0)

      cell <- function(lead, model) {
        v <- tbl$coverage[tbl$lead == lead & tbl$model == model]
        if (length(v) == 0 || is.na(v)) "—" else paste0(fmt_cov(v), "\\%")
      }

      data_rows <- vapply(lead_order, function(ln) {
        paste(ln, cell(ln, "Fundamental"), cell(ln, "Poll-based"),
              cell(ln, "Stacking"), sep = " & ") |> paste0(" \\\\")
      }, character(1))

      overall_vals <- vapply(model_order, function(m) {
        v <- overall_tbl$coverage[overall_tbl$model == m]
        if (length(v) == 0 || is.na(v)) "—" else paste0(fmt_cov(v), "\\%")
      }, character(1))
      overall_row <- paste(c("Overall", overall_vals), collapse = " & ") |> paste0(" \\\\")

      tex_lines <- c(
        "\\begin{tabular}{l|ccc}",
        "\\hline",
        "Lead & Fundamental & Poll-based & Stacking \\\\",
        "\\hline",
        data_rows,
        "\\hline",
        overall_row,
        "\\hline",
        "\\multicolumn{4}{l}{\\footnotesize Nominal coverage: 83\\% (5/6 central intervals).} \\\\",
        "\\multicolumn{4}{l}{\\footnotesize Pooled over parties in the five appendix elections.} \\\\",
        "\\end{tabular}"
      )
      writeLines(tex_lines, path, useBytes = TRUE)
    }

    cov_tex_path <- file.path(tab_dir, "de_forecast_ci_coverage.tex")
    write_coverage_tex(cov_by_lead, cov_by_model, cov_tex_path)
    message("Wrote: ", cov_tex_path)
  }

  p_panel <- ggplot(panel_df, aes(x = party_label, group = lead)) +
    geom_col(
      data = obs_bg,
      aes(x = party_label, y = observed_pct),
      inherit.aes = FALSE,
      fill = "grey85", width = 0.82
    ) +
    { if (has_intervals) {
      geom_linerange(
        aes(y = predicted_pct, ymin = pred_lo_pct, ymax = pred_hi_pct, color = lead),
        position = position_dodge(width = dodge_w),
        linewidth = 0.55
      )
    } } +
    geom_point(
      aes(y = predicted_pct, color = lead),
      position = position_dodge(width = dodge_w),
      size = 2
    ) +
    { if (has_intervals) {
      geom_point(
        data = panel_df,
        aes(x = party_label, y = observed_pct, group = lead, alpha = !in_interval),
        inherit.aes = FALSE,
        shape = 1,
        color = "#C0392B",
        stroke = 1.1,
        size = 2.6,
        position = position_dodge(width = dodge_w),
        show.legend = FALSE
      )
    } } +
    scale_color_manual(
      values = c("165d" = "grey45", "82d" = "grey60", "2d" = "black"),
      name = "Lead time"
    ) +
    scale_alpha_manual(
      values = c(`TRUE` = 1, `FALSE` = 0),
      guide = "none"
    ) +
    facet_grid(election ~ model, scales = "free_y") +
    scale_x_discrete(drop = TRUE) +
    scale_y_continuous(name = "Vote share (%)", expand = expansion(mult = c(0, 0.06))) +
    labs(
      title = "LFO vote-share forecasts, last five held-out elections",
      subtitle = paste(
        "Grey bars: observed;",
        "points/lines: posterior predictive mean and 5/6 intervals;",
        "lead times (165d, 82d, 2d) dodged at each party;",
        "red rings: observed share outside that lead's interval (dodged with forecast)"
      ),
      x = NULL
    ) +
    theme_pub(base_size = 10) +
    theme(
      axis.text.x  = element_text(angle = 45, hjust = 1, size = rel(0.75)),
      strip.text   = element_text(face = "bold"),
      legend.position = "bottom"
    )

  ggsave(file.path(fig_dir, "fig_de_forecasts_stacking_panel.pdf"),
         p_panel, width = 12, height = 14)
  message("Wrote: ", file.path(fig_dir, "fig_de_forecasts_stacking_panel.pdf"))

} else {
  message("  Note: prediction files not found — forecast appendix figures skipped.")
}

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
