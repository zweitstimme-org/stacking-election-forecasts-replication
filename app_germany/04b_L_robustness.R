#!/usr/bin/env Rscript
#
# Appendix: LFO robustness for training window L ∈ {8, 10, 12}.
# Robustness table reports fund / poll / stacking / equal weights at leads
# ≈ 165, 82, 2 (not WoC / Pseudo-BMA).
#
# Reuses saved LFO fits: L = L_base comes from the main 04_estimation.R outputs
# (untagged RDS), so the SM table matches the main-text numbers exactly; other
# L values reuse their tagged RDS (_L8, _L12) if present. Set DE_REFIT=1 to
# force re-estimation of every L.
#
# Run from app_germany/ after model_data.rds (and ideally 04) exists:
#   Rscript 04b_L_robustness.R
#

source("setup.R")
source("input/model_code/dirichlet_family.R")
source("R/de_lfo_estimation.R")

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 04b L Robustness", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

# ============================================================
# Parameters
# ============================================================

L_base        <- 10L
L_values      <- c(8L, 10L, 12L)
robust_leads  <- c(165L, 82L, 2L)                       # table columns
seed          <- 123
iter          <- 1000
warmup        <- 500
chains        <- 4

desired_leads <- c(seq(2, 163, by = 7), 82, 165)

nearest_lead <- function(target, available) {
  available[which.min(abs(available - target))]
}

# ============================================================
# Load data
# ============================================================

log_section("Loading data")
dat_cbn <- readRDS("output/data/model_data.rds")
elecs   <- sort(unique(dat_cbn$election))
N       <- length(elecs)

L_values <- L_values[L_values >= 1L & L_values < N]
message(sprintf("  L values: %s", paste(L_values, collapse = ", ")))

# ============================================================
# Reuse saved fits where possible
# ============================================================

refit_all <- identical(Sys.getenv("DE_REFIT"), "1")
out_dir   <- "output/mdl_est"

lfo_tag <- function(L) if (L == L_base) "" else paste0("_L", L)

lfo_files <- function(tag) {
  file.path(out_dir, paste0(
    c("de_weights_by_lead", "de_pred_fund", "de_pred_poll",
      "de_loglik_fund", "de_loglik_poll"),
    tag, ".rds"
  ))
}

load_de_lfo <- function(tag) {
  f <- lfo_files(tag)
  list(
    weights_by_lead = readRDS(f[1]),
    pred_fund       = readRDS(f[2]),
    pred_poll       = readRDS(f[3]),
    loglik_fund     = readRDS(f[4]),
    loglik_poll     = readRDS(f[5])
  )
}

L_to_fit <- L_values[refit_all |
  !vapply(L_values, function(L) all(file.exists(lfo_files(lfo_tag(L)))), logical(1))]
message(sprintf("  Reusing saved fits for L: %s",
                paste(setdiff(L_values, L_to_fit), collapse = ", ")))
message(sprintf("  Estimating L: %s",
                if (length(L_to_fit)) paste(L_to_fit, collapse = ", ") else "none"))

# ============================================================
# Compile base models (once, only if anything needs fitting)
# ============================================================

if (length(L_to_fit)) {
  log_section("Compiling base models")
  # Fundamentals: lagged vote + chancellor + long-run polls (200–230 days).
  # Log-link Dirichlet includes intercept: α = exp(α0 + Xβ).
  brm_fund_model <- brm_dirich(
    voteshare | vint(Ke) ~ lr_voteshare_l1 + chancellor_party + lr_polls_200_230,
    stanvars = stanvars,
    data     = dat_cbn,
    iter     = iter, warmup = warmup, chains = chains, seed = seed
  )

  brm_poll_model_list <- vector("list", length(desired_leads))
  for (i in seq_along(desired_leads)) {
    mt_string <- paste("lr_mt", desired_leads[i], sep = "_")
    mdl_form  <- as.formula(paste("voteshare | vint(Ke) ~", mt_string))
    if (i == 1) {
      brm_poll_model_list[[i]] <- brm_dirich(
        mdl_form, stanvars = stanvars, data = dat_cbn,
        iter = iter, warmup = warmup, chains = chains, seed = seed
      )
    } else {
      brm_poll_model_list[[i]] <- update(
        brm_poll_model_list[[1]], newdata = dat_cbn,
        formula. = mdl_form, recompile = FALSE
      )
    }
  }
}

# ============================================================
# LFO for each L
# ============================================================

robust_rows <- list()

# Mixture ELPD / RMSE for fixed weights (w_f, w_p) at one lead.
mix_elpd <- function(llf_vec, llp_vec, w_f, w_p) {
  elec_names <- names(llf_vec)
  sum(mapply(function(lf, lp) {
    log_sum_exp(c(log(w_f) + log_mean_exp(lf), log(w_p) + log_mean_exp(lp)))
  }, llf_vec[elec_names], llp_vec[elec_names]))
}

mix_rmse <- function(pred_fund, pred_poll_ln, w_f, w_p) {
  all_df <- bind_rows(lapply(names(pred_fund), function(e) {
    pf <- pred_fund[[e]]
    pp <- pred_poll_ln[[e]]
    data.frame(
      observed  = pf$observed,
      predicted = w_f * pf$predicted + w_p * pp$predicted
    )
  }))
  sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
}

for (L in L_values) {
  tag <- lfo_tag(L)
  if (L %in% L_to_fit) {
    log_section(sprintf("LFO with L = %d", L))
    res <- run_de_lfo(
      L = L,
      dat_cbn = dat_cbn,
      desired_leads = desired_leads,
      out_dir = out_dir,
      tag = tag,
      brm_fund_model = brm_fund_model,
      brm_poll_model_list = brm_poll_model_list,
      iter = iter,
      warmup = warmup,
      chains = chains,
      seed = seed
    )
  } else {
    log_section(sprintf("Loading saved LFO fits for L = %d (%s)", L,
                        if (nzchar(tag)) tag else "main 04 outputs"))
    res <- load_de_lfo(tag)
  }

  # Summarise ELPD + RMSE at selected leads for stacking
  weights_by_lead <- res$weights_by_lead
  pred_fund       <- res$pred_fund
  pred_poll       <- res$pred_poll
  loglik_fund     <- res$loglik_fund
  loglik_poll     <- res$loglik_poll

  llf_vec <- lapply(loglik_fund, function(m) m[, 1])
  elpd_fund <- elpd_calc(llf_vec)

  for (lead_target in robust_leads) {
    lead <- nearest_lead(lead_target, desired_leads)
    ln <- paste0("lead_", lead)
    if (!ln %in% names(weights_by_lead)) next

    llp_vec <- lapply(loglik_poll[[ln]], function(m) m[, 1])
    elpd_poll <- elpd_calc(llp_vec)

    w_f <- weights_by_lead[[ln]]$stacking[1]
    w_p <- weights_by_lead[[ln]]$stacking[2]
    elpd_stk <- mix_elpd(llf_vec, llp_vec, w_f, w_p)
    elpd_eq  <- mix_elpd(llf_vec, llp_vec, 0.5, 0.5)

    rmse_fund <- {
      all_df <- bind_rows(pred_fund)
      sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
    }
    rmse_poll <- {
      all_df <- bind_rows(lapply(names(pred_fund), function(e) pred_poll[[ln]][[e]]))
      sqrt(mean((all_df$predicted - all_df$observed)^2, na.rm = TRUE)) * 100
    }
    rmse_stk <- mix_rmse(pred_fund, pred_poll[[ln]], w_f, w_p)
    rmse_eq  <- mix_rmse(pred_fund, pred_poll[[ln]], 0.5, 0.5)

    robust_rows[[length(robust_rows) + 1]] <- data.frame(
      L = L, lead_target = lead_target, lead = lead,
      elpd_fund = elpd_fund, elpd_poll = elpd_poll, elpd_stacking = elpd_stk,
      elpd_equal = elpd_eq,
      rmse_fund = rmse_fund, rmse_poll = rmse_poll, rmse_stacking = rmse_stk,
      rmse_equal = rmse_eq,
      w_poll = w_p,
      stringsAsFactors = FALSE
    )
  }
}

robust_tbl <- bind_rows(robust_rows)
write_csv(robust_tbl, file.path(out_dir, "de_robustness_L.csv"))
message("Wrote: ", file.path(out_dir, "de_robustness_L.csv"))

# ============================================================
# LaTeX table (rows: L × lead blocks; cols: weights, ELPD, RMSE)
# ============================================================

log_section("LaTeX robustness table")
tab_dir <- "output/tables"
if (!dir.exists(tab_dir)) dir.create(tab_dir, recursive = TRUE)

fmt2 <- function(x) formatC(x, format = "f", digits = 2)
fmt_pct <- function(x) formatC(x * 100, format = "f", digits = 0)

data_rows <- vapply(seq_len(nrow(robust_tbl)), function(i) {
  r <- robust_tbl[i, ]
  lead_label <- if (r$lead_target == r$lead) as.character(r$lead) else
    paste0(r$lead_target, " (", r$lead, ")")
  paste(
    r$L, lead_label,
    fmt_pct(r$w_poll),
    fmt2(r$elpd_fund), fmt2(r$elpd_poll), fmt2(r$elpd_stacking), fmt2(r$elpd_equal),
    fmt2(r$rmse_fund), fmt2(r$rmse_poll), fmt2(r$rmse_stacking), fmt2(r$rmse_equal),
    sep = " & "
  ) |> paste0(" \\\\")
}, character(1))

tex_lines <- c(
  "\\begin{tabular}{rr | r | rrrr | rrrr}",
  "\\hline",
  paste(
    "\\multicolumn{2}{c|}{} &",
    "\\multicolumn{1}{c|}{$w_{\\mathrm{poll}}$ (\\%)} &",
    "\\multicolumn{4}{c|}{ELPD-LFO} &",
    "\\multicolumn{4}{c}{RMSE (ppt)} \\\\"
  ),
  paste(
    "$L$ & Lead & Stk. & Fund. & Poll & Stk. & Eq. & Fund. & Poll & Stk. & Eq. \\\\"
  ),
  "\\hline",
  data_rows,
  "\\hline",
  paste0(
    "\\multicolumn{11}{l}{\\footnotesize Leave-future-out with $L \\in \\{",
    paste(L_values, collapse = ", "),
    "\\}$; leads 165, 82, 2 days.} \\\\"
  ),
  "\\end{tabular}"
)

tex_path <- file.path(tab_dir, "de_robustness_L.tex")
writeLines(tex_lines, tex_path, useBytes = TRUE)
message("Wrote: ", tex_path)

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
