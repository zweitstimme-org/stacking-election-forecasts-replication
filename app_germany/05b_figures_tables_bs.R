#!/usr/bin/env Rscript
#
# Germany step 5b — figures and LaTeX tables for Bayesian stacking (BS) under
# the expanding-window (main) and pooled (in-sample) designs. Fast.
# Needs 04c_weights_designs.R outputs (and the LFO draws RDS for coverage).
#
# Run from app_germany/:  Rscript 05b_figures_tables_bs.R
# (also sourced at the end of 05_figures_tables.R)
#
# Figures (output/figures/):
#   fig_de_poll_weights_bs_expanding.pdf            main: BS poll weight by lead
#   fig_de_poll_weights_stacking_expanding.pdf      SM: plain stacking
#   fig_de_poll_weights_bs_expanding_appendix.pdf   SM: all schemes, both designs
#   fig_de_performance_bs_expanding.pdf             RMSE vs elpd path by lead
#   fig_de_error_correlation.pdf                    A3 diagnostic (SM)
# Tables (output/tables/):
#   de_results_bs_expanding.tex          averaged over leads, expanding + pooled panels (L=10)
#   de_results_bs_expanding_L8.tex / _L12.tex
#   de_results_bs_expanding_by_L.tex     expanding panel for L = 8/10/12 (SM)
#   de_performance_key_leads_bs_expanding.tex
#   de_forecast_ci_coverage_bs_expanding.tex
#   de_bs_alpha_sensitivity.tex          alpha sweep (SM)
#   de_error_correlation.tex             A3 diagnostic (SM)

if (!exists("log_sum_exp", mode = "function")) source("setup.R")

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
})

if (!exists("DE_METHOD_LABELS")) source("R/de_expanding_weights.R")

mdl_dir <- "output/mdl_est"
fig_dir <- "output/figures"
tab_dir <- "output/tables"
for (d in c(fig_dir, tab_dir)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

req <- file.path(mdl_dir, c("de_bs_designs_by_lead.csv", "de_bs_designs_weights.csv",
                            "de_bs_designs_averaged.csv"))
if (!all(file.exists(req))) stop("Run 04c_weights_designs.R first.", call. = FALSE)

key_leads <- c(165L, 82L, 2L)
fmt2 <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 2))
# Plain stacking is reported to one decimal: its objective is flat with few
# calibration elections, so further digits are not meaningful.
fmt_m <- function(x, m) ifelse(is.na(x), "", formatC(x, format = "f",
                                                     digits = if (identical(m, "stacking")) 1 else 2))
STK_NOTE <- "Plain stacking to one decimal: its objective is flat with few elections."
n_leads_all <- NA_integer_   # set from the averaged table below
fmt_w <- function(x) formatC(x, format = "f", digits = 2)

theme_pub <- function(base_size = 14) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "grey80", linewidth = 0.3),
      axis.line = element_line(color = "black", linewidth = 0.5),
      axis.ticks = element_line(color = "black"),
      text = element_text(color = "black"),
      legend.key = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
}

rd_csv <- function(base, tag = "") read_csv(file.path(mdl_dir, paste0(base, tag, ".csv")),
                                            show_col_types = FALSE)
by_lead  <- rd_csv("de_bs_designs_by_lead")
weights  <- rd_csv("de_bs_designs_weights")
averaged <- rd_csv("de_bs_designs_averaged")
n_leads_all <- max(averaged$n_leads)
scores   <- rd_csv("de_bs_designs_scores")
eval_years <- sort(unique(scores$year))
yr_range <- sprintf("%d--%d", min(eval_years), max(eval_years))

# ============================================================
# 1. Poll-weight figures
# ============================================================
log_section("BS 1. Poll weight figures")

weight_fig <- function(meth, ylab, path) {
  w <- weights %>% filter(method == meth)
  w_exp <- w %>% filter(design == "expanding")
  w_mean <- w_exp %>% group_by(lead) %>% summarise(w_poll = mean(w_poll), .groups = "drop")
  w_pool <- w %>% filter(design == "pooled") %>% distinct(lead, w_poll)
  p <- ggplot() +
    geom_hline(yintercept = 0.5, color = "grey60", linetype = "dashed", linewidth = 0.4) +
    geom_line(data = w_exp, aes(lead, w_poll, group = year), color = "grey75",
              linewidth = 0.4) +
    geom_line(data = w_pool, aes(lead, w_poll), color = "grey45", linetype = "22",
              linewidth = 0.7) +
    geom_line(data = w_mean, aes(lead, w_poll), color = "black", linewidth = 1) +
    geom_point(data = w_mean, aes(lead, w_poll), color = "black", size = 1.6) +
    scale_x_reverse(name = "Days before election", breaks = c(165, 120, 80, 40, 2)) +
    scale_y_continuous(name = ylab, limits = c(0, 1),
                       labels = scales::percent_format(accuracy = 1)) +
    theme_pub()
  ggsave(path, p, width = 7, height = 4)
  message("Wrote: ", path)
}
weight_fig("bayes_stacking", "Bayesian stacking weight on poll model",
           file.path(fig_dir, "fig_de_poll_weights_bs_expanding.pdf"))
weight_fig("stacking", "Stacking weight on poll model",
           file.path(fig_dir, "fig_de_poll_weights_stacking_expanding.pdf"))

app_methods <- c("bayes_stacking", "stacking", "wisdom_of_crowds", "pseudobma",
                 "pseudobma_bb", "best_so_far")
w_app <- weights %>%
  filter(method %in% app_methods) %>%
  group_by(design, method, lead) %>%
  summarise(w_poll = mean(w_poll), .groups = "drop") %>%
  mutate(method = factor(DE_METHOD_LABELS[method], levels = DE_METHOD_LABELS[app_methods]),
         design = factor(design, levels = c("expanding", "pooled"),
                         labels = c("Expanding window (mean over elections)", "Pooled (fit on the scored elections)")))
p_app <- ggplot(w_app, aes(lead, w_poll, linetype = design)) +
  geom_hline(yintercept = 0.5, color = "grey60", linetype = "dashed", linewidth = 0.4) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~method, ncol = 3) +
  scale_linetype_manual(values = c("solid", "22"), name = NULL) +
  scale_x_reverse(name = "Days before election", breaks = c(165, 120, 80, 40, 2)) +
  scale_y_continuous(name = "Weight on poll model", limits = c(0, 1),
                     labels = scales::percent_format(accuracy = 1)) +
  theme_pub(12) +
  theme(strip.text = element_text(face = "bold"), legend.position = "bottom")
ggsave(file.path(fig_dir, "fig_de_poll_weights_bs_expanding_appendix.pdf"), p_app,
       width = 9, height = 6)
message("Wrote: ", file.path(fig_dir, "fig_de_poll_weights_bs_expanding_appendix.pdf"))

# ============================================================
# 2. Averaged results tables (expanding + pooled panels)
# ============================================================
log_section("BS 2. Averaged tables")

tab_methods <- c("bayes_stacking", "stacking", "wisdom_of_crowds", "pseudobma",
                 "pseudobma_bb", "equal", "best_so_far", "poll", "fundamental")

avg_rows <- function(av, design_) {
  a <- av %>% filter(design == design_, method %in% tab_methods) %>%
    mutate(method = factor(method, levels = tab_methods)) %>% arrange(method)
  comb <- !a$method %in% c("poll", "fundamental")
  best_e <- max(a$elpd[comb]); best_r <- min(a$rmse[comb])
  vapply(seq_len(nrow(a)), function(i) {
    r <- a[i, ]
    mm <- as.character(r$method)
    e <- fmt_m(r$elpd, mm); m <- fmt_m(r$rmse, mm)
    lab <- DE_METHOD_LABELS[[as.character(r$method)]]
    if (r$method == "bayes_stacking") lab <- paste0(lab, " ($\\alpha = 1$)")
    b <- if (comb[i]) sprintf("%d / %d", r$n_beats_poll_elpd, r$n_leads) else "--"
    br <- if (comb[i]) sprintf("%d / %d", r$n_beats_poll_rmse, r$n_leads) else "--"
    paste(lab, e, m, b, br, sep = " & ") |> paste0(" \\\\")
  }, character(1))
}

write_avg_tex <- function(av, path, years) {
  lines <- c(
    "\\begin{tabular}{lrrcc}",
    "\\hline",
    " & & & \\multicolumn{2}{c}{Beats poll model (leads)} \\\\",
    "Model & elpd-LFO & RMSE (ppt) & elpd-LFO & RMSE \\\\",
    "\\hline",
    "\\multicolumn{5}{l}{\\emph{Expanding window (weights out of sample)}} \\\\",
    avg_rows(av, "expanding"),
    "\\hline",
    "\\multicolumn{5}{l}{\\emph{Pooled (weights fit on the scored elections, in sample)}} \\\\",
    sub("^Best model so far", "Best model in hindsight", avg_rows(av, "pooled")[1:7]),
    "\\hline",
    sprintf("\\multicolumn{5}{l}{\\footnotesize Averaged over %d leads; scored elections %s. RMSE pooled over parties} \\\\",
            max(av$n_leads), years),
    "\\multicolumn{5}{l}{\\footnotesize and elections within a lead.} \\\\",
    sprintf("\\multicolumn{5}{l}{\\footnotesize %s} \\\\", STK_NOTE),
    "\\end{tabular}"
  )
  writeLines(lines, path, useBytes = TRUE)
  message("Wrote: ", path)
}
write_avg_tex(averaged, file.path(tab_dir, "de_results_bs_expanding.tex"), yr_range)

av_by_L <- list(`10` = averaged)
for (tag in c("_L8", "_L12")) {
  f <- file.path(mdl_dir, paste0("de_bs_designs_averaged", tag, ".csv"))
  if (!file.exists(f)) next
  av <- read_csv(f, show_col_types = FALSE)
  sc <- rd_csv("de_bs_designs_scores", tag)
  yrs <- sprintf("%d--%d", min(sc$year), max(sc$year))
  write_avg_tex(av, file.path(tab_dir, paste0("de_results_bs_expanding", tag, ".tex")), yrs)
  av_by_L[[sub("_L", "", tag)]] <- av
}

# SM: expanding panel for all L side by side.
Ls <- intersect(c("8", "10", "12"), names(av_by_L))
cell <- function(av, m) {
  r <- av %>% filter(design == "expanding", method == m)
  sprintf("%s (%s)", fmt_m(r$elpd, m), fmt_m(r$rmse, m))
}
n_el <- vapply(Ls, function(l) max(av_by_L[[l]]$n_elections), numeric(1))
byL_lines <- c(
  paste0("\\begin{tabular}{l", strrep("r", length(Ls)), "}"),
  "\\hline",
  paste0("Model & ", paste(sprintf("$L = %s$ (%d el.)", Ls, n_el), collapse = " & "), " \\\\"),
  "\\hline",
  vapply(tab_methods, function(m) {
    lab <- DE_METHOD_LABELS[[m]]
    if (m == "bayes_stacking") lab <- paste0(lab, " ($\\alpha = 1$)")
    paste0(lab, " & ", paste(vapply(Ls, function(l) cell(av_by_L[[l]], m), ""),
                             collapse = " & "), " \\\\")
  }, character(1)),
  "\\hline",
  paste0("\\emph{Pooled stacking (in sample)} & ",
         paste(vapply(Ls, function(l) {
           r <- av_by_L[[l]] %>% filter(design == "pooled", method == "stacking")
           sprintf("\\emph{%s (%s)}", fmt_m(r$elpd, "stacking"), fmt_m(r$rmse, "stacking"))
         }, ""), collapse = " & "), " \\\\"),
  "\\hline",
  sprintf("\\multicolumn{%d}{l}{\\footnotesize elpd-LFO (RMSE, ppt), expanding window, averaged over %d leads.} \\\\",
          length(Ls) + 1, n_leads_all),
  sprintf("\\multicolumn{%d}{l}{\\footnotesize %s} \\\\", length(Ls) + 1, STK_NOTE),
  "\\end{tabular}"
)
writeLines(byL_lines, file.path(tab_dir, "de_results_bs_expanding_by_L.tex"), useBytes = TRUE)
message("Wrote: ", file.path(tab_dir, "de_results_bs_expanding_by_L.tex"))

# ============================================================
# 3. Key-leads table (expanding window, L = 10)
# ============================================================
log_section("BS 3. Key leads")
kl_methods <- c("fundamental", "poll", "bayes_stacking", "stacking", "wisdom_of_crowds", "equal")
kl <- by_lead %>% filter(design == "expanding", lead %in% key_leads)
kl_get <- function(l, m, v) kl[[v]][kl$lead == l & kl$method == m]
# Layout: rows = forecasts (components, then combinations), column pairs =
# leads (elpd-LFO, RMSE); best value per column in bold (ties at displayed
# precision); average poll weights in a separate bottom panel. Notes go in the
# manuscript caption.
kl_labels <- c(fundamental = "Fundamentals", poll = "Polls",
               bayes_stacking = "Bayesian stacking", stacking = "Stacking",
               wisdom_of_crowds = "EBMA (wisdom of crowds)", equal = "Equal weights")
kl_leads <- sort(key_leads, decreasing = TRUE)
kl_cell <- function(l, m, v) {
  x <- kl_get(l, m, v)
  all_x <- vapply(kl_methods, function(mm) kl_get(l, mm, v), numeric(1))
  best <- if (v == "elpd") max(all_x) else min(all_x)
  txt <- fmt_m(x, m)
  txt
}
kl_row <- function(m) paste0("\\quad ", kl_labels[[m]], " & ",
  paste(vapply(kl_leads, function(l) paste(kl_cell(l, m, "elpd"), kl_cell(l, m, "rmse"), sep = " & "), ""),
        collapse = " & "), " \\\\")
kl_wrow <- function(m) paste0("\\quad ", kl_labels[[m]], " & ",
  paste(vapply(kl_leads, function(l) sprintf("\\multicolumn{2}{c}{%s}", fmt_w(kl_get(l, m, "w_poll"))), ""),
        collapse = " & "), " \\\\")
nc <- 1 + 2 * length(kl_leads)
kl_tex <- c(
  paste0("\\begin{tabular}{@{}l", strrep(" rr", length(kl_leads)), "@{}}"),
  "\\toprule",
  paste0(" & ", paste(sprintf("\\multicolumn{2}{c}{%d days}", kl_leads), collapse = " & "), " \\\\"),
  paste(sprintf("\\cmidrule(lr){%d-%d}", seq(2, nc, 2), seq(3, nc, 2)), collapse = ""),
  paste0(" & ", paste(rep("elpd-LFO & RMSE", length(kl_leads)), collapse = " & "), " \\\\"),
  "\\midrule",
  sprintf("\\multicolumn{%d}{@{}l}{\\emph{Component forecasts}} \\\\", nc),
  kl_row("fundamental"), kl_row("poll"),
  "\\addlinespace",
  sprintf("\\multicolumn{%d}{@{}l}{\\emph{Combinations}} \\\\", nc),
  kl_row("bayes_stacking"), kl_row("stacking"), kl_row("wisdom_of_crowds"), kl_row("equal"),
  "\\midrule",
  sprintf("\\multicolumn{%d}{@{}l}{\\emph{Average weight on the poll-based model}} \\\\", nc),
  kl_wrow("bayes_stacking"), kl_wrow("stacking"),
  "\\bottomrule",
  "\\end{tabular}"
)
writeLines(kl_tex, file.path(tab_dir, "de_performance_key_leads_bs_expanding.tex"), useBytes = TRUE)
message("Wrote: ", file.path(tab_dir, "de_performance_key_leads_bs_expanding.tex"))
write_csv(kl, file.path(mdl_dir, "de_bs_key_leads.csv"))

# ============================================================
# 4. Performance figure (RMSE vs ELPD path over leads, expanding)
# ============================================================
log_section("BS 4. Performance figure")
pf_methods <- c("poll", "bayes_stacking", "equal")
# Greyscale-safe (PSRM): grey level, linetype and marker shape all differ.
pf_cols <- c("Poll-based" = "grey55", "Bayesian stacking" = "black", "Equal weights" = "grey30")
pf_lty  <- c("Poll-based" = "dotted", "Bayesian stacking" = "solid", "Equal weights" = "dashed")
pf_shp  <- c("Poll-based" = 15, "Bayesian stacking" = 16, "Equal weights" = 17)
pf_df <- by_lead %>% filter(design == "expanding", method %in% c(pf_methods, "fundamental")) %>%
  mutate(model = DE_METHOD_LABELS[method]) %>% arrange(method, desc(lead))
fund_pt <- pf_df %>% filter(method == "fundamental") %>% slice(1)  # identical across leads
lbl <- pf_df %>% filter(method != "fundamental", lead %in% c(165, 2)) %>%
  mutate(label = paste0(model, " (", lead, "d)"))
p_perf <- ggplot(filter(pf_df, method != "fundamental"),
                 aes(-rmse, elpd, color = model, group = model)) +
  geom_path(aes(linetype = model), linewidth = 0.75) +
  geom_point(aes(shape = model), size = 1.9) +
  geom_point(data = fund_pt, aes(-rmse, elpd), inherit.aes = FALSE, shape = 1, size = 4) +
  ggrepel::geom_text_repel(data = bind_rows(lbl, mutate(fund_pt, label = "Fundamental")),
                           aes(label = label), size = 3.3, box.padding = 1,
                           min.segment.length = 0, show.legend = FALSE) +
  scale_color_manual(values = pf_cols, name = NULL) +
  scale_linetype_manual(values = pf_lty, name = NULL) +
  scale_shape_manual(values = pf_shp, name = NULL) +
  guides(colour = guide_legend(override.aes = list(linewidth = 0.75)),
         linetype = guide_legend(override.aes = list(linewidth = 0.75))) +
  labs(x = expression(paste(-RMSE, " (ppt, higher is better)")),
       y = "elpd-LFO (higher is better)") +
  theme_pub(13) + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "fig_de_performance_bs_expanding.pdf"), p_perf, width = 8, height = 6)
message("Wrote: ", file.path(fig_dir, "fig_de_performance_bs_expanding.pdf"))

# ============================================================
# 5. Coverage of 5/6 intervals (expanding window, scored elections)
# ============================================================
log_section("BS 5. Coverage")
pred_fund  <- readRDS(file.path(mdl_dir, "de_pred_fund.rds"))
draws_fund <- readRDS(file.path(mdl_dir, "de_pred_draws_fund.rds"))
draws_poll <- readRDS(file.path(mdl_dir, "de_pred_draws_poll.rds"))
cov_methods <- c("bayes_stacking", "stacking", "equal")
cov_rows <- list()
for (l in key_leads) {
  ln <- paste0("lead_", l)
  for (yr in eval_years) {
    e <- paste0("election_", yr)
    obs <- pred_fund[[e]]
    fd <- draws_fund[[e]][, obs$party, drop = FALSE]
    pd <- draws_poll[[ln]][[e]][, obs$party, drop = FALSE]
    S <- min(nrow(fd), nrow(pd))
    q <- function(M) list(lo = apply(M, 2, quantile, 1 / 12), hi = apply(M, 2, quantile, 11 / 12))
    add <- function(model, M) {
      qq <- q(M)
      cov_rows[[length(cov_rows) + 1L]] <<- tibble(
        lead = l, year = yr, party = obs$party, model = model,
        inside = obs$observed >= qq$lo & obs$observed <= qq$hi)
    }
    add("fundamental", fd); add("poll", pd)
    for (m in cov_methods) {
      w <- weights %>% filter(design == "expanding", method == m, lead == l, year == yr)
      # Density mixture: each draw comes from the poll model with prob w_poll.
      set.seed(5000 + yr + l)
      from_poll <- runif(S) < w$w_poll
      M <- fd[seq_len(S), , drop = FALSE]
      M[from_poll, ] <- pd[seq_len(S), , drop = FALSE][from_poll, ]
      add(m, M)
    }
  }
}
cov_df <- bind_rows(cov_rows)
cov_lead <- cov_df %>% group_by(lead, model) %>% summarise(coverage = mean(inside), .groups = "drop")
cov_all  <- cov_df %>% group_by(model) %>% summarise(coverage = mean(inside), .groups = "drop")
write_csv(bind_rows(cov_lead, mutate(cov_all, lead = NA_integer_)),
          file.path(mdl_dir, "de_bs_coverage_expanding.csv"))
cov_models <- c("fundamental", "poll", "bayes_stacking", "stacking", "equal")
pc <- function(x) paste0(formatC(100 * x, format = "f", digits = 0), "\\%")
cov_tex <- c(
  "\\begin{tabular}{l|ccccc}",
  "\\hline",
  "Lead & Fundamental & Poll-based & Bayesian stacking & Stacking & Equal weights \\\\",
  "\\hline",
  vapply(key_leads, function(l) paste(c(paste0(l, "d"), vapply(cov_models, function(m)
    pc(cov_lead$coverage[cov_lead$lead == l & cov_lead$model == m]), "")), collapse = " & ") |>
      paste0(" \\\\"), ""),
  "\\hline",
  paste(c("Overall", vapply(cov_models, function(m) pc(cov_all$coverage[cov_all$model == m]), "")),
        collapse = " & ") |> paste0(" \\\\"),
  "\\hline",
  "\\multicolumn{6}{l}{\\footnotesize Nominal coverage: 83\\% (5/6 central intervals of the predictive mixture).} \\\\",
  sprintf("\\multicolumn{6}{l}{\\footnotesize Expanding-window weights; Overall pools parties, the %d elections %s} \\\\",
          length(eval_years), yr_range),
  sprintf("\\multicolumn{6}{l}{\\footnotesize and the %d leads shown (%s days).} \\\\",
          length(key_leads), paste(key_leads, collapse = ", ")),
  "\\end{tabular}"
)
writeLines(cov_tex, file.path(tab_dir, "de_forecast_ci_coverage_bs_expanding.tex"), useBytes = TRUE)
message("Wrote: ", file.path(tab_dir, "de_forecast_ci_coverage_bs_expanding.tex"))

# ============================================================
# 6. Alpha sensitivity (SM)
# ============================================================
log_section("BS 6. Alpha sensitivity")
f_alpha <- file.path(mdl_dir, "de_bs_alpha_sweep_averaged.csv")
if (file.exists(f_alpha)) {
  at <- read_csv(f_alpha, show_col_types = FALSE)
  aL <- sort(unique(at$L))
  ref <- function(m, l) {
    av <- if (l == 10) averaged else rd_csv("de_bs_designs_averaged", paste0("_L", l))
    r <- av %>% filter(design == "expanding", method == m)
    sprintf("%s (%s)", fmt_m(r$elpd, m), fmt_m(r$rmse, m))
  }
  arow <- function(a) {
    cells <- vapply(aL, function(l) {
      r <- at %>% filter(L == l, abs(alpha - a) < 1e-12)
      s <- sprintf("%s (%s)", fmt2(r$elpd), fmt2(r$rmse))
      s
    }, "")
    lab <- format(a)
    paste0(lab, " & ", paste(cells, collapse = " & "), " \\\\")
  }
  alpha_tex <- c(
    paste0("\\begin{tabular}{l", strrep("r", length(aL)), "}"),
    "\\hline",
    paste0("$\\alpha$ & ", paste(sprintf("$L = %d$", aL), collapse = " & "), " \\\\"),
    "\\hline",
    paste0("Stacking (mode) & ", paste(vapply(aL, function(l) ref("stacking", l), ""), collapse = " & "), " \\\\"),
    vapply(sort(unique(at$alpha)), arow, ""),
    paste0("Equal weights & ", paste(vapply(aL, function(l) ref("equal", l), ""), collapse = " & "), " \\\\"),
    paste0("Poll-based & ", paste(vapply(aL, function(l) ref("poll", l), ""), collapse = " & "), " \\\\"),
    "\\hline",
    sprintf("\\multicolumn{%d}{l}{\\footnotesize elpd-LFO (RMSE, ppt), expanding window, averaged over %d leads.} \\\\", length(aL) + 1, n_leads_all),
    sprintf("\\multicolumn{%d}{l}{\\footnotesize %s} \\\\", length(aL) + 1, STK_NOTE),
    "\\end{tabular}"
  )
  writeLines(alpha_tex, file.path(tab_dir, "de_bs_alpha_sensitivity.tex"), useBytes = TRUE)
  message("Wrote: ", file.path(tab_dir, "de_bs_alpha_sensitivity.tex"))
}

# ============================================================
# 7. A3: error-correlation diagnostic (fund vs poll), all LFO holdouts
# ============================================================
log_section("BS 7. Error correlation")
pred_poll   <- readRDS(file.path(mdl_dir, "de_pred_poll.rds"))
loglik_fund <- readRDS(file.path(mdl_dir, "de_loglik_fund.rds"))
loglik_poll <- readRDS(file.path(mdl_dir, "de_loglik_poll.rds"))
tb <- de_lpd_tables(loglik_fund, loglik_poll)
corr_rows <- lapply(names(pred_poll), function(ln) {
  el <- tb$elecs
  err <- bind_rows(lapply(el, function(e) {
    pf <- pred_fund[[e]]; pp <- pred_poll[[ln]][[e]]
    pp <- pp[match(pf$party, pp$party), ]
    tibble(year = .elec_year(e), party = pf$party,
           e_f = pf$predicted - pf$observed, e_p = pp$predicted - pf$observed)
  }))
  rm_f <- err %>% group_by(year) %>% summarise(r = sqrt(mean(e_f^2)), .groups = "drop")
  rm_p <- err %>% group_by(year) %>% summarise(r = sqrt(mean(e_p^2)), .groups = "drop")
  big <- err %>% filter(party %in% c("cdu", "spd"))
  tibble(
    lead = .lead_day(ln), n_elections = length(el),
    rho_err_party = cor(err$e_f, err$e_p),
    rho_err_cdu_spd = cor(big$e_f, big$e_p),
    rho_rmse_election = cor(rm_f$r, rm_p$r),
    rho_lpd = cor(tb$lpd_fund[el], tb$lpd_poll[[ln]][el]),
    rmse_fund = sqrt(mean(err$e_f^2)) * 100,
    rmse_poll = sqrt(mean(err$e_p^2)) * 100,
    rmse_equal = sqrt(mean(((err$e_f + err$e_p) / 2)^2)) * 100
  )
})
corr_tbl <- bind_rows(corr_rows) %>% arrange(desc(lead))
write_csv(corr_tbl, file.path(mdl_dir, "de_error_correlation_by_lead.csv"))
ck <- corr_tbl %>% filter(lead %in% key_leads)
corr_tex <- c(
  "\\begin{tabular}{rrrrrrr}",
  "\\hline",
  "Lead & $\\rho$ (errors, party) & $\\rho$ (RMSE, election) & $\\rho$ (lpd) & RMSE Fund. & RMSE Poll & RMSE Eq. \\\\",
  "\\hline",
  vapply(seq_len(nrow(ck)), function(i) with(ck[i, ], paste(
    lead, fmt2(rho_err_party), fmt2(rho_rmse_election), fmt2(rho_lpd),
    fmt2(rmse_fund), fmt2(rmse_poll), fmt2(rmse_equal), sep = " & ") |> paste0(" \\\\")), ""),
  "\\hline",
  sprintf("Mean (%d leads) & %s & %s & %s & %s & %s & %s \\\\", nrow(corr_tbl),
          fmt2(mean(corr_tbl$rho_err_party)), fmt2(mean(corr_tbl$rho_rmse_election)),
          fmt2(mean(corr_tbl$rho_lpd)), fmt2(mean(corr_tbl$rmse_fund)),
          fmt2(mean(corr_tbl$rmse_poll)), fmt2(mean(corr_tbl$rmse_equal))),
  "\\hline",
  sprintf("\\multicolumn{7}{l}{\\footnotesize Correlations across the %d LFO holdouts (%d--%d); party-level errors pooled over elections.} \\\\",
          corr_tbl$n_elections[1], min(.elec_year(tb$elecs)), max(.elec_year(tb$elecs))),
  "\\end{tabular}"
)
writeLines(corr_tex, file.path(tab_dir, "de_error_correlation.tex"), useBytes = TRUE)
message("Wrote: ", file.path(tab_dir, "de_error_correlation.tex"))

corr_long <- corr_tbl %>%
  select(lead, `Party-level errors` = rho_err_party,
         `Election RMSE` = rho_rmse_election, `Election lpd` = rho_lpd) %>%
  pivot_longer(-lead, names_to = "measure", values_to = "rho")
p_corr <- ggplot(corr_long, aes(lead, rho, linetype = measure)) +
  geom_hline(yintercept = 0, color = "grey60", linewidth = 0.4) +
  geom_line(linewidth = 0.8) +
  scale_x_reverse(name = "Days before election", breaks = c(165, 120, 80, 40, 2)) +
  scale_y_continuous(name = "Correlation, fundamentals vs poll model", limits = c(-1, 1)) +
  scale_linetype_manual(values = c("solid", "22", "dotted"), name = NULL) +
  theme_pub(12) + theme(legend.position = "bottom")
ggsave(file.path(fig_dir, "fig_de_error_correlation.pdf"), p_corr, width = 7, height = 4)
message("Wrote: ", file.path(fig_dir, "fig_de_error_correlation.pdf"))
