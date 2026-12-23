#!/usr/bin/env Rscript
#
# Germany pipeline step 3 — join DLM latents + structural covariates, ALR / lr_*.
#
# Run from app_germany/:
#   Rscript 03_prepare_model_data.R
#
# Inputs:
#   output/dlm_est/res_dlm_elec_*.rds
#   input/data/pre_train_data_25.rds
#
# Output:
#   output/data/model_data.rds  — one row per party × election for Dirichlet LFO
#
# Lead grid (must match 04_estimation.R):
#   seq(2, 163, by = 7) plus 82 and 165  → 26 forecast horizons (days before election).
# DLM stores days_prior_to_elec ∈ [0,365]; lead = 365 - days_prior_to_elec.
#

source("setup.R")

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 03 Prepare Model Data", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

log_section("Loading DLM results")
rds_files <- list.files("output/dlm_est/",
                         pattern = "res_dlm_elec_\\d{4}\\.rds",
                         full.names = TRUE)
message(sprintf("  Found %d DLM result files", length(rds_files)))

dlm_res <- lapply(rds_files, readRDS) %>%
  bind_rows()

log_section("Loading structural data")
dat <- read_rds("input/data/pre_train_data_25.rds") %>%
  rename(election_id = election)
rownames(dat) <- NULL

# election_id 2:21 ↔ calendar years (same mapping as 01_prepare_data.R).
elect_id <- data.frame(
  election_id = 2:21,
  election    = c("1953", "1957", "1961", "1965", "1969", "1972",
                  "1976", "1980", "1983", "1987", "1990", "1994",
                  "1998", "2002", "2005", "2009", "2013", "2017",
                  "2021", "2025")
)
dat <- left_join(dat, elect_id, by = "election_id")

# Official 2025 Zweitstimme shares (%). pre_train file may lack final totals.
dat <- dat %>%
  mutate(voteshare = case_when(
    party == "afd" & election == "2025" ~ 20.80,
    party == "bsw" & election == "2025" ~  4.97,
    party == "cdu" & election == "2025" ~ 28.52,
    party == "fdp" & election == "2025" ~  4.33,
    party == "gru" & election == "2025" ~ 11.61,
    party == "lin" & election == "2025" ~  8.77,
    party == "oth" & election == "2025" ~  4.59,
    party == "spd" & election == "2025" ~ 16.41,
    TRUE ~ voteshare
  ))

log_section("Processing DLM results — mt_* and alr_mt_* transforms")

# Softplus-style floor before log ratios (avoids -Inf for tiny shares).
log_ratio <- function(x) log(pmax(x, 0.02) / (1 - pmax(x, 0.02)))

desired_leads <- c(seq(2, 163, by = 7), 82, 165)

dlm_res_mod <- dlm_res %>%
  mutate(lead = 365 - days_prior_to_elec, election = as.character(election))

dlm_long <- dlm_res_mod %>%
  filter(lead %in% desired_leads) %>%
  dplyr::select(party, election, lead, value)

# DLM does not estimate "oth"; residual = 1 - sum(named parties) so shares sum to 1.
residuals <- dlm_long %>%
  filter(party != "oth") %>%
  group_by(election, lead) %>%
  summarise(other_value = 1 - sum(value, na.rm = TRUE), .groups = "drop") %>%
  mutate(party = "oth") %>%
  rename(value = other_value)

dlm_combined <- bind_rows(dlm_long, residuals)

dlm_wide <- dlm_combined %>%
  pivot_wider(names_from = lead, values_from = value, names_prefix = "mt_") %>%
  arrange(election)

# ALR (additive log-ratio) with "oth" as baseline → predictors lr_mt_* / alr_mt_*.
dlm_long2 <- dlm_wide %>%
  pivot_longer(cols = starts_with("mt_"), names_to = "varname", values_to = "value") %>%
  group_by(election, varname) %>%
  mutate(
    value          = pmax(value, 0.01),
    baseline_value = value[party == "oth"],
    alr_value      = log(value / baseline_value)
  ) %>%
  select(-baseline_value, -value) %>%
  ungroup()

dlm_wide_alr <- dlm_long2 %>%
  pivot_wider(names_from = varname, values_from = alr_value, names_prefix = "alr_")

# ALR for structural vote / lag / long-run polls (still on % scale here).
dat_alr <- dat %>%
  select(election, party, voteshare, voteshare_l1, polls_200_230) %>%
  group_by(election) %>%
  mutate(
    voteshare          = pmax(voteshare, 2),
    alr_voteshare      = log(voteshare / voteshare[party == "oth"]),
    voteshare_l1       = pmax(voteshare_l1, 2),
    alr_voteshare_l1   = log(voteshare_l1 / voteshare_l1[party == "oth"]),
    polls_200_230      = pmax(polls_200_230, 2),
    alr_polls_200_230  = log(polls_200_230 / polls_200_230[party == "oth"])
  ) %>%
  select(election, party, starts_with("alr_")) %>%
  ungroup()

log_section("Combining and saving")
dat_cbn <- left_join(dat, dat_alr, by = c("election", "party")) %>%
  left_join(dlm_wide,     by = c("election", "party")) %>%
  left_join(dlm_wide_alr, by = c("election", "party")) %>%
  group_by(election) %>%
  mutate(
    # BSW is new in 2025; give lin/bsw a shared lag of Die Linke's 2021 share (4.87%).
    # Must compare election as character year (not election_id).
    voteshare_l1 = case_when(
      election == "2025" & party %in% c("lin", "bsw") ~ 4.87,
      TRUE ~ voteshare_l1
    ),
    voteshare        = voteshare / 100,
    voteshare_l1     = voteshare_l1 / 100,
    polls_200_230    = polls_200_230 / 100,
    lr_voteshare     = log_ratio(voteshare),
    lr_voteshare_l1  = log_ratio(voteshare_l1),
    lr_polls_200_230 = log_ratio(polls_200_230)
  ) %>%
  mutate(across(starts_with("mt_"), ~ log_ratio(.x), .names = "lr_{.col}")) %>%
  arrange(election_id, election) %>%
  group_by(election_id, election) %>%
  mutate(Ke = n()) %>%   # parties in this election (Dirichlet dimension)
  ungroup() %>%
  relocate(election_id, election, Ke, party)

saveRDS(dat_cbn, "output/data/model_data.rds")
message(sprintf("  Wrote: output/data/model_data.rds  (%d rows, %d elections, %d leads)",
                nrow(dat_cbn), length(unique(dat_cbn$election)), length(desired_leads)))

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
