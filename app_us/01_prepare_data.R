#!/usr/bin/env Rscript
#
# US pipeline step 1 — build the analysis-ready year-level covariate / outcome
# table used by all later steps.
#
# Run from app_us/ (paths use getwd()):
#   Rscript 01_prepare_data.R
#
# Output:
#   input/data/yearly_returns_and_covariates.csv
#
# Design:
#   • Spine = Algara quarterly covariates + observed presidential outcomes,
#     restricted later to presidential years 1940…2024.
#   • Each component model’s predictors (and often its own DV) are left-joined
#     with a model-specific column prefix (lockerbie_*, tien_*, …).
#   • Where a replication file ends before 2024, predictors (and sometimes
#     outcomes) are filled from the published paper / symposium tables so the
#     2024 LFO fold can still be scored.
#   • All stacked models in 02_estimation.R predict the SAME outcome:
#       algara_dep_incumbent_party_twoparty_vote
#

suppressPackageStartupMessages({
  library(readr)
  library(readxl)
  library(haven)
  library(dplyr)
})

options(warn = 1)  # show warnings immediately, not collected at end

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 01 Prepare Data", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

# Lockerbie ships files named *.xlsx that are actually semicolon-delimited text
# with European decimal commas. Parse as text, not via readxl.
parse_lockerbie_forecast_txt <- function(path) {
  df <- read.table(
    file = path,
    sep = ";",
    header = TRUE,
    quote = '"',
    dec = ",",
    check.names = FALSE,
    stringsAsFactors = FALSE,
    na.strings = c("NA", "")
  )

  # read.table() occasionally sanitizes the first column name (e.g. "X...Year").
  names(df)[1] <- "Year"
  df
}

# --- Paths (must run with cwd = app_us/) ---------------------------------------
papers_dir <- file.path(getwd(), "input", "replication_papers")
output_dir <- file.path(getwd(), "input", "data")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

generic_rdata_path <- file.path(papers_dir, "algara", "estimated_quarterly_generic_ballot.Rdata")
approval_rdata_path <- file.path(papers_dir, "algara", "estimated_presidential_approval.Rdata")

pres_outcomes_path <- file.path(papers_dir, "algara", "forecasting_outcome_var_data_collection_pres.xlsx")
senate_outcomes_path <- file.path(papers_dir, "algara", "forecasting_outcome_var_data_collection_senate.xlsx")
house_outcomes_path <- file.path(papers_dir, "algara", "forecasting_outcome_var_data_collection_house.csv")

lockerbie_pforecast_path <- file.path(papers_dir, "lockerbie", "Pforecast.xlsx")

dir.exists(papers_dir) || stop("Could not find replication papers directory at: ", papers_dir)

# =============================================================================
# Algara spine: Q3 even-year snapshot of generic ballot + approval, then outcomes
# =============================================================================
log_section("Loading quarter-level covariates (Algara et al. 2025)")
load(generic_rdata_path) # -> bootstrapped_dyad_ratios
generic_quarterly <- bootstrapped_dyad_ratios %>%
  select(quarter, year, bootstrapped_generic_estimate)

rm(bootstrapped_dyad_ratios)

load(approval_rdata_path) # -> pres_bootstrapped_dyad_ratios
approval_quarterly <- pres_bootstrapped_dyad_ratios %>%
  select(quarter, year, bootstrapped_generic_estimate) %>%
  rename(bootstrapped_pres_approval = bootstrapped_generic_estimate)

rm(pres_bootstrapped_dyad_ratios)

# Map Democratic generic-ballot % onto the *incumbent* party so every model can
# share one incumbent-party vote DV. Year ranges are White House party control.
gb_quarterly <- generic_quarterly %>%
  left_join(approval_quarterly, by = c("quarter", "year")) %>%
  mutate(
    dem_incumbent_party_num = ifelse(
      year %in% c(1938:1952, 1961:1969, 1977:1980, 1993:2000, 2009:2016, 2021:2024),
      1,
      0
    ),
    dem_incumbent_party = factor(
      ifelse(dem_incumbent_party_num == 1, "Democratic", "Republican"),
      levels = c("Republican", "Democratic")
    ),
    incumbent_party_generic_ballot = ifelse(
      dem_incumbent_party_num == 1,
      bootstrapped_generic_estimate,
      100 - bootstrapped_generic_estimate
    )
  ) %>%
  select(quarter, year, dem_incumbent_party, bootstrapped_pres_approval, incumbent_party_generic_ballot)

# Algara stores quarters as year.quarter (e.g. 2020.3 = 2020 Q3). Even years only.
election_quarters <- seq(1938.3, 2024.3, 2)

covariates_by_year <- gb_quarterly %>%
  filter(quarter %in% election_quarters) %>%
  select(
    year,
    algara_dem_incumbent_party = dem_incumbent_party,
    algara_bootstrapped_pres_approval = bootstrapped_pres_approval,
    algara_incumbent_party_generic_ballot = incumbent_party_generic_ballot
  )

log_section("Loading observed outcomes (presidential / senate / house)")
# Senate/House seats are joined here for historical completeness but dropped
# before writing the presidential CSV (final select below).
pres_outcomes <- read_excel(pres_outcomes_path, sheet = "presidential") %>%
  transmute(
    year = as.integer(year),
    algara_dep_dem_votes = dem_votes,
    algara_dep_gop_votes = gop_votes,
    algara_dep_dem_electoral_votes = dem_electoral_votes,
    algara_dep_gop_electoral_votes = gop_electoral_votes
  )

# Inject observed 2024 presidential results (used to fill observed EV/pop outcomes).
# Source: final national popular vote + electoral college results.
# 2024 presidential election (Trump/Vance vs Harris/Walz):
# - Democratic popular votes: 75,017,613
# - Republican popular votes: 77,302,580
# - Democratic electoral votes: 226
# - Republican electoral votes: 312
pres_outcomes <- pres_outcomes %>%
  bind_rows(
    tibble::tibble(
      year = 2024L,
      algara_dep_dem_votes = 75017613,
      algara_dep_gop_votes = 77302580,
      algara_dep_dem_electoral_votes = 226,
      algara_dep_gop_electoral_votes = 312
    )
  ) %>%
  # In case the input file is later updated to include 2024, keep the latest row.
  dplyr::group_by(year) %>%
  dplyr::slice_tail(n = 1) %>%
  dplyr::ungroup()

senate_outcomes <- read_excel(senate_outcomes_path, sheet = "senate") %>%
  transmute(
    year = as.integer(year),
    algara_dep_senate_dem_seats_won = democratic_seats_won,
    algara_dep_senate_gop_seats_won = gop_seats_won
  )

house_outcomes <- read_csv(house_outcomes_path, show_col_types = FALSE) %>%
  rename(year = Year) %>%
  transmute(
    year = as.integer(year),
    algara_dep_house_dem_seats_won = Democratic_seats_won,
    algara_dep_house_gop_seats_won = Republican_seats_won
  )

# Common DV for stacking: incumbent-party share of the two-party popular vote.
returns_yearly <- covariates_by_year %>%
  left_join(pres_outcomes, by = "year") %>%
  left_join(senate_outcomes, by = "year") %>%
  left_join(house_outcomes, by = "year") %>%
  mutate(
    algara_dep_dem_pres_twoparty_vote = ifelse(
      !is.na(algara_dep_dem_votes) & !is.na(algara_dep_gop_votes),
      (algara_dep_dem_votes / (algara_dep_dem_votes + algara_dep_gop_votes)) * 100,
      NA_real_
    ),
    algara_dep_incumbent_party_twoparty_vote = ifelse(
      algara_dem_incumbent_party == "Democratic",
      algara_dep_dem_pres_twoparty_vote,
      100 - algara_dep_dem_pres_twoparty_vote
    ),
    algara_dep_incumbent_party_ev = ifelse(
      algara_dem_incumbent_party == "Democratic",
      algara_dep_dem_electoral_votes,
      algara_dep_gop_electoral_votes
    ),
    algara_dep_incumbent_party_senate = ifelse(
      algara_dem_incumbent_party == "Democratic",
      algara_dep_senate_dem_seats_won,
      algara_dep_senate_gop_seats_won
    ),
    algara_dep_incumbent_party_house = ifelse(
      algara_dem_incumbent_party == "Democratic",
      algara_dep_house_dem_seats_won,
      algara_dep_house_gop_seats_won
    )
  )

# =============================================================================
# Component-model merges (M2–M9). Each block left-joins then plugs 2024 if needed.
# Estimation (02) only needs the predictors listed in models_brms; extra columns
# (e.g. unused Tien covariates) are kept for documentation / coverage checks.
# =============================================================================
log_section("Merging Lockerbie (2001) covariates")
if (file.exists(lockerbie_pforecast_path)) {
  pforecast <- parse_lockerbie_forecast_txt(lockerbie_pforecast_path) %>%
    rename(
      lockerbie_year = Year,
      lockerbie_dep_incumbent_vote_share = Inc,
      lockerbie_indep_expectation_economic_NYWorseJ = NYWorseJ,
      lockerbie_indep_log_time_party_in_power_presidency = LogTWH
    ) %>%
    mutate(lockerbie_year = as.integer(lockerbie_year)) %>%
    filter(!is.na(lockerbie_year)) %>%
    select(
      lockerbie_year,
      lockerbie_dep_incumbent_vote_share,
      lockerbie_indep_expectation_economic_NYWorseJ,
      lockerbie_indep_log_time_party_in_power_presidency
    )

  returns_yearly <- returns_yearly %>%
    left_join(pforecast, by = c("year" = "lockerbie_year")) %>%
    { if ("lockerbie_year" %in% names(.)) select(., -lockerbie_year) else . }
}

# Lockerbie 2024 plug-in predictors from the PS 2024 symposium replication
# (`Hforecast.xlsx` / `forecastEq_edited.R`): July Michigan SCS NYWorseJ = 22;
# Democrats entering year 4 in the White House → LogTWH = log(4).
returns_yearly <- returns_yearly %>%
  mutate(
    lockerbie_indep_expectation_economic_NYWorseJ = ifelse(
      year == 2024 & is.na(lockerbie_indep_expectation_economic_NYWorseJ),
      22,
      lockerbie_indep_expectation_economic_NYWorseJ
    ),
    lockerbie_indep_log_time_party_in_power_presidency = ifelse(
      year == 2024 & is.na(lockerbie_indep_log_time_party_in_power_presidency),
      log(4),
      lockerbie_indep_log_time_party_in_power_presidency
    ),
    lockerbie_dep_incumbent_vote_share = ifelse(
      year == 2024 & is.na(lockerbie_dep_incumbent_vote_share),
      algara_dep_incumbent_party_twoparty_vote,
      lockerbie_dep_incumbent_vote_share
    )
  )

log_section("Merging Tien & Lewis-Beck (2025) covariates")
tien_path <- file.path(papers_dir, "tien", "Pres2024Forecast Tien Lewis-Beck.dta")
if (file.exists(tien_path)) {
  tien_df <- haven::read_dta(tien_path) %>%
    transmute(
      year = as.integer(year),
      tien_dep_pop2pvot = pop2pvot,
      tien_dep_ecvote = ecvote,
      tien_indep_julypop = julypop,
      tien_indep_gnpchan = gnpchan,
      tien_indep_maypop = maypop,
      tien_indep_elecpres = elecpres,
      tien_indep_closeinc = closeinc,
      tien_indep_unemCh = unemCh,
      tien_indep_inflCh = inflCh,
      tien_indep_DPIChan = DPIChan,
      tien_indep_GNPxCovid_01 = GNPxCovid_01,
      tien_indep_ApprovCov_01 = ApprovCov_01,
      tien_indep_GNPElect = GNPElect,
      tien_indep_GNPxCovid_02 = GNPxCovid_02
    )

  returns_yearly <- returns_yearly %>%
    left_join(tien_df, by = "year")
} else {
  message("Tien replication file not found at: ", tien_path)
}

returns_yearly <- returns_yearly %>%
  mutate(
    # Tien’s ecvote variable is a share of the *total* Electoral College vote.
    # In the years where our Tien LFO predictions exist (1968–2020), total EV
    # is constant at 538.
    tien_total_ev_year = ifelse(year >= 1968 & year <= 2020, 538, NA_real_),
    tien_dep_incumbent_ev_count = ifelse(
      !is.na(tien_dep_ecvote) & !is.na(tien_total_ev_year),
      (tien_dep_ecvote / 100) * tien_total_ev_year,
      NA_real_
    ),
    tien_dep_incumbent_ev_count_rounded = ifelse(
      !is.na(tien_dep_incumbent_ev_count),
      round(tien_dep_incumbent_ev_count),
      NA_real_
    )
  )

# Add Tien 2024 plug-in predictor values from the paper (Table 1 / narrative),
# so we can generate a 2024 prediction even though the replication dataset
# itself stops at 2020.
returns_yearly <- returns_yearly %>%
  mutate(
    tien_total_ev_year = ifelse(year == 2024, 538, tien_total_ev_year),
    tien_indep_julypop = ifelse(year == 2024 & is.na(tien_indep_julypop), 36, tien_indep_julypop),
    tien_indep_gnpchan = ifelse(year == 2024 & is.na(tien_indep_gnpchan), 0.48, tien_indep_gnpchan),

    # Inject observed 2024 dependent variables for Tien (incumbent party shares),
    # derived from the injected observed Algara outcomes and the incumbent-party
    # alignment used in `algara_dep_incumbent_party_*`.
    tien_dep_pop2pvot = ifelse(
      year == 2024 & is.na(tien_dep_pop2pvot),
      algara_dep_incumbent_party_twoparty_vote,
      tien_dep_pop2pvot
    ),
    tien_dep_ecvote = ifelse(
      year == 2024 & is.na(tien_dep_ecvote) & !is.na(tien_total_ev_year),
      (algara_dep_incumbent_party_ev / tien_total_ev_year) * 100,
      tien_dep_ecvote
    )
  )

# Recompute derived EV-count columns after filling 2024 dependent values.
returns_yearly <- returns_yearly %>%
  mutate(
    tien_dep_incumbent_ev_count = ifelse(
      year == 2024,
      (tien_dep_ecvote / 100) * tien_total_ev_year,
      tien_dep_incumbent_ev_count
    ),
    tien_dep_incumbent_ev_count_rounded = ifelse(
      year == 2024,
      round((tien_dep_ecvote / 100) * tien_total_ev_year),
      tien_dep_incumbent_ev_count_rounded
    )
  )

log_section("Merging Saeki (2025) covariates")
saeki_path <- file.path(papers_dir, "saeki", "Forecast Equation 2025-2.xlsx")
if (file.exists(saeki_path)) {
  # Sheet5 contains the historical dataset (1948-2020) with approval, GDP (truncated), and
  # the partisan shift variable.
  saeki_raw <- read_excel(saeki_path, sheet = "Sheet5")
  names(saeki_raw) <- make.names(names(saeki_raw), unique = TRUE)

  saeki_df <- saeki_raw %>%
    transmute(
      year = as.integer(ELECTION),
      saeki_dep_total_vote = Total.Vote,
      saeki_dep_ec_vote = EC.Vote,
      saeki_indep_approval = Approval...6,
      saeki_indep_gdp_truncated = GDP.Truncated,
      saeki_indep_partisan_shift = Party.Change
    )

  returns_yearly <- returns_yearly %>%
    left_join(saeki_df, by = "year")
} else {
  message("Saeki replication file not found at: ", saeki_path)
}

# Add Saeki 2024 plug-in predictor values from the paper (Table 1), and fill 2024 observed
# outcomes using the injected observed presidential results for the incumbent party.
# Paper inputs: Approval = 38, GDP (truncated) = 5, Partisan shift = -2.
returns_yearly <- returns_yearly %>%
  mutate(
    saeki_indep_approval = ifelse(year == 2024 & is.na(saeki_indep_approval), 38, saeki_indep_approval),
    saeki_indep_gdp_truncated = ifelse(year == 2024 & is.na(saeki_indep_gdp_truncated), 5, saeki_indep_gdp_truncated),
    saeki_indep_partisan_shift = ifelse(year == 2024 & is.na(saeki_indep_partisan_shift), -2, saeki_indep_partisan_shift),

    # Observed 2024 in-party (incumbent party) outcomes:
    # - total popular vote share: aligned with `algara_dep_incumbent_party_twoparty_vote`
    saeki_dep_total_vote = ifelse(
      year == 2024 & is.na(saeki_dep_total_vote),
      algara_dep_incumbent_party_twoparty_vote,
      saeki_dep_total_vote
    )
  )

log_section("Merging Fair (2022d) covariates")
fair_atbl1_path <- file.path(papers_dir, "fair", "atbl1.txt")
if (file.exists(fair_atbl1_path)) {
  source(file.path(getwd(), "R", "fair_presidential.R"), local = TRUE)
  fair_pres <- read_fair_atbl1_pres(fair_atbl1_path) %>%
    dplyr::select(
      year,
      fair_VP,
      fair_I,
      fair_DPER,
      fair_DUR,
      fair_WAR,
      fair_G,
      fair_P,
      fair_Z
    )
  returns_yearly <- returns_yearly %>%
    dplyr::left_join(fair_pres, by = "year")
} else {
  message("Fair replication file not found at: ", fair_atbl1_path)
}

# Abramowitz covariates: UCSB Gallup + FRED (see replication_papers/abramowitz/README.md).
# Minor discrepancies vs the 2008 paper / EBMA are expected (poll pick, GDP vintage).
log_section("Merging Abramowitz (2008) time-for-change covariates")
source(file.path(getwd(), "R", "abramowitz_time_for_change.R"), local = TRUE)
returns_yearly <- abramowitz_merge_into_returns(returns_yearly, papers_dir)

log_section("Merging Erikson & Wlezien (2008/2020) leading-indicators + polls")
source(file.path(getwd(), "R", "erikson_wlezien_presidential.R"), local = TRUE)
returns_yearly <- erikson_wlezien_merge_into_returns(returns_yearly, papers_dir)

# Erikson & Wlezien 2024 plug-ins (rough public proxies; not authors' Dataverse series).
# Poll: simple average of national Biden vs. Trump trial-heat polls with field periods
# ending before 2024-07-15 (GOP convention), as incumbent-party two-party
# % = 100 * Biden / (Biden + Trump). RCP tracker, 44 polls → 49.08.
# LEI: FRED INDPRO quarterly log-growth, geometrically weighted (delta = 0.8) from
# Q1 2021 through Q1 2024, linearly rescaled to E&W l2Fcumpt8pclei2020 on 1952–2020
# → -0.067 (cf. 2016 = 0.172, 2020 = -0.402).
returns_yearly <- returns_yearly %>%
  mutate(
    erikson_wlezien_poll = ifelse(
      year == 2024 & is.na(erikson_wlezien_poll),
      49.08,
      erikson_wlezien_poll
    ),
    erikson_wlezien_lei = ifelse(
      year == 2024 & is.na(erikson_wlezien_lei),
      -0.067,
      erikson_wlezien_lei
    )
  )

log_section("Merging Hibbs (2000/2008) bread & peace covariates")
source(file.path(getwd(), "R", "hibbs_bread_peace.R"), local = TRUE)
returns_yearly <- hibbs_merge_into_returns(returns_yearly, papers_dir)

log_section("Merging Campbell (2008) trial-heat + economy covariates")
source(file.path(getwd(), "R", "campbell_trial_heat.R"), local = TRUE)
returns_yearly <- campbell_merge_into_returns(returns_yearly, papers_dir)

# Keep presidential years only (drop midterms from the Algara even-year spine)
# and retain columns needed by 02_estimation.R / coverage figures.
presidential_years <- seq(1940, 2024, 4)
returns_yearly <- returns_yearly %>%
  filter(year %in% presidential_years) %>%
  select(
    year,
    # Algara covariates (presidential models)
    algara_dem_incumbent_party,
    algara_bootstrapped_pres_approval,
    algara_incumbent_party_generic_ballot,
    # Algara outcomes (presidential DV)
    algara_dep_dem_votes,
    algara_dep_gop_votes,
    algara_dep_dem_pres_twoparty_vote,
    algara_dep_incumbent_party_twoparty_vote,
    # Lockerbie covariates + outcomes (presidential DV where available)
    lockerbie_dep_incumbent_vote_share,
    lockerbie_indep_expectation_economic_NYWorseJ,
    lockerbie_indep_log_time_party_in_power_presidency,
    # Tien: political economy model
    tien_dep_pop2pvot,
    tien_indep_julypop,
    tien_indep_gnpchan,
    tien_indep_maypop,
    tien_indep_elecpres,
    tien_indep_closeinc,
    tien_indep_unemCh,
    tien_indep_inflCh,
    tien_indep_DPIChan,
    tien_indep_GNPxCovid_01,
    tien_indep_ApprovCov_01,
    tien_indep_GNPElect,
    tien_indep_GNPxCovid_02
    ,
    # Saeki: partisan-bounded economic model (in-party)
    saeki_dep_total_vote,
    saeki_indep_approval,
    saeki_indep_gdp_truncated,
    saeki_indep_partisan_shift,
    # Fair (2022d): incumbent-party OLS fundamentals (spec. Fair 2009)
    fair_VP,
    fair_I,
    fair_G,
    fair_P,
    fair_Z,
    fair_DPER,
    fair_DUR,
    fair_WAR,
    # Abramowitz (2008): time-for-change (UCSB approval + FRED Q2 GDP + TERM)
    abramowitz_juneapp,
    abramowitz_q2gdp,
    abramowitz_term,
    # Erikson & Wlezien (2008 EBMA / 2020 Dataverse): pre-convention poll + cumulated LEI
    erikson_wlezien_poll,
    erikson_wlezien_lei,
    # Hibbs (2000/2008): weighted DPI growth + war fatalities (1000s)
    hibbs_popw16p,
    hibbs_fatalities_thousands,
    # Campbell (2008): early-September trial heat + adjusted Q2 GDP index
    campbell_trialheat,
    campbell_q2gdp
  )

historical_out_path <- file.path(output_dir, "yearly_returns_and_covariates.csv")
readr::write_csv(returns_yearly, historical_out_path, na = "")
message("Wrote: ", historical_out_path)

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))

