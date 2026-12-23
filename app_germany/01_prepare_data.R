#!/usr/bin/env Rscript
#
# Germany pipeline step 1 — merge poll sources + election results.
#
# Run from app_germany/:
#   Rscript 01_prepare_data.R
#
# Inputs (input/data/):
#   polls_btw_wide.RData, wahlrecht_polls_*.RData, optional fasttrack_polls_*.RData,
#   pre_train_data_25.rds (structural + results by party × election ID)
#
# Output:
#   output/data/btw_data.RData  → objects btw_polls, btw_elections
#
# Election IDs in pre_train_data start at 2 (= 1953). Mapping uses
# election_dates[election - 1] so ID 2 → first date, …, ID 21 → 2025.
#

source("setup.R")

message(strrep("=", 60))
message(sprintf("[%s] Germany Pipeline – 01 Prepare Data", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

# ============================================================
# Parameters
# ============================================================

# Parties tracked in poll files (oth is residual later in 03 / DLM).
party_names <- c("spd", "cdu", "gru", "fdp", "afd", "lin", "bsw")

# Ordered BTW dates matching pre_train_data election IDs 2:21.
election_dates <- as.Date(c(
  "1953-09-06", "1957-09-15", "1961-09-17", "1965-09-19",
  "1969-09-28", "1972-11-19", "1976-10-03", "1980-10-05", "1983-03-06",
  "1987-01-25", "1990-12-02", "1994-10-16", "1998-09-27", "2002-09-22",
  "2005-09-18", "2009-09-27", "2013-09-22", "2017-09-24", "2021-09-26",
  "2025-02-23"
))

log_section("Loading inputs")
load("input/data/polls_btw_wide.RData")
load("input/data/wahlrecht_polls_2024-11-22.RData")
btw_elections <- readRDS("input/data/pre_train_data_25.rds")
rownames(btw_elections) <- NULL

fasttrack_files <- sort(list.files(
  "input/data",
  pattern = "^fasttrack_polls_.*\\.RData$",
  full.names = TRUE
))
fasttrack_polls <- NULL
if (length(fasttrack_files) > 0) {
  ft_list <- list()
  for (ff in fasttrack_files) {
    env <- new.env()
    load(ff, envir = env)
    ft_list[[length(ft_list) + 1]] <- env$fasttrack_polls
  }
  fasttrack_polls <- dplyr::bind_rows(ft_list)
  message("  Loaded FastTrack poll file(s): ", length(fasttrack_files))
}

log_section("Merging poll datasets")
# Legacy wide file has no BSW column; pad NA so bind_rows aligns.
polls_df_wide <- polls_df_wide %>%
  mutate(bsw = NA, days_to_election = as.numeric(days_to_election)) %>%
  select(institute, date, sample_size, all_of(party_names), election, election_date, days_to_election)

# Append polls dated after `after_date`, assigning each row to the next BTW date.
append_polls <- function(df, after_date) {
  if (is.null(df) || nrow(df) == 0) return(NULL)
  df %>%
    filter(date > after_date) %>%
    rowwise() %>%
    mutate(
      election_date = {
        ed <- election_dates[election_dates >= date]
        if (length(ed) == 0) as.Date(NA) else min(ed)
      },
      election = if (is.na(election_date)) NA_integer_ else as.integer(format(election_date, "%Y")),
      days_to_election = if (is.na(election_date)) {
        NA_real_
      } else {
        as.numeric(difftime(election_date, date, units = "days"))
      }
    ) %>%
    ungroup() %>%
    filter(!is.na(election_date)) %>%
    select(institute, date, sample_size, all_of(party_names), election, election_date, days_to_election)
}

last_wide_date <- max(polls_df_wide$date, na.rm = TRUE)
wahlrecht_new  <- append_polls(wahlrecht_polls, last_wide_date)
last_date      <- max(last_wide_date, if (nrow(wahlrecht_new) > 0) max(wahlrecht_new$date) else last_wide_date)
fasttrack_new  <- append_polls(fasttrack_polls, last_date)

poll_pieces <- list(polls_df_wide)
if (!is.null(wahlrecht_new) && nrow(wahlrecht_new) > 0) poll_pieces <- c(poll_pieces, list(wahlrecht_new))
if (!is.null(fasttrack_new) && nrow(fasttrack_new) > 0) poll_pieces <- c(poll_pieces, list(fasttrack_new))
btw_polls <- bind_rows(!!!poll_pieces)
rm(polls_df_wide, wahlrecht_polls, fasttrack_polls, wahlrecht_new, fasttrack_new, poll_pieces)

log_section("Processing election results")
# pre_train_data$election is ID ∈ {2,…,21}; map to calendar date/year.
# election_dates[election - 1]: ID 2 → index 1 (1953), ID 21 → index 20 (2025).
btw_elections <- btw_elections %>%
  rowwise() %>%
  mutate(
    election_date = election_dates[election - 1],
    election      = as.integer(format(election_date, "%Y"))
  ) %>%
  ungroup()

log_section("Writing output")
message(sprintf("  btw_polls: %d rows, %d elections covered", nrow(btw_polls), length(unique(btw_polls$election))))
message(sprintf("  btw_elections: %d rows", nrow(btw_elections)))
save(btw_polls, btw_elections, file = "output/data/btw_data.RData")
message("Wrote: output/data/btw_data.RData")

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
