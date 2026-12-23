#!/usr/bin/env Rscript
#
# US pipeline step 3 — post-estimation: stacking / Pseudo-BMA(+) / WAIC / WoC / equal weights
# weights, combined predictive draws, RMSE + ELPD evaluation, results table.
#
# Run from app_us/ after 02_estimation.R (must match L_min and ndraws):
#   Rscript 03_post_estimation.R
#   L_MIN=8 Rscript 03_post_estimation.R
#
# Logic lives in R/us_post_estimation.R (and R/us_ebma_woc.R for wisdom-of-crowds).
# See app_us/docs/us_implementation_departures.md for how this differs from classical
# BMA / Montgomery et al. (2015) EBMA.
#

options(warn = 1)

log_section <- function(title) {
  message(sprintf("[%s] ── %s %s",
                  format(Sys.time(), "%H:%M:%S"), title,
                  strrep("─", max(0, 52 - nchar(title)))))
}

# --- Parameters (must match 02_estimation.R outputs on disk) ---
L_min  <- as.integer(Sys.getenv("L_MIN", unset = "10"))
ndraws <- 2000
seed   <- 123

repo_root <- normalizePath(getwd())
source(file.path(repo_root, "R", "us_post_estimation.R"), local = TRUE)

message(strrep("=", 60))
message(sprintf("[%s] US Pipeline – 03 Post-Estimation", format(Sys.time(), "%Y-%m-%d %H:%M:%S")))
message(strrep("=", 60))
.t_start <- proc.time()

log_section(sprintf("L_min = %d", L_min))
run_us_post_estimation(
  L_min     = L_min,
  ndraws    = ndraws,
  seed      = seed,
  repo_root = repo_root,
  verbose   = TRUE
)

elapsed <- proc.time() - .t_start
message(strrep("=", 60))
message(sprintf("[%s] Done. Elapsed: %.1fs",
                format(Sys.time(), "%Y-%m-%d %H:%M:%S"), elapsed["elapsed"]))
message(strrep("=", 60))
