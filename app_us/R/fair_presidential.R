# Fair (2009 / 2022d) presidential vote model — shared helpers for app_us pipeline.
# Main LFO path (02_estimation.R) uses fair_predictor_vars() with numeric fair_I ±1
# so interactions are products. The OLS helper below (factor fair_I) is unused by
# the brms stack; kept for optional classical Fair replications / checks.

read_fair_atbl1_pres <- function(path) {
  lines <- readLines(path)
  hdr <- which(trimws(lines) == "t     VP     VC          I    DPER    DUR      WAR     G       P        Z")
  if (length(hdr) != 1L) {
    stop("Could not find presidential header in ", path, call. = FALSE)
  }
  end <- which(grepl("^    t     VCC", lines))[1L] - 1L
  d <- read.table(
    text = lines[(hdr + 1L):end],
    header = FALSE,
    na.strings = "na"
  )
  names(d) <- c(
    "year", "fair_VP", "fair_VC", "fair_I", "fair_DPER", "fair_DUR",
    "fair_WAR", "fair_G", "fair_P", "fair_Z"
  )
  d$year <- as.integer(d$year)
  d
}

fair_predictor_vars <- function() {
  c(
    "fair_G", "fair_P", "fair_Z", "fair_I",
    "fair_DPER", "fair_DUR", "fair_WAR"
  )
}

#' Classical Fair OLS formula (factor I). Not used by the brms LFO stack.
fair_incumbent_lm_formula <- function(
  y = "algara_dep_incumbent_party_twoparty_vote"
) {
  stats::as.formula(paste(
    y,
    "~ fair_G + fair_P + fair_Z + fair_DPER:fair_I +",
    "fair_DUR:fair_I + fair_WAR:fair_I +",
    "factor(fair_I, levels = c(-1, 1))"
  ))
}

fair_lm_pred_draws <- function(fit, newdata, ndraws, rng_seed = NULL) {
  pr <- predict(fit, newdata = newdata, se.fit = TRUE)
  y_hat <- as.numeric(pr$fit)
  sigma <- summary(fit)$sigma
  if (!is.finite(sigma) || sigma <= 0) sigma <- 3.01
  se_pred <- pr$se.fit
  sd_pred <- if (is.finite(se_pred) && !is.na(se_pred)) {
    sqrt(se_pred^2 + sigma^2)
  } else {
    sigma
  }
  if (!is.null(rng_seed)) set.seed(rng_seed)
  y_hat + stats::rnorm(ndraws, 0, sd_pred)
}
