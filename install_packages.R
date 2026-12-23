#!/usr/bin/env Rscript
#
# One-time setup: install the R packages both pipelines need and check that
# Stan can compile a model. Run from the repository root (or `make setup`):
#
#   Rscript install_packages.R
#
# Packages are installed into the user library of the *current* R version.
# After an R minor-version upgrade (e.g. 4.5 -> 4.6) the old library is not
# used any more, so re-run this script.
#
# Minimum versions are the ones the paper results were produced with under
# R 4.6.2. rstan >= 2.32 only accepts the new Stan array syntax
# (`array[N] int x;`), which the bundled .stan / brms code uses.

options(warn = 1)

if (getRversion() < "4.3.0") {
  stop("R >= 4.3 is required (results produced with R 4.6.2); found ",
       getRversion(), call. = FALSE)
}

min_versions <- c(
  # Estimation
  brms         = "2.23.0",
  rstan        = "2.32.7",
  StanHeaders  = "2.32.0",
  loo          = "2.9.0",
  EBMAforecast = "1.0.33",
  # Data handling
  tidyverse    = "2.0.0",
  dplyr        = "1.1.0",
  tidyr        = "1.3.0",
  readr        = "2.1.0",
  tibble       = "3.2.0",
  readxl       = "1.4.0",
  haven        = "2.5.0",
  lubridate    = "1.9.0",
  rvest        = "1.0.3",
  glue         = "1.6.0",
  # Figures
  ggplot2      = "3.5.0",
  scales       = "1.3.0",
  forcats      = "1.0.0",
  ggrepel      = "0.9.5",
  ggh4x        = "0.2.8",
  ggforce      = "0.4.2",
  patchwork    = "1.2.0"
)

repos <- getOption("repos")
if (is.null(repos) || is.na(repos["CRAN"]) || repos["CRAN"] %in% c("", "@CRAN@")) {
  repos <- c(CRAN = "https://cloud.r-project.org")
}

installed_version <- function(p) {
  tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
}

needs_install <- vapply(names(min_versions), function(p) {
  v <- installed_version(p)
  is.na(v) || package_version(v) < package_version(min_versions[[p]])
}, logical(1))

to_install <- names(min_versions)[needs_install]
if (length(to_install)) {
  message("Installing / upgrading: ", paste(to_install, collapse = ", "))
  message("(rstan, StanHeaders and brms compile from source on Linux; this can take 30+ min.)")
  utils::install.packages(
    to_install,
    repos = repos,
    Ncpus = max(1L, parallel::detectCores() - 1L)
  )
} else {
  message("All packages present at the required versions.")
}

# --- Report -------------------------------------------------------------------
status <- data.frame(
  package   = names(min_versions),
  required  = unname(min_versions),
  installed = vapply(names(min_versions), installed_version, character(1)),
  row.names = NULL
)
status$ok <- !is.na(status$installed) &
  package_version(ifelse(is.na(status$installed), "0", status$installed)) >=
  package_version(status$required)
print(status, row.names = FALSE)

if (!all(status$ok)) {
  stop("Missing or outdated: ", paste(status$package[!status$ok], collapse = ", "),
       ". See the install log above.", call. = FALSE)
}

# --- Stan toolchain check -----------------------------------------------------
message("Checking that Stan can compile a model ...")
ok_stan <- tryCatch({
  suppressMessages(rstan::stan_model(
    model_code = "parameters { real y; } model { y ~ normal(0, 1); }",
    verbose = FALSE
  ))
  TRUE
}, error = function(e) {
  message("Stan compilation failed: ", conditionMessage(e))
  FALSE
})
if (!ok_stan) {
  stop("rstan is installed but cannot compile models. Check the C++ toolchain ",
       "(https://github.com/stan-dev/rstan/wiki).", call. = FALSE)
}

message(sprintf("Setup OK (%s).", R.version.string))
