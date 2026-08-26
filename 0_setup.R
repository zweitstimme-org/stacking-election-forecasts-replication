#!/usr/bin/env Rscript
# Install R package dependencies for the replication package.
# Run once from the repository root: Rscript 0_setup.R

pkgs <- c(
  "brms", "loo", "rstan", "EBMAforecast",
  "dplyr", "tidyr", "readr", "tibble", "readxl", "haven",
  "ggplot2", "scales", "forcats", "ggrepel", "ggh4x", "ggforce",
  "patchwork", "glue"
)

inst <- rownames(installed.packages())
need <- setdiff(pkgs, inst)
if (length(need)) {
  message("Installing: ", paste(need, collapse = ", "))
  install.packages(need, repos = "https://cloud.r-project.org")
} else {
  message("All listed packages already installed.")
}

message("Also ensure a working Stan / C++ toolchain for rstan and brms.")
message("Then from repo root: make us   # and/or   make germany")
