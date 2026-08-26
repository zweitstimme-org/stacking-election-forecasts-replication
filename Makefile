SHELL         := bash
# Note: macOS system `make` is often GNU Make 3.81, which ignores `.SHELLFLAGS`
# (added in Make 4). Without `pipefail`, `Rscript … | tee` returns tee’s exit
# code (0) even when Rscript fails, so stamp files would be touched wrongly.
# Use an explicit `set -o pipefail` in each recipe that pipes to tee.
.SHELLFLAGS   := -o pipefail -c

.PHONY: all us germany germany-robustness clean-us clean-germany clean touch touch-us touch-germany

all: us germany

# ============================================================
# U.S. pipeline
#
# Targets are stamp files (.NN_done) rather than specific output
# filenames, so the pipeline is robust to parameter changes in
# output file names (e.g. Lmin_8, S2000).  Log files are written
# by tee but are NOT targets; they persist even on failure.
# ============================================================

US     := app_us
US_LOG := $(US)/output/logs
US_S1  := $(US_LOG)/.01_done
US_S2  := $(US_LOG)/.02_done
US_S3  := $(US_LOG)/.03_done
US_S4  := $(US_LOG)/.04_done

us: $(US_S4)

# Subshell around `cd $(US) && …` so `touch $@` runs from repo root ($@ is e.g. app_us/output/logs/.02_done).
$(US_S1): $(US)/01_prepare_data.R
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 01_prepare_data.R 2>&1 | tee output/logs/01_prepare_data.log) && \
	touch $@

$(US_S2): $(US)/02_estimation.R $(US_S1)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 02_estimation.R 2>&1 | tee output/logs/02_estimation.log) && \
	touch $@

$(US_S3): $(US)/03_post_estimation.R $(US_S2)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 03_post_estimation.R 2>&1 | tee output/logs/03_post_estimation.log) && \
	touch $@

$(US_S4): $(US)/04_figures_tables.R $(US_S3)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 04_figures_tables.R 2>&1 | tee output/logs/04_figures_tables.log) && \
	touch $@

# ============================================================
# Germany pipeline
#
# Steps 1 and 3 produce uniquely-named files used as targets.
# Steps 2 and 4 produce many files; stamp files track completion.
# ============================================================

DE     := app_germany
DE_LOG := $(DE)/output/logs
DE_S1  := $(DE)/output/data/btw_data.RData
DE_S2  := $(DE)/output/dlm_est/.done
DE_S3  := $(DE)/output/data/model_data.rds
DE_S4  := $(DE)/output/mdl_est/.done
DE_S4b := $(DE)/output/mdl_est/de_robustness_L.csv
DE_S5  := $(DE)/output/figures/.done

germany: $(DE_S5)

# Optional appendix target: L-robustness table (several hours on top of DE_S4)
germany-robustness: $(DE_S4b) $(DE_S5)

$(DE_S1): $(DE)/01_prepare_data.R
	cd $(DE) && Rscript 01_prepare_data.R

# DLM produces one file per election; stamp file tracks completion
$(DE_S2): $(DE)/02_dlm_estimation.R $(DE_S1)
	cd $(DE) && Rscript 02_dlm_estimation.R
	touch $@

$(DE_S3): $(DE)/03_prepare_model_data.R $(DE_S2)
	cd $(DE) && Rscript 03_prepare_model_data.R

$(DE_S4): $(DE)/04_estimation.R $(DE)/R/de_lfo_estimation.R $(DE)/input/model_code/dirichlet_family.R $(DE_S3)
	mkdir -p $(DE_LOG) && \
	(cd $(DE) && set -o pipefail && Rscript 04_estimation.R 2>&1 | tee output/logs/04_estimation.log) && \
	touch $@

$(DE_S4b): $(DE)/04b_L_robustness.R $(DE)/R/de_lfo_estimation.R $(DE)/input/model_code/dirichlet_family.R $(DE_S4)
	mkdir -p $(DE_LOG) && \
	(cd $(DE) && set -o pipefail && Rscript 04b_L_robustness.R 2>&1 | tee output/logs/04b_L_robustness.log)

$(DE_S5): $(DE)/05_figures_tables.R $(DE_S4)
	mkdir -p $(DE_LOG) && \
	(cd $(DE) && set -o pipefail && Rscript 05_figures_tables.R 2>&1 | tee output/logs/05_figures_tables.log) && \
	touch $@

# ============================================================
# Clean
# ============================================================

clean-us:
	rm -f $(US_S1) $(US_S2) $(US_S3) $(US_S4)
	rm -f $(US)/input/data/yearly_returns_and_covariates.csv
	rm -f $(US)/output/mdl_est/*.csv $(US)/output/mdl_est/*.rds
	rm -f $(US)/output/figures/*.pdf $(US)/output/tables/*.tex

clean-germany:
	rm -f $(DE_S1) $(DE_S2) $(DE_S3) $(DE_S4) $(DE_S4b) $(DE_S5)
	rm -f $(DE)/output/dlm_est/*.rds
	rm -f $(DE)/output/mdl_est/*.csv $(DE)/output/mdl_est/*.rds
	rm -f $(DE)/output/figures/*.pdf $(DE)/output/tables/*.tex

clean: clean-us clean-germany

# ============================================================
# Touch — mark all outputs as up to date without re-running
# ============================================================

touch-us:
	mkdir -p $(US_LOG)
	touch $(US_S1) $(US_S2) $(US_S3) $(US_S4)

touch-germany:
	mkdir -p $(DE)/output/data $(DE)/output/dlm_est $(DE)/output/mdl_est $(DE)/output/figures $(DE_LOG)
	touch $(DE_S1) $(DE_S2) $(DE_S3) $(DE_S4) $(DE_S5)
	touch $(DE_S4b)

touch: touch-us touch-germany
