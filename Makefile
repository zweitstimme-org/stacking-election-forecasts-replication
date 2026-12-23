SHELL         := bash
# Note: macOS system `make` is often GNU Make 3.81, which ignores `.SHELLFLAGS`
# (added in Make 4). Without `pipefail`, `Rscript … | tee` returns tee’s exit
# code (0) even when Rscript fails, so stamp files would be touched wrongly.
# Use an explicit `set -o pipefail` in each recipe that pipes to tee.
.SHELLFLAGS   := -o pipefail -c

.PHONY: all setup us us-lfo-windows us-appendix germany germany-robustness clean-us clean-germany clean touch touch-us touch-germany

# IMPORTANT (existing outputs): stamp files decide what is rebuilt. After a
# fresh clone or after editing comments in a slow script (02/04), run
# `make touch` FIRST, otherwise make schedules the hours-long brms refits.
# Only then run `make us`, `make us-appendix` or `make germany`.

all: us germany

# One-time (and after every R minor-version upgrade): R packages + Stan check
setup:
	Rscript install_packages.R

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
US_SA  := $(US_LOG)/.appendix_done
# Shared helpers of steps 3+ (editing them re-runs the fast steps only)
US_HELPERS := $(US)/R/us_post_estimation.R $(US)/R/us_combiners.R $(US)/R/us_ebma_woc.R \
              R/bayesian_stacking.R R/expanding_window.R R/stacking_optim.R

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

$(US_S3): $(US)/03_post_estimation.R $(US_HELPERS) $(US_S2)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 03_post_estimation.R 2>&1 | tee output/logs/03_post_estimation.log) && \
	touch $@

$(US_S4): $(US)/04_figures_tables.R $(US)/R/us_performance_plots.R $(US_S3)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && Rscript 04_figures_tables.R 2>&1 | tee output/logs/04_figures_tables.log) && \
	touch $@

# U.S. extra training windows for Table 1 (L_min = 8, 12, 14; the default
# L_min = 10 is estimated by `make us`). Hours per window; outputs are keyed
# by L_min, so the windows do not overwrite each other.
US_LMINS_EXTRA := 8 12 14
US_S2_EXTRA    := $(foreach L,$(US_LMINS_EXTRA),$(US_LOG)/.02_done_L$(L))

us-lfo-windows: $(US_S2_EXTRA)

# One stamp per extra window, so us-appendix can depend on each of them.
$(US_LOG)/.02_done_L%: $(US)/02_estimation.R $(US_S1)
	mkdir -p $(US_LOG) && \
	(cd $(US) && set -o pipefail && L_MIN=$* Rscript 02_estimation.R 2>&1 | tee output/logs/02_estimation_Lmin_$*.log) && \
	touch $@

# U.S. revision tables/figures (fast; no brms refits). Needs `make us` and
# `make us-lfo-windows`:
#   05  Table 1 (expanding-window + pooled panels) for L_min = 8/10/12/14
#   04g Bayesian-stacking alpha sensitivity + error-correlation table
#   04b model subsets (pooled + expanding window; ~25 min on 6 cores)
#   04e jackknife leave-1/2/3-out (expanding window)
#   04f per-election forecast figures (expanding-window weights)
#   04h EBMA scored natively (normal mixture; SM robustness sentence)
US_APPENDIX_SCRIPTS := $(addprefix $(US)/,05_robustness_L.R 04g_alpha_sensitivity.R \
                       04b_performance_subsets.R 04e_jackknife_leavek.R 04f_forecasts_appendix.R \
                       04h_ebma_native.R)

us-appendix: $(US_SA)

$(US_SA): $(US_APPENDIX_SCRIPTS) $(US_HELPERS) $(US)/R/us_performance_plots.R $(US_S4) $(US_S2_EXTRA)
	mkdir -p $(US_LOG) && (cd $(US) && set -o pipefail && \
	Rscript 05_robustness_L.R 2>&1 | tee output/logs/05_robustness_L.log && \
	Rscript 04g_alpha_sensitivity.R 2>&1 | tee output/logs/04g_alpha_sensitivity.log && \
	Rscript 04b_performance_subsets.R 2>&1 | tee output/logs/04b_performance_subsets.log && \
	Rscript 04e_jackknife_leavek.R 2>&1 | tee output/logs/04e_jackknife_leavek.log && \
	Rscript 04f_forecasts_appendix.R 2>&1 | tee output/logs/04f_forecasts_appendix.log && \
	Rscript 04h_ebma_native.R 2>&1 | tee output/logs/04h_ebma_native.log) && \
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
DE_S4c := $(DE)/output/mdl_est/de_bs_designs_averaged.csv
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

# Fast: Bayesian stacking + expanding-window/pooled weights per lead, alpha sweep
# (no refits). Needs the L = 8 / 12 LFO runs of 04b for the SM tables.
$(DE_S4c): $(DE)/04c_weights_designs.R $(DE)/R/de_expanding_weights.R R/bayesian_stacking.R \
           R/stacking_optim.R $(US)/R/us_ebma_woc.R $(DE_S4) $(DE_S4b)
	mkdir -p $(DE_LOG) && \
	(cd $(DE) && set -o pipefail && Rscript 04c_weights_designs.R 2>&1 | tee output/logs/04c_weights_designs.log)

# 05 sources 05b_figures_tables_bs.R at the end
$(DE_S5): $(DE)/05_figures_tables.R $(DE)/05b_figures_tables_bs.R $(DE)/R/de_expanding_weights.R $(DE_S4) $(DE_S4c)
	mkdir -p $(DE_LOG) && \
	(cd $(DE) && set -o pipefail && Rscript 05_figures_tables.R 2>&1 | tee output/logs/05_figures_tables.log) && \
	touch $@

# ============================================================
# Clean
# ============================================================

clean-us:
	rm -f $(US_S1) $(US_S2) $(US_S3) $(US_S4) $(US_SA) $(US_S2_EXTRA)
	rm -f $(US)/input/data/yearly_returns_and_covariates.csv
	rm -f $(US)/output/mdl_est/*.csv $(US)/output/mdl_est/*.rds
	rm -f $(US)/output/figures/*.pdf $(US)/output/tables/*.tex

clean-germany:
	rm -f $(DE_S1) $(DE_S2) $(DE_S3) $(DE_S4) $(DE_S4b) $(DE_S4c) $(DE_S5)
	rm -f $(DE)/output/dlm_est/*.rds
	rm -f $(DE)/output/mdl_est/*.csv $(DE)/output/mdl_est/*.rds
	rm -f $(DE)/output/figures/*.pdf $(DE)/output/tables/*.tex

clean: clean-us clean-germany

# ============================================================
# Touch — mark all outputs as up to date without re-running
# ============================================================

# Touched in dependency order (one call per step so each stamp is not older
# than its prerequisites).
touch-us:
	mkdir -p $(US_LOG)
	touch $(US_S1)
	touch $(US_S2) $(US_S2_EXTRA)
	touch $(US_S3)
	touch $(US_S4)
	touch $(US_SA)

touch-germany:
	mkdir -p $(DE)/output/data $(DE)/output/dlm_est $(DE)/output/mdl_est $(DE)/output/figures $(DE_LOG)
	touch $(DE_S1)
	touch $(DE_S2)
	touch $(DE_S3)
	touch $(DE_S4)
	touch $(DE_S4b)
	touch $(DE_S4c)
	touch $(DE_S5)

touch: touch-us touch-germany
