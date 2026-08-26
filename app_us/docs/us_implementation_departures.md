# U.S. stack — implementation departures

Replication notes for how our U.S. ensemble differs from textbook BMA / Montgomery, Hollenbach & Ward (2015) EBMA. Code anchors point into `app_us/`.

## Wisdom-of-crowds vs Montgomery, Hollenbach & Ward (2015)

1. **One weight vector on the pooled LFO panel, like the other combiners.**  
   MHW calibrate one EBMA fit on the full historical sample and apply it prospectively. We also use a single EBMA fit, but on the same leave-future-out evaluation panel as stacking / Pseudo-BMA / WAIC (holdouts with ≥ 4 prior complete folds), then apply that vector to every scored year (`R/us_ebma_woc.R`, `run_ebma_woc_lfo`). Component forecasts that enter the panel are themselves LFO (trained on past elections only). We use the same fixed wisdom-of-crowds constant \(c=0.05\) as in Montgomery et al. (2015, Table 3), not LOO retuning of \(c\) (override with `EBMA_WOC_CONST=loo_tune` if needed).

   Reported RMSE and elpd-LFO for WoC use the **same mixture of component LFO predictives** as stacking (discrete mixture of `brms` draws / `log_sum_exp` of component lpds). EBMA supplies the weights only; the scored density is not the normal EBMA mixture.

2. **Reported “weights” are that single fit.**  
   The bar chart / results table use the pooled-panel EBMA weights directly. Stacking / Pseudo-BMA / Pseudo-BMA+ / WAIC are likewise one global fit on the same years.

3. **Shared variance across components.**  
   `calibrateEnsemble(..., useModelParams = FALSE)` forces one common \(\sigma^2\) across component models rather than model-specific calibration variances.

4. **Minimum-data guard.**  
   Combiners and component models are evaluated only on holdouts with ≥ 4 prior complete LFO folds (`MIN_PRIOR_HOLDOUTS_COMBINED`), so RMSE/ELPD share one year set. The pooled WoC calibration uses those same eval years.

5. **Domain adaptation from polls to yearly elections.**  
   MHW’s procedure was designed for dense poll panels; here the calibration panel is a sparse yearly-election LFO sample (eight scored holdouts at \(L_{\min}=10\)).

## Stacking / Pseudo-BMA vs classical BMA

1. **All nine components are Bayesian linear models.**  
   Algara, Lockerbie, Tien & Lewis-Beck, Saeki, Fair, Abramowitz, Erikson & Wlezien, Hibbs, and Campbell are fit via `brm(..., family = gaussian())` at each LFO fold (`02_estimation.R`), with posterior predictive draws and `brms::log_lik` for pointwise lpd. Specs follow the published linear vote equations; Fair’s \(I\) stays numeric ±1 so interactions remain products.

2. **“Bayesian model averaging” here means LFO-CV stacking / Pseudo-BMA, not classical BMA.**  
   Weights come from `loo::stacking_weights()` / `pseudobma_weights()` (Yao et al. 2018), which optimize pointwise leave-future-out predictive density—not posterior model probabilities from marginal likelihoods / Bayes factors.

3. **WAIC-lfo is a further approximation.**  
   Rather than full LOO-CV elpd, the WAIC weight scheme uses a softmax over pointwise WAIC elpd computed from the same LFO refits—a cheaper proxy chosen because refitting is already the bottleneck.
