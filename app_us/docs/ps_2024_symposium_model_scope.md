# PS 2024 U.S. election forecasting symposium — model scope in this repo

One **unified** scope table (PS 2024 symposium **plus** Montgomery et al.\ 2012 EBMA planned components, with a `Source` column) is in [`FORECASTING_2024_COLLECTION.md`](FORECASTING_2024_COLLECTION.md). That file was originally at the repo root and removed in commit `6bc528d`; it now lives under `app_us/docs/`. The LaTeX mirror is [`output/tables/us_ps_2024_symposium_scope.tex`](../output/tables/us_ps_2024_symposium_scope.tex) (same rows; filename unchanged).

The U.S. stacking pipeline (`01_prepare_data.R` → `04_figures_tables.R`) keeps a **single national presidential outcome**: incumbent party **two-party popular vote share**, so every stacked model must supply comparable ex ante predictors on the same election years.

## Included in the LFO stack (merged + estimated)

| Model | Source in `input/replication_papers/` | Note |
| --- | --- | --- |
| Algara et al. (2025) | `algara/` | Symposium piece; quarterly inputs aggregated to election years in prep script. |
| Tien & Lewis-Beck (2025) | `tien/` | Symposium political-economy specification (`julypop` + `gnpchan` in estimation); replication `.dta` supplies extra covariates for extensions. |
| Saeki (2025) | `saeki/` | Symposium partisan-bounded economic model. |
| Lockerbie (2001) | `lockerbie/` | **Also** in the 2024 PS symposium (*Economic Pessimism…*); merged as a fundamentals baseline (same national DV). Replication sheet may lack a 2024 covariate row—see collection notes. |

## Replication materials **not** merged into the stack

The following symposium materials were reviewed and excluded from the LFO stack (wrong outcome, too few elections, state-level only, or meta-ensemble / markets). Local copies (if retained) live under `_archive/unused_replication_papers/` and are **not** tracked in git:

| Contributor / model | Why not in the stack (short) |
| --- | --- |
| Enns et al. | State-level + Electoral College simulation focus |
| DeSart | Long-range **state-level** design |
| Graefe (PollyVote) | Meta-ensemble; would double-count component information |
| Gruca & Rietz (IEM) | Prediction-market prices, different DGP |
| Camatarri (ANES) | Only ~2012/16/20 — too few elections for LFO |

---

## Montgomery et al. (2012) EBMA pool

Same-column **replication status** table (integrated with the symposium list above) and implementation notes live in [`FORECASTING_2024_COLLECTION.md`](FORECASTING_2024_COLLECTION.md). **Covariates and equations** for MHW components (Fair **M5** through Campbell **M9**, including Fair’s DV mapping) are in [`mhw_ebma_component_models_scope.md`](mhw_ebma_component_models_scope.md). Tien & Lewis-Beck is documented separately as symposium M3.
