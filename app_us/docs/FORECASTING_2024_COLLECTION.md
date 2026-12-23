# Forecasting the 2024 US Elections (PS Special Collection)

> **Note:** This file lived at the repository root as `FORECASTING_2024_COLLECTION.md` until it was removed in commit `6bc528d` (2026-04-08) during the `app_us` / `app_germany` layout change. It was restored here with **paths updated** (`replication/papers/` → `app_us/input/replication_papers/`, etc.). For a short stacking-focused summary see [`ps_2024_symposium_model_scope.md`](ps_2024_symposium_model_scope.md). The LaTeX fragment [`../output/tables/us_ps_2024_symposium_scope.tex`](../output/tables/us_ps_2024_symposium_scope.tex) mirrors the unified table below (PS 2024 + Montgomery et al. 2012 EBMA pool).

Source list (PS symposium): [PS: Political Science & Politics — Forecasting the 2024 US Elections special collection](https://www.cambridge.org/core/journals/ps-political-science-and-politics/special-collections/forecasting-the-2024-us-elections).

**Unified scope table** — national **incumbent-party two-party presidential vote** target unless noted otherwise.

Legend:
- **Source:** `PS 2024` = symposium article; `MHW 2012` = component family in Montgomery, Hollenbach & Ward (2012, *Political Analysis*; see also 2015 *IJF*), not a symposium piece.
- **Status:** **Yes** = merged and estimated in the LFO stack; **No** = replication material may exist but omitted from this stack; **Planned** = EBMA-style component not yet implemented in `01_prepare_data.R` / `02_estimation.R`.
- **Data note:** replication path, Dataverse link, or constraint.

| Source | Article (authors) | Forecast about (brief) | Status | Data / implementation note |
| --- | --- | --- | --- | --- |
| PS 2024 | Introduction (Mongrain, Stegmaier) | Overview of the special issue | No | N/A |
| PS 2024 | *Forecasting Partisan Collective Accountability…* (Algara et al.) | Approval + generic ballot $\rightarrow$ pres./EV/congressional | **Yes** | `app_us/input/replication_papers/algara/` + `app_us/01_prepare_data.R`. |
| PS 2024 | *Iowa Electronic Markets…* (Gruca, Rietz) | Market-based presidential forecast | No | Dataverse `10.7910/DVN/C09NG6`. **Skip for stacking:** IEM VS/WTA only $\sim$2000+, not a long fundamentals-style series. (Archived locally under `_archive/unused_replication_papers/`.) |
| PS 2024 | *The Challenge of Forecasting the 2024 Presidential and House Elections…* (Lockerbie) | Economic pessimism + House | **Yes** | `lockerbie/`; check 2024 covariate row in `Pforecast.xlsx`. |
| PS 2024 | *Forecasting Popular Vote and Electoral College…* (Saeki) | Partisan-bounded economic model | **Yes** | `saeki/Forecast Equation 2025-2.xlsx` (`Sheet5`); Table 1 plug-ins for 2024 LFO. |
| PS 2024 | *The Political Economy Model: Presidential Forecast for 2024* (Tien, Lewis-Beck) | Political economy pres. | **Yes** | `tien/`; Table 2 Eq. (2) + 2024 plug-ins; outputs in `app_us/output/mdl_est/` after pipeline. |
| PS 2024 | *Lessons Learned: Citizen Forecasting…* (Thompson-Collart et al.) | Citizen + resignation shocks | No | 2024-specific; not a multi-election structural national panel. |
| PS 2024 | *A Political History Forecast of the 2024 US Congressional Elections* (Lewis-Beck, Quinlan) | Congressional forecast | No | Wrong outcome (not pres. popular vote). |
| PS 2024 | *Long-Range State-Level 2024 Presidential Election Forecast…* (DeSart) | State-level long-range pres. | No | Dataverse `10.7910/DVN/HZGLY9`. State panel, not current national merge. (Archived locally.) |
| PS 2024 | *Understanding Biden's Exit…* (Enns et al.) | State approval / economy | No | State panel; not national merge. (Archived locally.) |
| PS 2024 | *A Dynamic Forecast…* (Lindsay, Allen) | Dynamic state-level pres. | No | Dataverse `10.7910/DVN/RLEUOF`; mainly 2024 nowcast material. |
| PS 2024 | *State-Level Forecasts for the 2024 US Presidential Election…* (Mongrain et al.) | State-level pres. | No | State panel. |
| PS 2024 | *The 2024 US Presidential Election PoSSUM Poll* (Cerina, Duch) | AI / MRP polling | No | Dataverse `10.7910/DVN/NMCTXV`; one-cycle workflow. |
| PS 2024 | *The PollyVote Forecast for the 2024 US Presidential Election* (Graefe) | PollyVote blend | No | Dataverse `10.7910/DVN/6XKQLA`; snapshots, not LFO training panel. (Archived locally.) |
| PS 2024 | *LASSOing the Governor's Mansion…* (Love et al.) | Gubernatorial ML | No | Wrong outcome. |
| PS 2024 | *Forecasting US Voter Turnout* (Bednarczuk) | Turnout | No | Wrong target variable. |
| PS 2024 | *Forecasting the 2024 Republican Presidential Nomination…* (Dowdle et al.) | GOP nomination | No | Wrong stage. |
| PS 2024 | *Predicting Popular-vote Shares…* (Camatarri) | ANES-based pres. vote | No | Dataverse `10.7910/DVN/RTTI71`; $\approx$ 2012/16/20 only. (Archived locally.) |
| PS 2024 | *"Uncommitted": The Limitations of Election Forecasting…* (Ahmad Sediqe) | Representation / limitations | No | Essay-style; no reusable multi-election pipeline. |
| MHW 2012 | Abramowitz (time-for-change) | National pres. vote | **Yes** | `replication_papers/abramowitz/` — covariates compiled from UCSB Gallup + FRED (see folder `README.md`); minor gaps vs paper/EBMA expected from input vintage. LFO **M6** in `02_estimation.R`. |
| MHW 2012 | Campbell (trial-heat) | National pres. vote | **Yes** | `replication_papers/campbell/`; LFO **M9** in `02_estimation.R`. 2012–2024 plug-ins documented in folder `README.md`. |
| MHW 2012 | Erikson & Wlezien (macro + polls) | National pres. vote | **Yes** | `replication_papers/erikson_wlezien/` Dataverse tab; LFO **M7** in `02_estimation.R`. Through **2020** in merge (no 2024). |
| MHW 2012 | Fair | National pres. vote | **Yes** | `fair/` + `01_prepare_data.R`; LFO in `02_estimation.R` as **M5 (Fair 2022)**. Spec + DV mapping: [`mhw_ebma_component_models_scope.md`](mhw_ebma_component_models_scope.md) §1. |
| MHW 2012 | Hibbs (bread & peace) | National pres. vote | **Yes** | `replication_papers/hibbs/` Table A1 + FRED; LFO **M8** in `02_estimation.R`. Through **2020**. |

**Citation:** some readers cite a “2010” Montgomery piece; the presidential EBMA application is **Montgomery, Hollenbach & Ward (2012, *Political Analysis*)**. Graefe et al. (2010) PollyVote *working paper* is a different reference. Replication tooling: [Hollenbach EBMA GitHub](https://github.com/fhollenbach/EBMA), CRAN `EBMAforecast`.

**Bundled forecast data (not raw covariates):** `input/data/mhw_ebma_presidential_forecasts_1952_2008.csv` holds the exported `EBMAforecast::presidentialForecast` series (1952–2008) for optional validation against component LFO fits.

**Figures:** All six MHW components are in the LFO stack (**M5–M9**).

## Replication validation note

- For **Algara**, **Lockerbie**, and **Tien**, replication-style `loo` outputs from the earlier pipeline were very close to the out-of-sample predictions reported in their replication materials/paper tables. Small remaining differences are expected from implementation details (for example, exact training sample scope and interval-construction method). Current outputs live under `app_us/output/mdl_est/` after running `02_estimation.R` / `03_post_estimation.R` from `app_us/`.
