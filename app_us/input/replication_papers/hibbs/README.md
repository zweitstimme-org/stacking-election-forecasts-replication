# Hibbs — bread & peace model

**MHW / EBMA vintage:** Hibbs, Douglas A. Jr. (2000). “Bread and Peace Voting in U.S. Presidential Elections.” *Public Choice* 104: 149–180.  
Iraq extension: Hibbs (2007/2008) — see MPRA [15910](https://mpra.ub.uni-muenchen.de/15910/) Table A1.

## Pipeline integration

Merged in **`01_prepare_data.R`** (helpers in `R/hibbs_bread_peace.R`):

| Column | Definition |
| --- | --- |
| `hibbs_popw16p` | Weighted-average quarterly real DPI-per-capita growth over the term (λ = 0.914; election Q weight × ⅓) |
| `hibbs_fatalities_thousands` | Cumulative US military fatalities (1000s) for Korea / Vietnam / Iraq per Hibbs rules |

**LFO:** `02_estimation.R` — OLS refit each holdout year. Display label: **M8 (Hibbs 2000)**.

### Data sources in this folder

| File | Role |
| --- | --- |
| `hibbs_election_covariates.csv` | **Popw16p + fatalities** for every presidential election year **1952–2024** (Table A1 + extensions; see `source_note` column) |
| `fred_DPIC96.csv` | Real disposable personal income (BEA, chained 2017$), quarterly — cached from FRED |
| `fred_POP.csv` | US population (monthly → quarterly avg) — cached from FRED |

**Fatalities (1000s):** Hibbs only codes **Korea, Vietnam, and Iraq** (not Afghanistan or other conflicts). Non-zero values appear only when the model assigns a war penalty to the **in-party** candidate:

| Years | Fatalities | Why |
| --- | ---: | --- |
| 1952 | 29.260 | Korea cumulative (Truman/Dem in-party) |
| 1956, 1972 | 0 | Grace period — new president inherited prior war (Eisenhower, Nixon) |
| 1968 | 28.896 | Vietnam cumulative (Johnson/Dem in-party) |
| 1976 | 0.414 | Vietnam tail |
| 2004 | 1.130 | Iraq cumulative through Oct 2004 (Bush/GOP first term) |
| 2008 | 4.217 | OIF cumulative Nov 2008 (~4217; McCain/GOP open seat after Bush) |
| 2012–2024 | 0 | Dem in-party 2012–2024 (Iraq initiated by GOP); Iraq combat ended 2011; Afghanistan/Ukraine **not** in Hibbs |

So **zeros at the end are intentional**, not missing data. Only the “bread” term (`popw16p`) varies for 2012–2024.

**Popw16p:** Table A1 + ROS `hibbs.dat` through 2012; **2016, 2020, 2024** from FRED `DPIC96`/`POP` via `hibbs_compute_popw16p()` (λ = 0.914). Bundled values may differ slightly from a live FRED pull when the cache is refreshed.

### EBMA validation

Compare fixed train 1952–2004 refit to `mhw_ebma_presidential_forecasts_1952_2008.csv` (`model == "Hibbs"`) using `hibbs_compare_ebma()`.

## Related

- Spec: [`../../docs/mhw_ebma_component_models_scope.md`](../../docs/mhw_ebma_component_models_scope.md) §5
- Reference growth values also in [ROS Examples `hibbs.dat`](https://github.com/avehtari/ROS-Examples/blob/master/ElectionsEconomy/data/hibbs.dat)
