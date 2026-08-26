# Erikson & Wlezien — leading indicators + polls (EWT2C2)

**MHW / EBMA vintage:** Erikson, Robert S. & Christopher Wlezien (2008). “Leading Economic Indicators, the Polls, and the Presidential Vote.” *PS* 41(4): 703–707.  
https://doi.org/10.1017/S1049096508081237  

**Data source:** Erikson & Wlezien (2020), *PS* 54(1) — Harvard Dataverse **doi:[10.7910/DVN/UQ2BCG](https://doi.org/10.7910/DVN/UQ2BCG)** (`EriksonWlezienPS.tab` + codebook docx).

## Pipeline integration

Merged in **`01_prepare_data.R`** (helpers in `R/erikson_wlezien_presidential.R`):

| Column | Source in tab (default `c15_preconv`) |
| --- | --- |
| `erikson_wlezien_poll` | `PreConventionPollShare` (cycle 15) — incumbent-party two-party trial heat |
| `erikson_wlezien_lei` | `l2Fcumpt8pclei2020` — cumulated weighted LEI (authors’ 2020 construction) |

**LFO:** `02_estimation.R` — OLS refit each holdout year. Display label: **M7 (Erikson & Wlezien 2008)**.

**Coverage:** Tab file runs **1952–2020** (no 2024 row). Stacking complete-case years remain **1972–2020** (Lockerbie lacks 2024).

### Why forecasts may differ from EBMA / original 2008 tables

We use the **2020 Dataverse** LEI/poll series and **LFO-refitted** coefficients, not Montgomery et al.’s archived ex ante `EWT2C2` points. See standalone validation notes in `ew_compare_ebma()` (~1 pp MAE vs EBMA on 1952–2008 with fixed 1952–2004 refit).

## Local files

| File | Role |
| --- | --- |
| `EriksonWlezienPS.tab` | Authors’ covariate panel |
| `EriksonWlezien_2020_replication_codebook.docx` | Stata replication notes |

Spec: [`../../docs/mhw_ebma_component_models_scope.md`](../../docs/mhw_ebma_component_models_scope.md) §4
