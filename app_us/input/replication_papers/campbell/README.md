# Campbell (2008) trial-heat + economy

**Paper:** James E. Campbell (2008). “The Trial-Heat Forecast of the 2008 Presidential Vote…” *PS* 41(4): 697–701.  
**MHW / EBMA vintage:** Montgomery, Hollenbach & Ward (2012) column `Campbell`.

## Pipeline integration

Covariates are merged in **`01_prepare_data.R`** (helpers in `R/campbell_trial_heat.R`) as:

- `campbell_trialheat` — in-party share in early-September (Labor Day week) **two-party** trial-heat poll
- `campbell_q2gdp` — Campbell’s **adjusted** Q2 GDP index (centered at 2.5%; half-credit for successor in-party candidates)

**LFO:** `02_estimation.R` refits OLS each holdout year. Display label: **M9 (Campbell 2008)**.

## Local files

| File | Role |
| --- | --- |
| `Forecast2009WebPage.xls` | Campbell website export (Feb 2011); source for 1948–2008 `SEPTPOLL` and `GDPQTR2HALF` |
| `campbell_election_covariates.csv` | Election-year covariates used by the pipeline |

The 2012 values are documented in Campbell (2012), *PS* 45(4): 630–634 (not included for copyright reasons): https://doi.org/10.1017/S104909651200090X

## How we compile the covariates

| Years | Source |
| --- | --- |
| 1948–2008 | `Forecast2009WebPage.xls` → `campbell_election_covariates.csv` (`SEPTPOLL`, `GDPQTR2HALF`) |
| 2012 | Campbell (2012) PS Table 4: Gallup Sept 10 → **52.7%** Dem two-party; Q2 GDP index **−0.8** (1.7% − 2.5%, Obama incumbent) |
| 2016 | Crystal Ball / Campbell (2016): RCP median Labor Day → **51.2%** Dem two-party; GDP index **−0.7** ((1.1% − 2.5%) / 2, Clinton successor) |
| 2020 | Campbell (2020) Crystal Ball: RCP Sept 4 → **46.2%** GOP two-party (Trump in-party); GDP index **0** (neutral; extreme 2020 recession) |
| 2024 | Public plug-in (no Campbell trial-heat symposium piece): RCP Labor Day week → **49.5%** Dem two-party; GDP index **0.55** ((3.6% − 2.5%) / 2, Harris successor) |

**Outcome (LFO):** incumbent-party two-party popular vote (`algara_dep_incumbent_party_twoparty_vote`).

### EBMA validation

Compare fixed Table 4 coefficients (`campbell_table4_coefs()`) or LFO refits to `EBMAforecast::presidentialForecast$Campbell` via `campbell_compare_ebma()` and `input/data/mhw_ebma_presidential_forecasts_1952_2008.csv`.
