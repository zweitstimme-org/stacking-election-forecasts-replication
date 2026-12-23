# Abramowitz (2008) time-for-change

**Paper:** Alan I. Abramowitz (2008). “Forecasting the 2008 Presidential Election with the Time-for-Change Model.” *PS* 41(4): 691–695.  
Article (not included for copyright reasons): https://doi.org/10.1017/S1049096508081249

## Pipeline integration

Covariates are built in **`01_prepare_data.R`** (helpers in `R/abramowitz_time_for_change.R`) and merged into `input/data/yearly_returns_and_covariates.csv` as:

- `abramowitz_juneapp` — UCSB Gallup net approval (poll end closest to 15 July)
- `abramowitz_q2gdp` — FRED [`A191RL1Q225SBEA`](https://fred.stlouisfed.org/series/A191RL1Q225SBEA) (Q2, annual rate)
- `abramowitz_term` — time-for-change dummy (2+ consecutive elections with same incumbent party)

**LFO:** `02_estimation.R` refits OLS each holdout year (same Gaussian predictive draws as Fair). Display label: **M6 (Abramowitz 2008)**.

## How we compile the covariates

We do **not** use Abramowitz’s hand-entered series from the 2008 article tables. Each election year is built from public inputs merged in `01_prepare_data.R` (`R/abramowitz_time_for_change.R`):

| Column | Rule | Primary source |
| --- | --- | --- |
| `abramowitz_juneapp` | **Net approval** = approve % − disapprove %; among polls in the **election year**, take the poll whose **end date** is closest to **15 July** | [UCSB American Presidency Project](https://www.presidency.ucsb.edu/statistics/data/presidential-approval) Gallup tables (scraped; cached in `ucsb_cache/`) |
| `abramowitz_q2gdp` | **Q2** real GDP growth, **annual rate** (%) for the election year | FRED [`A191RL1Q225SBEA`](https://fred.stlouisfed.org/series/A191RL1Q225SBEA), bundled as `fred_A191RL1Q225SBEA.csv` (optional live FRED download or GDPC1 fallback) |
| `abramowitz_term` | **1** if the **incumbent party** (from Algara merge) has held the White House for **≥2 consecutive presidential elections**; **0** otherwise | Derived from `algara_dem_incumbent_party` in `yearly_returns_and_covariates.csv` |

**Outcome (LFO):** incumbent-party two-party popular vote (`algara_dep_incumbent_party_twoparty_vote`), same target as M1–M5.

### Why forecasts may differ slightly from the paper or EBMA

Minor discrepancies versus Abramowitz (2008) Table 5 / Montgomery et al. (2012) bundled forecasts are **expected** and usually trace to **how and when** the inputs were compiled, not to a different equation:

1. **JUNEAPP** — The paper describes a final **June** Gallup net-approval reading (often a specific poll window, e.g. 10–13 July 2008 for \(−30\)). We automate UCSB tables and pick the poll **ending nearest 15 July** in the election year. That can differ by one poll or a few points from the author’s chosen reading, especially when several June/July polls exist.
2. **Q2GDP** — The paper’s ex ante forecasts used **BEA preliminary** Q2 growth as available in **August** of the election year. Our series is the **current FRED vintage** of `A191RL1Q225SBEA` (revised national accounts). Example: 2008 — paper text cites **3.3%**; FRED Q2 2008 in our bundle is **2.4%**.
3. **TERM** — We code **party tenure** from our incumbent-party indicator (2+ consecutive wins by the same party), matching the time-for-change logic; open-seat years still use party tenure (e.g. 2008 Republican second term → TERM = 1).
4. **LFO vs fixed coefficients** — The stack **re-estimates** OLS each holdout year. Table 5 fixed coefficients (51.417, 0.109, …) are reference only (`abramowitz_fixed_predict()`); they are not what `02_estimation.R` uses for LFO weights.

When comparing to `EBMAforecast::presidentialForecast`, remember that package stores **ex ante component forecasts** built from the authors’ original inputs, not from this pipeline’s compiled covariates.

## Local files

| File | Role |
|------|------|
| `fred_A191RL1Q225SBEA.csv` | Bundled FRED Q2 GDP series (refresh periodically) |
| `ucsb_cache/*.csv` | Cached UCSB approval tables (re-scrape if cache deleted) |

Spec notes: [`../../docs/mhw_ebma_component_models_scope.md`](../../docs/mhw_ebma_component_models_scope.md) §2
