# MHW / EBMA component models — covariates & equations (M5–M9)

Replication notes for the Montgomery, Hollenbach & Ward (*Political Analysis* 2012; `EBMAforecast::presidentialForecast`) presidential components used in this repo’s LFO stack, including Fair.

**Inventory / in-or-out status** (PS 2024 symposium + MHW): [`FORECASTING_2024_COLLECTION.md`](FORECASTING_2024_COLLECTION.md).  
**Combiner departures** (stacking vs EBMA WoC): [`us_implementation_departures.md`](us_implementation_departures.md).

| Component | Stack ID | Pipeline |
| --- | --- | --- |
| **Fair** | **M5** | `input/replication_papers/fair/` → `01_prepare_data.R`; LFO in `02_estimation.R`; helpers `R/fair_presidential.R` |
| **Abramowitz** | **M6** | `input/replication_papers/abramowitz/`; `R/abramowitz_time_for_change.R` |
| **Erikson & Wlezien** | **M7** | `input/replication_papers/erikson_wlezien/`; `R/erikson_wlezien_presidential.R` |
| **Hibbs** | **M8** | `input/replication_papers/hibbs/`; `R/hibbs_bread_peace.R` |
| **Campbell** | **M9** | `input/replication_papers/campbell/`; `R/campbell_trial_heat.R` |

**Related symposium models (not MHW):** Lewis-Beck & Tien (2025) is **M3** (`tien/`); it is *not* the 2008 PS “jobs model” vintage in EBMA.

**Target outcome for all stack models:** incumbent-party **two-party popular vote share** (`algara_dep_incumbent_party_twoparty_vote`). Original papers often report **in-party** or **Democratic** two-party share — map explicitly when merging (see [Fair DV mapping](#mapping-fairs-dv-to-our-dv)).

**Estimator:** Published equations are OLS. In the stacking pipeline all nine components are Bayesian Gaussian linear models via `brms` at each LFO fold. `EBMAforecast` only bundles **ex ante forecasts** 1952–2008 for validation (`input/data/mhw_ebma_presidential_forecasts_1952_2008.csv`), not raw covariates.

**MHW EBMA citation:** Montgomery, Hollenbach & Ward (2012). https://doi.org/10.1093/pan/mps002 · [EBMA GitHub](https://github.com/fhollenbach/EBMA) · [EBMAforecast](https://cran.r-project.org/package=EBMAforecast)

---

## 1. Fair — presidential vote equation (M5)

### Citations (use both)

BibTeX: [`references.bib`](references.bib) — keys `Fair2009`, `Fair2022d`.

| Role | Reference | Link |
|------|-----------|------|
| **Specification** | Fair, Ray C. (2009). “Presidential and Congressional Vote-Share Equations.” *American Journal of Political Science* 53(1): 55–72. | [Fair (2009) on fairmodel](https://fairmodel.econ.yale.edu/rayfair/pdf/2007a.htm) |
| **Coefficients & data (implementation)** | Fair, Ray C. (2022). “Presidential and Congressional Vote-Share Equations: November 2022 Update.” November 23, 2022. (Working paper; PDF `2022d`.) | [2022d PDF](https://fairmodel.econ.yale.edu/RAYFAIR/PDF/2022d.PDF) · [HTML summary](https://fairmodel.econ.yale.edu/rayfair/pdf/2022d.HTM) |

**How to cite in prose:** The presidential equation **specification** follows Fair (2009); **estimates and historical inputs** for replication and 2024-era extensions follow Fair (2022d), which re-estimates the unchanged post-1992 specification through the 2020 election using data as of November 21, 2022.

Fair (2022d) states explicitly that no specification changes were made relative to Fair (2009); four presidential observations were added (sample **1916–2020**, 27 elections). Appendix A of 2022d lists all data so results “can be duplicated.”

### Presidential equation (Table 2, Eq. 1 in Fair 2022d)

Dependent variable: **\(V_p\)** = Democratic share of the **two-party** presidential vote.

\[
V_p = 48.22 + 0.708\,G\!\cdot\!I - 0.606\,P\!\cdot\!I + 0.865\,Z\!\cdot\!I + 2.11\,DPER - 3.45\,DUR - 0.85\,I + 3.90\,WAR
\]

(OLS; \(SE \approx 3.01\); \(R^2 \approx 0.849\); \(N=27\). Coefficients from Fair 2022d Table 2.)

| Variable | Definition (short) |
|----------|-------------------|
| \(G\) | Growth rate of real per capita GDP, first three quarters of election year (annual rate) |
| \(P\) | \|GDP deflator growth\|, first 15 quarters of administration (special cases 1920, 1944, 1948) |
| \(Z\) | Quarters in first 15 of administration with real per capita GDP growth \(> 3.2\%\) (annualized) |
| \(I\) | \(+1\) if Democratic president at election, \(-1\) if Republican |
| \(DPER\) | Incumbent president running again (\(+1\) Dem, \(-1\) Rep, \(0\) otherwise) |
| \(DUR\) | Party tenure in White House (piecewise; see Fair 2022d Table 1) |
| \(WAR\) | 1 for 1918, 1920, 1942, 1944, 1946, 1948; else 0 |

House equations (\(V_c\), \(V_{cc}\)) in the same PDF are **out of scope** for the national incumbent-presidential stack.

### Fit with our stacking pipeline

The published Fair equation is linear OLS. In the U.S. stacking pipeline we re-estimate that specification as a Bayesian Gaussian linear model via `brms` at each LFO fold (same interface as M1–M4 and M6–M9), keeping `fair_I` numeric ±1 so interactions are products as in Fair (2009).

Requirements for stacking:

1. **Same outcome** as the other components: incumbent party two-party vote share (`algara_dep_incumbent_party_twoparty_vote` in `yearly_returns_and_covariates.csv`).
2. **Leave-future-out (LFO):** for holdout election \(e\), fit only on prior elections, predict \(e\).
3. **Log predictive density** of the realized vote for weighting in `03_post_estimation.R` (from `brms::log_lik` / posterior predictive draws).

#### Mapping Fair’s DV to our DV {#mapping-fairs-dv-to-our-dv}

Fair predicts **Democratic** two-party share \(V_p\). Our stack uses **incumbent-party** share \(Y\):

\[
Y = \begin{cases}
V_p & \text{if } I = +1 \text{ (Dem incumbent)} \\
100 - V_p & \text{if } I = -1 \text{ (Rep incumbent)}
\end{cases}
\]

Use the same party/incumbent coding when building covariates from Fair’s appendix.

#### LFO vs fixed 2022d coefficients

| Approach | Use when |
|----------|----------|
| **LFO re-estimation** (recommended for stacking) | Each holdout year: `brms` Gaussian linear model with Fair (2009) **variable definitions**, estimated on elections `< year`. Produces honest `lpd` comparable to the other eight components. |
| **Fixed Fair (2022d) coefficients** | Sanity check against Fair’s Table 3 / website; compare to `EBMAforecast` `Fair` column (1952–2008). Not a substitute for LFO unless you refit coefficients through \(e-1\) yourself. |

#### Sample overlap

- Fair (2022d) presidential sample: **1916–2020** (every four years).
- Current US merge: **1940–2024** presidential years in `01_prepare_data.R`.
- Overlap for stacking: **1940–2024** where all Fair covariates exist (after appendix merge).

`EBMAforecast::presidentialForecast` only has bundled **forecasts** through 2008, not covariates; validation against its `Fair` column is optional (MHW vintage may differ slightly from 2022d coefficients).

### Data source

- **Primary:** Appendix A in [Fair (2022d)](https://fairmodel.econ.yale.edu/RAYFAIR/PDF/2022d.PDF) (vote series, BEA/Balke–Gordon macro, constructed \(G,P,Z,I,DPER,DUR,WAR\)).
- **Website:** [fairmodel.econ.yale.edu](https://fairmodel.econ.yale.edu/) — later vote-equation pages may post updated machine-readable files; pin **2022d** for the replication cited in the paper.
- **Repo:** `app_us/input/replication_papers/fair/` (`atbl1.txt`, etc.; see folder `README.md`) → merged in `01_prepare_data.R` as `fair_*` columns.

### Pipeline keys

| Item | Value |
|------|--------|
| Internal key | `fair` |
| Display label | `M5 (Fair 2022)` |
| Estimator | `brms` Gaussian at each LFO fold in `02_estimation.R` |
| Standalone check | Optional local Fair diagnostics vs fixed 2022d coefficients (not part of the paper pipeline) |

---

## 2. Abramowitz — time-for-change (M6)

**Source (MHW / EBMA vintage):** Abramowitz, Alan I. (2008). “Forecasting the 2008 Presidential Election with the Time-for-Change Model.” *PS* 41(4): 697–701. https://doi.org/10.1017/S1049096508081249

**Dependent variable:** incumbent (in-) party share of the **major-party** (two-party) popular vote (%).

### OLS equation (Table 5; sample 1948–2004)

\[
V = 51.417 + 0.109 \cdot \text{JUNEAPP} + 0.604 \cdot \text{Q2GDP} - 4.265 \cdot \text{TERM}
\]

| Coef. | SE | Notes |
| --- | ---: | --- |
| Constant | 51.417 | (0.835) |
| JUNEAPP | 0.109 | (0.021) |
| Q2GDP | 0.604 | (0.115) |
| TERM | −4.265 | (1.013) |

\(R^2 \approx 0.92\), SEE \(\approx 1.78\) (Table 5).

### Covariates

| Symbol | Definition | Timing / source |
| --- | --- | --- |
| **JUNEAPP** | **Net** presidential approval: approval % − disapproval % | Final **June** Gallup poll closest to mid-year (paper: e.g. July 10–13 window for 2008) |
| **Q2GDP** | Real GDP growth, **annualized** % | **First two quarters** of election year (BEA; August preliminary release used for ex ante forecasts) |
| **TERM** | Time-for-change dummy | **1** if incumbent party seeks **2nd+** consecutive White House term; **0** if 1st term only |
| **INC** (optional) | Incumbent president running | Used in extended models (Table 3); **not** in Table 5 forecast equation |

### How this repo compiles data (M6)

| Symbol | Pipeline column | Source / rule |
| --- | --- | --- |
| JUNEAPP | `abramowitz_juneapp` | UCSB Gallup approval tables → net approve − disapprove; poll **end date** closest to **15 July** in election year (`ucsb_cache/`) |
| Q2GDP | `abramowitz_q2gdp` | FRED `A191RL1Q225SBEA` (Q2, annual rate); `fred_A191RL1Q225SBEA.csv` |
| TERM | `abramowitz_term` | Incumbent **party** tenure ≥2 elections (`algara_dem_incumbent_party`) |

Full provenance and examples: [`../input/replication_papers/abramowitz/README.md`](../input/replication_papers/abramowitz/README.md).

### Implementation notes

- Open-seat years: no running incumbent; **TERM** still codes party tenure (2008 = second-term Republican hold → TERM = 1).
- Pre-1948: Abramowitz uses annual GDP + incumbency without approval (Table 3); stack LFO for M6 uses approval from **1948** onward (complete covariates), which can shorten complete-case stacking years vs M1–M5.
- Re-estimate all coefficients in LFO; fixed Table 5 coeffs are reference only (`abramowitz_fixed_predict()`).
- **Minor discrepancies** vs the 2008 paper or `EBMAforecast` ex ante series are expected: we use **automated public series** (UCSB + current FRED vintage), not the author’s hand-picked June poll or August preliminary GDP. That explains small MAE gaps vs Table 5 when holding fixed coefficients (e.g. 2008 JUNEAPP −30 in paper vs our UCSB rule; Q2GDP 3.3% vs FRED 2.4%).

---

## 3. Campbell — trial-heat + economy (M9)

**Source (MHW / EBMA vintage):** Campbell, James E. (2008). “The Trial-Heat Forecast of the 2008 Presidential Vote…” *PS* 41(4): 697–701. https://doi.org/10.1017/S1049096508081158

**Dependent variable:** **in-party** (incumbent-party) two-party popular vote (%).

### OLS equation (early-September specification)

The 2008 article applies the **Labor Day / early-September** trial-heat model (Campbell & Wink 1990; updated for GDP). A closely related **published** form (Campbell 1996, footnote; second-quarter **GNP** vintage) is:

\[
V = 24.02 + 0.53 \cdot \text{TRIALHEAT} + 2.07 \cdot \text{Q2GDP}
\]

The 2008 symposium piece uses **GDP** (not GNP) and may re-estimate slopes on 1952–2004; **transcribe coefficients from the 2008 PDF tables** before locking replication. Trial-heat coefficient is often \(\approx 0.5\)–\(0.56\); economy \(\approx 2.0\)–\(2.2\) (pp vote per pp GDP growth).

### Covariates

| Symbol | Definition | Timing / source |
| --- | --- | --- |
| **TRIALHEAT** | In-party candidate % in **two-party** trial-heat poll | **Early September** (Labor Day week) Gallup-style “if the election were held today…” |
| **Q2GDP** | **Second-quarter** real GDP growth (%) | BEA, election year (July *Survey of Current Business* release for ex ante use) |

### Poll construction

- Split third-party respondents (Campbell: often **even allocation** to major parties) to form two-party shares.
- Model is oriented to **in-party**; for open seats, “in-party” = party holding the White House.

### Implementation notes

- 2008 ex ante example (paper): McCain +5 pp trial heat, Q2 GDP +3.3% → forecast \(\approx 52.7\)% Republican two-party (open-seat; in-party = GOP).
- Alternative specs (July approval, personal incumbency dummies) are discussed but **not** the core bivariate model.
- LFO: refit on expanding window; compare to `EBMAforecast::presidentialForecast$Campbell`.
- Folder details: [`../input/replication_papers/campbell/README.md`](../input/replication_papers/campbell/README.md).

---

## 4. Erikson & Wlezien — leading indicators + polls (EWT2C2) (M7)

**Source (MHW / EBMA vintage):** Erikson, Robert S. & Christopher Wlezien (2008). “Leading Economic Indicators, the Polls, and the Presidential Vote.” *PS* 41(4): 703–707. https://doi.org/10.1017/S1049096508081237

**EBMA column name:** `EWT2C2` = **Table 2, column 2** in that article.

**Dependent variable:** incumbent-party (in-party) **two-party** vote (%).

### OLS equation (structure)

\[
V = \alpha + \beta_1 \cdot \text{NIPA} + \beta_2 \cdot \text{POLL}
\]

**Coefficients \((\alpha, \beta_1, \beta_2)\):** copy from **Table 2, model (2)** in the 2008 *PS* article (not reproduced here — paywalled PDF). Later E&W forecasts use the same logic with updated data (e.g. 2012: cumulated **leading economic indicators** through election-year Q1 + **July** trial-heat; https://doi.org/10.1017/S1049096512000554).

### Covariates (2008 “EWT2C2”)

| Symbol | Definition | Timing / source |
| --- | --- | --- |
| **NIPA** | **Cumulated, weighted** index of **leading economic indicators** (LEI) over the presidential term / pre-election window | Constructed from NBER/Commerce LEI components per E&W (see also *The Timeline of Presidential Elections*, Chicago 2012, ch. on fundamentals) |
| **POLL** | In-party share in national **trial-heat** polls | Symposium timing: poll reading aligned with other 2008 models (trial-heat near Labor Day / early fall) |

### How to get covariate data

**Best public source found:** Erikson & Wlezien (2020) Harvard Dataverse — **doi:[10.7910/DVN/UQ2BCG](https://doi.org/10.7910/DVN/UQ2BCG)** — file `EriksonWlezienPS.tab` (bundled under `input/replication_papers/erikson_wlezien/`). Contains incumbent-party vote, trial-heat polls by **cycle** quarter, and pre-built cumulated LEI (`Fcumpt8pclei2020` + lags). See folder `README.md` and `R/erikson_wlezien_presidential.R`.

Raw Conference Board LEI levels are **not** in that deposit; rebuilding `NIPA`/LEI from FRED/CB requires Erikson & Wlezien’s weighted cumulation rules (*Timeline of Presidential Elections*, 2012).

### Implementation notes

- LEI construction is the heavy lift; E&W emphasize **early** macro readings that predict late-year economy.
- Do **not** confuse with Tien & Lewis-Beck (2025) `julypop` + `gnpchan` (M3) — different data vintage and equation.
- Validate against `presidentialForecast$EWT2C2` for 1952–2008 after coding.

---

## 5. Hibbs — bread & peace (M8)

**Source (MHW / EBMA vintage):** Hibbs, Douglas A. Jr. (2000). “Bread and Peace Voting in U.S. Presidential Elections.” *Public Choice* 104: 149–180. https://doi.org/10.1023/A:1005292312412  
2008 forecast update: Hibbs (2008). “Implications of the ‘bread and peace’ model for the 2008 US presidential election.” *Public Choice* 137: 1–10. https://doi.org/10.1007/s11127-008-9333-7

**Dependent variable:** incumbent-party **two-party** vote (%). (Hibbs often labels Republican share in-sample; convert to incumbent-party for the stack.)

### OLS equation (Table 1, *Public Choice* 2000 — transcribe SEs from PDF)

\[
V = \beta_0 + \beta_1 \cdot \text{Popw16p} + \beta_2 \cdot \text{FATALS}
\]

Published point estimates (Table 1; postwar sample):

| Term | Coef. (approx.) | Definition |
| --- | ---: | --- |
| \(\beta_0\) | **47.3** | Intercept |
| \(\beta_1\) | **+3.3** | Weighted income growth (see below) |
| \(\beta_2\) | **−0.11** | Military fatalities (see below) |

Confirm exact digits and sample years in the journal PDF before production LFO.

### Covariates

| Symbol | Definition | Timing / source |
| --- | --- | --- |
| **Popw16p** | **Weighted-average** growth rate of **real disposable personal income per capita** over the presidential term | Quarterly DPI from BEA/NIPA; weights put **more mass on quarters closer to the election** (Hibbs “bread”; see Hibbs site / 2000 paper for weight formula) |
| **FATALS** | Cumulative U.S. **killed in action** from **unprovoked** foreign wars | Korean War + Vietnam (2000 paper); 2008 update adds **Iraq** fatalities for forecasts after 2003 |

### How this repo compiles data (M8)

| Symbol | Pipeline column | Source / rule |
| --- | --- | --- |
| Popw16p | `hibbs_popw16p` | `hibbs_election_covariates.csv` (Hibbs 2007 Table A1 + ROS growth through 2012) + FRED for 2016/2020/2024 |
| FATALS | `hibbs_fatalities_thousands` | Same CSV (1000s); 2008 OIF cumulative from DoD |

See [`../input/replication_papers/hibbs/README.md`](../input/replication_papers/hibbs/README.md).

### Implementation notes

- 1952 & 1968 are often outliers (high war casualties despite income growth).
- Hibbs (2008) discusses Iraq KIA thresholds; extend fatality series for 2004+ if replicating beyond EBMA bundle.
- FiveThirtyEight discussion of long-sample sensitivity: https://archive.nytimes.com/fivethirtyeight.blogs.nytimes.com/2011/06/03/what-do-economic-models-really-tell-us-about-elections/
- Compare LFO output to `presidentialForecast$Hibbs`.

---

## Data checklist (shared)

| Need | Fair | Abramowitz | Campbell | Erikson–Wlezien | Hibbs |
| --- | --- | --- | --- | --- | --- |
| Presidential vote (two-party) | ✓ (Dem → incumbent map) | ✓ | ✓ | ✓ | ✓ |
| Gallup approval / trial-heat | — | June net approval | Early Sept trial-heat | Trial-heat | — |
| GDP / GNP / DPI / Fair \(G,P,Z\) | \(G,P,Z\) + tenure | Q2 GDP (BEA) | Q2 GDP | LEI / NIPA index | Weighted DPI growth |
| War casualties / WAR | Fair `WAR` dummies | — | — | — | KIA cumulative |
| Party of incumbent | Fair `I` | ✓ (TERM) | ✓ (in-party) | ✓ | ✓ |

**Repo layout:** All five MHW components are under `replication_papers/` with LFO in `02_estimation.R` (**M5–M9**).

---

## Related files

- Unified symposium + MHW table: [`FORECASTING_2024_COLLECTION.md`](FORECASTING_2024_COLLECTION.md)
- EBMA forecast bundle: `input/data/mhw_ebma_presidential_forecasts_1952_2008.csv`
- Per-folder data notes: `input/replication_papers/{fair,abramowitz,campbell,erikson_wlezien,hibbs}/README.md`
