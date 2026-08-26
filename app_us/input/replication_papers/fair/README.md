# Fair (2022d) appendix data

Spec, citations, and DV mapping for the LFO stack: [`../../docs/mhw_ebma_component_models_scope.md`](../../docs/mhw_ebma_component_models_scope.md) §1.

Raw exports: `atbl1.txt` (presidential + midterm blocks), `atbl2.txt` (quarterly macro).

## 2024 presidential row (`atbl1.txt`)

Added from [Fair (2024 ex post)](https://fairmodel.econ.yale.edu/vote2020/indeane2.htm) (Oct 30, 2024 inputs with realized economics; VP updated Dec 12, 2024).

| Variable | Value | Notes |
|----------|-------|--------|
| **VP** | 49.250 | Democratic **two-party** share (Harris). Not 48.23% (that is Harris’s share of *all* votes). |
| **I** | 1 | Democratic president at election (Biden). |
| **DPER** | 0 | Harris was not the incumbent president running again. |
| **DUR** | 0.00 | Democrats had only **one** consecutive term in the White House (Fair 2022d §6; **not** 1). |
| **WAR** | 0 | |
| **G** | 1.970 | Real per-capita GDP growth, election-year Q1–Q3 (annual rate). |
| **P** | 4.540 | \|GDP deflator growth\|, first 15 quarters of Biden admin (2021.1–2024.3). |
| **Z** | 4 | Quarters in those 15 with real per-capita GDP growth > 3.2% (annualized). |

Fair’s Nov 2022 **forecast** (Biden running, `DPER = 1`) used **G = 1.70, P = 4.83, Z = 3** — do not mix with the ex-post 2024 row above.

## GCC, PCC, ZCC — not for 2024 president

`GCC`, `PCC`, `ZCC` (and midterm `VCC`) are for the **House / midterm** equation. The presidential block only needs **G, P, Z**. The midterm block in `atbl1.txt` still ends at **2022**; a **2026** midterm row would need those when you extend the congressional side.

## `atbl2.txt` still ends at 2022.3

To **recompute** G, P, Z from raw data (instead of taking Fair’s website values), extend quarterly **Y, X, POP** through **2024.3**, then apply Fair (2022d) Table 1 / Appendix A formulas. BEA series must match Fair’s vintage (chained 2012 dollars in the 2022d appendix); FRED `GDPC1` alone will not match exactly.

Until `atbl2` is extended, use the **G, P, Z** in the 2024 row of `atbl1.txt` as the implementation values aligned with Fair’s Oct 2024 update.

## LFO in the stacking pipeline

Fair enters the main stack via `01_prepare_data.R` → `02_estimation.R` (internal key `fair`, display **M5**). See [`../../docs/mhw_ebma_component_models_scope.md`](../../docs/mhw_ebma_component_models_scope.md) §1 for the DV mapping and equation.
