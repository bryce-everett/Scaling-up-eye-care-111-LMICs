# Eye Care Investment Case — 111 LMICs

Replication package for:

**Wong B, Hennessy J, Stern J, Everett B, et al. "Impacts, costs and
return-on-investment of scaling up eye care in 111 low- and middle-income
countries: a modelling study."** (under review).

Corresponding author: Brad Wong (brad@mettalytics.com)

---

## Summary

This package reproduces the integrated, population-based static decision-tree
model used to estimate the health and socio-economic impacts of scaling up six
eye care interventions across 111 LMICs over 2026–2030, together with the
one-way, probabilistic, structural-scenario and cost-transfer sensitivity
analyses reported in the manuscript and SI Appendix.

Every script is run from the `code/` folder, reads its inputs from `data/` and
writes to `results/`.

---

## Layout

| Folder | Contents |
|---|---|
| `code/` | The R scripts, this file, and `run`, a shell script that runs `run_CO.R` |
| `data/` | All input files (see "Data files") |
| `results/` | Everything the scripts write (see "Outputs") |

Each script locates the data folder at start-up (`DATA_DIR`): `../data`
relative to the working directory when it exists, otherwise the working
directory itself, so the scripts also run from a flat folder containing both
code and data. Results go to `../results` when that folder exists, otherwise to
a local `results/` folder that is created on first use.

---

## Quick start

From the `code/` folder, run `Rscript run_CO.R` (or `./run`). This:

1. Runs the deterministic model (`IC_Model_final_CO.R`) and writes
   `IC_Model_results.xlsx` to `results/` (~2–3 min).
2. Runs the probabilistic sensitivity analysis (`PSA_IC_FullRerun_CO.R`) at
   **10 iterations** as a check that the PSA code runs (~2–5 min).

The manuscript PSA (10,000 iterations, seed 12345) takes approximately 17–20
hours on a 10-core machine, so its complete output is bundled in `data/`
(`PSA_Results_Comprehensive_10k.xlsx` and
`PSA_Results_Comprehensive_10k_Summary.xlsx`). Every published uncertainty
interval, and Figure S5, can be verified against that file without re-running
the PSA (`supplementary_tables_figures_CO.R` reads it directly). The
10-iteration PSA shows that the PSA code runs end to end on the bundled inputs.
Its output (`results/PSA_Results_Comprehensive.xlsx`) will not match the
published intervals.

To regenerate the manuscript PSA, set `PSA_ITERATIONS <- 10000` at the top of
`run_CO.R` (and `PSA_CORES` to the cores available). Set `PSA_ITERATIONS <- 0`
to skip the PSA.

To regenerate **everything else in the paper** (one-way sensitivity analysis,
structural scenarios, cost-transfer validation and scenarios, supplementary
tables and figures, BCR decomposition figure) from the same entry point, set
`RUN_FULL_SUITE <- TRUE` in `run_CO.R`. This runs the five scripts marked in
the script map below, each in its own R process, after the model and PSA.
Allow roughly 3–4 hours on a 10-core machine (the PSA excluded). The default is
`FALSE`, so the quick start completes in minutes.

---

## Script map

Each script is standalone (each sources the model itself where needed) and is
run from the `code/` folder, e.g. `Rscript structural_scenarios_CO.R`. Table,
figure and section numbers refer to the SI Appendix.

| Script | What it reproduces | Runtime |
|---|---|---|
| `run_CO.R` | Entry point: deterministic model + 10-iteration PSA; with `RUN_FULL_SUITE <- TRUE`, also the five scripts marked * | ~5–8 min (3–4 h with the full suite) |
| `IC_Model_final_CO.R` | Deterministic model. All point estimates: headline results, Tables 1–3 of the manuscript, by-cause reductions, annual time series, country-level results | ~2–3 min |
| `PSA_IC_FullRerun_CO.R` | Probabilistic sensitivity analysis (section 4.1, Table S24). At 10,000 iterations reproduces every 95% uncertainty interval in the manuscript | ~17–20 h at 10,000 iterations |
| `OWSA_CO.R` * | One-way sensitivity analysis (section 4.2, Table S25, Figures S6 and S7); 106 model runs in parallel | ~30–40 min |
| `structural_scenarios_CO.R` * | Structural scenario analysis (section 4.3): benefit-category exclusions, lower uptake and adherence, discount rates, LIC packages (Figure S8), fixed-capacity, half-pace and secular-improvement baselines (Table S26), region- and income-group trajectories (Figures S9 and S10), screening sensitivity and specificity (Table S27). These are the rows of Table S28 except the cost-transfer scenarios | ~75–90 min |
| `cost_transfer_scenarios_CO.R` * | Cost-transfer validation and scenarios (sections 3.6.1–3.6.4 and 4.3.9): source composition (Table S19), exploratory regressions (Table S20), leave-one-country-out validation (Table S21), provider bootstrap (Tables S22 and S23), and the eleven alternative-transfer scenario BCRs | ~60–75 min |
| `supplementary_tables_figures_CO.R` * | Country tables S29–S34; Figure S5 (BCR CDF, from the bundled 10,000-iteration PSA); Figure S12 (BCR heatmap); Figures S2 and S3 (meta-analysis forest plots); the persistence-relaxation check (section 1.3.4); the disability-weight demonstration (section 2.11) | ~5 min |
| `BCR_decomposition_figure_CO.R` * | Figure S11 (BCR decomposition by benefit category and by intervention) | ~3 min |
| `uptake_plumbing_check_CO.R` | Parameter check: confirms that the priority-specific adult near-vision uptake parameters (`params$CHW_NR_NVL_uptake`) and the CHW scale-up rule (`chw_per_pop40`) reach the model and move its outcomes, and that the base case reproduces the published headline. Writes `Uptake_plumbing_check.xlsx` and stops on failure | ~10 min |
| `provider_uptake_check_CO.R` | Region-specific uptake check (section 4.3.3): repositions every uptake parameter at the regional incentive scores recomputed from the anonymised provider summary (`data/provider_incentive_summary.csv`) and recombines country-level results by region. Writes `Provider_uptake_check.xlsx` | ~10 min |
| `LIC_package_figure_CO.R` | Figure S8 (sourced by `structural_scenarios_CO.R`; not run directly) | ~5 sec |
| `cost_transfer_scenarios_stageB_body_CO.R`, `cost_transfer_scenarios_stageD_body_CO.R` | Stages sourced by `cost_transfer_scenarios_CO.R`; not run directly | ~5 sec |

---

## Outputs (`results/`)

| File | Contents |
|---|---|
| `IC_Model_results.xlsx` | Deterministic point estimates. Sheets: Headline_Summary, Table1A_Economic_Benefits, Table1B_Costs_by_Intervention, Table1C_Social_Impacts, VI_Cases_Averted_by_Cause, Annual_Time_Series, Country_BCR, Country_Costs, VI_Prevalence_Country, Benefits_by_Age_Global, Benefits_by_Age_Country |
| `PSA_Results_Comprehensive.xlsx` (+`_Summary`) | PSA output (10 iterations when run from the quick start). The copy included in this package is the manuscript 10,000-iteration run, identical to `data/PSA_Results_Comprehensive_10k.xlsx` |
| `OWSA/owsa_summary.xlsx`, `OWSA/owsa_threshold_analysis.xlsx`, `OWSA/tornado_*.png`, `OWSA/threshold_analysis.png` | One-way sensitivity analysis tables and the panels of Figures S6 and S7 (the folder also holds per-outcome `owsa_*.csv`, `owsa_results.rds` and `owsa_config.rds`) |
| `OWSA/owsa_parameter_activity.xlsx` | Parameter-activity check: relative swing of every OWSA parameter on every tracked outcome. A parameter that moves no outcome is flagged INERT and a warning is printed |
| `Uptake_plumbing_check.xlsx` | Output of `uptake_plumbing_check_CO.R` (runs and pass/fail checks) |
| `Provider_uptake_check.xlsx` | Regional-uptake check (section 4.3.3): headline and sensitivity BCRs, by-region results, the regional scores and the country-level summary used |
| `Structural_scenarios_benefits.xlsx` | Scenario BCR table (rows of Table S28 except the cost-transfer scenarios; sheet `scenarios`), plus the alternative-baseline diagnostics (`alternative_baselines`: 2030 counterfactual and with-investment burden by condition, cases averted, benefits, costs, BCR, and each relative to the base case), multiplier summaries (`baseline_multipliers`), any coverage-cap adjustments (`baseline_clamping`) and the full country × condition multiplier tables passed to the model for each alternative baseline (`prev_mult_*`) |
| `Supp_surgical_constraint_by_baseline.xlsx` | Table S26 (cataract surgical capacity constraint by baseline) |
| `Screening_sensitivity_scenarios.xlsx` | Table S27 (screening sensitivity and specificity scenarios) |
| `Cost_transfer_scenarios_results.xlsx` | Inputs to Tables S19–S23 and the section 4.3.9 scenario BCRs (sheets: scenario_BCRs, regression_diag/coefs, LOOCV_comparison, bootstrap_BCR, bootstrap ratio/component CIs, unit_costs_country/regional/income, cost_source_categories, anchor_ratios_base, anchors_income_group). Written when `cost_transfer_scenarios_CO.R` is run |
| `SM_country_tables_S5.xlsx` | Tables S29–S34 (sheets `Table_S5_1` to `Table_S5_6`, in that order; full precision, the published tables are these values rounded) |
| `BCR_CDF.xlsx`, `Figure_BCR_CDF.png` | Figure S5 and its input |
| `heatmap_BCR.xlsx`, `Figure_BCR_heatmap.png` | Figure S12 and its input |
| `Figure_MA_productivity.png`, `Figure_MA_learning.png` | Figures S2 and S3 |
| `Figure_BCR_decomposition.{pdf,png,svg}` | Figure S11 |
| `Figure_LIC_package_BCR.{pdf,png,svg}` | Figure S8 |
| `Figure_prevalence_trend_region.*`, `Figure_prevalence_trend_income.*` | Figures S9 and S10 |
| `Persistence_check.xlsx` | Persistence-relaxation check, section 1.3.4 (278.5M → 273.2M cases averted) |
| `DW_demonstration.xlsx` | Disability-weight demonstration, section 2.11: benefits and BCR when the employment, occupational productivity and learning effects are set to the GBD 2013 disability weights (US$191.5B → US$38.9B; BCR 28.2 → 5.7, or 3.6 without caregiving). Sheets `summary`, `disability_weights`, `child_severity_mix`, `by_country` |
| `ctf_cache/` | Stage caches for the cost-transfer script (delete to force a full re-run) |
| `bootstrap_draws_precomputed.rds` | Written only if the confidential provider-level file is present (see "Confidential data"). Otherwise the bundled copy in `data/` is used and nothing is written |

---

## Data files

All data files needed to run the model and the sensitivity analyses are in
`data/`, with one exception noted under "Confidential data" below. Provenance
and terms:

| Source | Files | Terms |
|---|---|---|
| Vision Loss Expert Group (VLEG) / IHME GBD 2020 | `cause_*.xlsx`, `env_*.xlsx`, `VI_prev_2020_n.xlsx`, `VI_prev_2020_rate.xlsx`, `VI_totprev_20_n.xlsx`, `VI_totprev_20_rate.xlsx`, `VI_comb_prev_20_n.xlsx`, `VI_comb_totprev_20_n.xlsx` | Disaggregated VLEG estimates, included in full. Public aggregate estimates: IHME GBD Compare tool (https://vizhub.healthdata.org/gbd-compare). |
| UN World Population Prospects 2024 | `UN_pop_25.xlsx`–`UN_pop_30.xlsx`, `population_1yr_UN.xlsx`, `life_expectancy_UN.xlsx`, `life_exp_60.xlsx` | Publicly available (https://population.un.org/wpp). |
| World Bank WDI | `WDI_*.xlsx`, `GDP_*.xlsx`, `GDPpc_*.xlsx`, `GNI_*.xlsx`, `EPR_*.xlsx`, `population_percentages_WDI.xlsx`, `country_classifications.xlsx`, `country_codes.xlsx` | Publicly available (https://databank.worldbank.org/source/world-development-indicators). |
| IIASA Shared Socioeconomic Pathways | `growth_proj_SSP.xlsx` | Publicly available (https://tntcat.iiasa.ac.at/sspdb). |
| IAPB Vision Atlas | `32_Ophthalmologists.xlsx`, `33_Optometrists.xlsx`, `47_surgical_rate.xlsx`, `eREC_table_updated.xlsx`, `eCSC_quality_gap_26.xlsx`, `eCSC_CSC_table.xlsx` | Publicly available (https://www.iapb.org/learn/vision-atlas). Effective coverage estimates: Bourne et al. (2025), McCormick et al. (2026). `eCSC_CSC_table.xlsx` holds country-level effective cataract surgical coverage from population-based surveys, used by `structural_scenarios_CO.R` for the fixed-capacity alternative baseline. |
| WHO-CHOICE | `WHOC_*.csv` (point estimates used by the model); `WHOCHOICE_2021_unit_costs_with_95UI.csv` (published 2021 tables with 95% uncertainty intervals, used by `cost_transfer_scenarios_CO.R` for the WHO-CHOICE-bound scenarios) | Publicly available (https://www.who.int/teams/health-systems-governance-and-financing/economic-analysis/costing-and-technical-efficiency/who-choice). |
| WHO Mortality / Road Safety | `traffic_mortality_per100K_WHO.xls` | Publicly available (WHO Global Status Report on Road Safety). |
| GBD 2019 — Road Injury | `road_mort_*.xlsx`, `road_incidence_*.xlsx`, `road_cause.xlsx`, `road_occ_risk.xlsx`, `inj_ratio.xlsx`, `allcause_mort_*.xlsx` | Publicly available (https://vizhub.healthdata.org/gbd-compare). |
| GBD 2023 — vision-impairment prevalence trends | `GBD_prevalence_WB_trends.xlsx` | Age-standardised prevalence rates 2010–2023 for World Bank regions and income groups (IHME 2024, https://vizhub.healthdata.org/gbd-results). Used by `structural_scenarios_CO.R` for the region- and income-group trajectory baselines. |
| Piyasena et al. 2021 (driver VI prevalence) | `SR_VI_prev_extraction.xlsx`, `VI_prev_rate_m_SR.xlsx`, `driverprev_*.xlsx`, `avg_driverprev.xlsx` | Derived from a published systematic review. |
| Montenegro & Patrinos 2014 — returns to education | `edu_return.csv`, `edu_return_sd.xlsx` | World Bank Policy Research Working Paper 7020 (publicly available). |
| Other educational inputs | `enroll_rates.csv`, `disc_prim_sec_rates.xlsx`, `env_edu_*.xlsx` | Compiled from UNESCO Institute for Statistics and Glewwe et al. benchmarks. |
| Primary costing data (55 providers, 25 LMICs) | `master_UC.xlsx` (modelled country-level unit costs), `costing_country_weighted_averages.xlsx` (country-level weighted-average service volumes and equipment/consumables costs), `opto_training_cost.xlsx`, `ophth_edu_cost.xlsx` | Collected by the study team under data-sharing agreements with provider organisations. Country-level aggregate values only; no provider-level or identifying information. |
| Study PSA output (reference) | `PSA_Results_Comprehensive_10k.xlsx`, `PSA_Results_Comprehensive_10k_Summary.xlsx` | Generated by `PSA_IC_FullRerun_CO.R` (10,000 iterations, seed 12345). Bundled so the published uncertainty intervals and Figure S5 can be verified without a multi-hour run. |
| Provider incentive survey (anonymised summary) | `provider_incentive_summary.csv` | Country-level summary of a survey of partner hospitals of a large eye-care provider network on four demand-side incentives (surgery subsidised; transport or cash support reaching the community-screening population; counselling beyond basic advising; spectacles subsidised): anonymised country ID, World Bank region, number of hospitals scored, the four indicator means (rounded to 4 d.p.) and the mean incentive score (computed from unrounded hospital scores, 6 d.p.). Hospital-level responses are proprietary and are not distributed. The regional scores used in section 4.3.3 are recomputed from this summary by `provider_uptake_check_CO.R`. |
| Provider-bootstrap replicates (reference) | `bootstrap_draws_precomputed.rds` | Generated by the seeded resampling step in `cost_transfer_scenarios_stageB_body_CO.R`; see "Confidential data" below. |

### Confidential data

Individual provider-level cost data were collected under assurances of
confidentiality and are not distributed (see the manuscript's Data, Materials,
and Software Availability statement). Anonymised provider characteristics are
reported in SI Appendix, Table S12. One analysis step, the provider-level
bootstrap resampling in SI Appendix, section 3.6.4, requires that file. The
package therefore includes the output of that step
(`data/bootstrap_draws_precomputed.rds`: the 1,000 seeded replicate
statistics), from which every downstream computation, check and table
(including Tables S22 and S23 and the bootstrap BCR interval 21.4–31.5)
reproduces identically. Editors or reviewers requiring the underlying
provider-level file can contact the corresponding author.

---

## Licence

**Code** in this package is released under the **MIT License**.

**Data** generated by the study team — the modelled unit costs and costing
extracts (`master_UC.xlsx`, `costing_country_weighted_averages.xlsx`,
`opto_training_cost.xlsx`, `ophth_edu_cost.xlsx`), the derived driver-prevalence
and educational inputs, the bundled PSA output and the provider-bootstrap
replicates — are released under the **Creative Commons Attribution-NonCommercial
4.0 International License (CC BY-NC 4.0)**. These files may be shared and
adapted for non-commercial purposes with attribution to the study. Commercial
use requires the permission of the corresponding author.

**Third-party data** in `data/` (VLEG/IHME GBD, UN World Population Prospects,
World Bank WDI, IIASA SSP, IAPB Vision Atlas, WHO-CHOICE, WHO road-safety and
GBD road-injury estimates, Montenegro & Patrinos) remain subject to their
original providers' terms of use, as listed in the data table above. Neither
the MIT License nor the CC BY-NC 4.0 License grants rights to those data beyond
what each provider permits. Anyone intending to redistribute or reuse them
should consult the original source.

---

## R environment

R 4.5.2 with the following packages:

- Model + PSA: dplyr, tidyr, tibble, readr, stringr, purrr, ggplot2, tidyselect,
  readxl, writexl, gtools, nleqslv, doParallel, foreach
- Sensitivity, scenario and figure scripts additionally:
  scales, meta, forestplot, patchwork, ragg, svglite, countrycode,
  rnaturalearth, rnaturalearthdata, sf, showtext, jsonlite

The quick-start PSA uses 2 cores. Run directly, the PSA and OWSA use up to 10
cores (`parallel::detectCores() - 1` if fewer are available). Runtimes above
assume a 10-core machine.

---

## Contact

Bryce Everett, Mettalytics — bryce.everett@mettalytics.com (technical questions)
Brad Wong, Seva Foundation / Mettalytics — brad@mettalytics.com (corresponding author)
