# Stage D — assemble the results workbook from stages A-C

# Body sourced by cost_transfer_scenarios_CO.R
suppressPackageStartupMessages({ library(dplyr); library(writexl) })

lab <- c(
  base = "Published central case: regional WHO-CHOICE anchoring (as in the manuscript)",
  f0r  = "Regional anchoring, re-derived with documented country-volume weights (construction check)",
  f1   = "Income-group (instead of regional) WHO-CHOICE anchoring of clinical workforce",
  f1b  = "Income-group anchoring + income-group equipment/consumables averages",
  f2   = "Regression transfer: log clinWF ~ log GDP per capita + service FE (Duan smearing)",
  f3   = "Regression transfer: log clinWF ~ log WHO-CHOICE outpatient cost + service FE (smearing)",
  f4a  = "WHO-CHOICE 95% LOW series, consistently swapped (anchors recalibrated on same series)",
  f5a  = "WHO-CHOICE 95% HIGH series, consistently swapped (anchors recalibrated)",
  f4b  = "WHO-CHOICE 95% LOW bound applied to every country's value, anchors held central (uncorrelated worst case)",
  f5b  = "WHO-CHOICE 95% HIGH bound applied to every country's value, anchors held central (uncorrelated worst case)",
  f6   = "Inpatient bed-day (instead of outpatient) WHO-CHOICE variation for cataract surgery",
  f7   = "Surveyed countries keep their own primary-data workforce costs (no regional smoothing)")

# deltas computed from UNROUNDED BCRs; rounding applied afterwards for display
scen <- C %>%
  mutate(label = lab[scenario],
         cost_bn = cost / 1e9,
         delta_cost_pct = 100 * (cost / C$cost[C$scenario == "base"] - 1),
         delta_BCR_pct  = 100 * (BCR  / C$BCR[C$scenario == "base"]  - 1),
         BCR = round(BCR, 2)) %>%
  select(scenario, label, cost_bn, BCR, delta_cost_pct, delta_BCR_pct, lin_rel_err)

sheets <- list(
  "scenario_BCRs"          = scen,
  "regression_diag"        = B$reg_diag,
  "regression_coefs"       = bind_rows(B$coef_gdp, B$coef_whoc),
  "LOOCV_comparison"       = B$loo_tab,
  "bootstrap_BCR"          = B$boot_bcr,
  "bootstrap_ratio_CIs"    = B$bs_sum,
  "bootstrap_component_CIs" = B$comp_ci,
  "unit_costs_country"     = B$uc_country,
  "unit_costs_regional"    = B$uc_regional,
  "unit_costs_income"      = B$uc_income,
  "cost_source_categories" = B$src_tot,
  "anchor_ratios_base"     = B$rat,
  "anchors_income_group"   = B$anch_inc
)
write_xlsx(sheets, file.path(results_dir, "Cost_transfer_scenarios_results.xlsx"))

# compact JSON summary for the .docx builder
j <- list(
  base = list(ben = A$base$ben, cost = A$base$cost, bcr = A$base$ben / A$base$cost),
  scenarios = C, loo = B$loo_tab, reg = B$reg_diag, boot = B$boot_bcr,
  src = B$src_tot, frac_missing_ci = B$frac_missing_ci, n_clip = B$n_clip,
  unmatched = B$unmatched_wc)
writeLines(jsonlite::toJSON(j, dataframe = "rows", auto_unbox = TRUE, digits = 10),
           file.path(CACHE, "results_summary.json"))
