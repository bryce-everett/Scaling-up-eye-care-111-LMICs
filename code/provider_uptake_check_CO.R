# =============================================================================
# Region-specific uptake check from provider incentive data (SI Appendix, section 4.3.3)
# =============================================================================
#
# Partner hospitals of a large eye-care provider network were surveyed on four
# demand-side incentives (surgery subsidised; transport or cash support
# reaching the community-screening population; counselling beyond basic
# advising; spectacles subsidised). Each hospital scores the mean of the four
# indicators (0-1). Hospital-level responses are proprietary and are not
# distributed; the replication package includes an anonymised country-level
# summary (data/provider_incentive_summary.csv: anonymised country ID, World Bank
# region, number of hospitals scored, the four indicator means and the mean
# score), from which the regional scores are recomputed here as
# hospital-weighted means:
#
#   South Asia                       -> World Bank region "South Asia"
#   Sub-Saharan Africa               -> World Bank region "Sub-Saharan Africa"
#   Pooled, all hospitals            -> every other region (headline)
#   Unweighted mean of the 2 regions -> every other region (sensitivity)
#
# Translation: every uptake parameter is repositioned within its PSA
# uncertainty range (Table S24) at the region score s:
#   uptake = lower + s * (upper - lower)
# including the priority-specific adult near-vision uptake on the
# CHW-without-refractionist platform (params$CHW_NR_NVL_uptake). Referral-
# success and quality parameters stay at base.
#
# Because the model is country-separable, region-specificity is implemented by
# running each score globally and recombining country-level benefits and costs
# by region. Writes results/Provider_uptake_check.xlsx. ~10 min.
#
# Run from the code folder: Rscript provider_uptake_check_CO.R

suppressWarnings(suppressMessages({ library(dplyr); library(tidyr); library(writexl) }))

results_dir <- if (dir.exists("../results")) "../results" else {
  if (!dir.exists("results")) dir.create("results", recursive = TRUE)
  "results"
}

suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))
baseline_params <- params
df_UC_raw       <- readxl::read_excel(dp("master_UC.xlsx"))   # re-runs skip file loading

# ---- regional incentive scores from the anonymised country summary ----------
inc <- read.csv(dp("provider_incentive_summary.csv"), stringsAsFactors = FALSE)
stopifnot(all(c("country_id", "wb_region", "n_hospitals_scored", "incentive_score") %in% names(inc)),
          all(inc$wb_region %in% c("South Asia", "Sub-Saharan Africa")),
          all(inc$n_hospitals_scored > 0), all(inc$incentive_score >= 0 & inc$incentive_score <= 1))
pooled <- function(d) sum(d$incentive_score * d$n_hospitals_scored) / sum(d$n_hospitals_scored)
score_SA <- pooled(inc[inc$wb_region == "South Asia", ])
score_AF <- pooled(inc[inc$wb_region == "Sub-Saharan Africa", ])
score_G  <- pooled(inc)                        # headline for regions without data
score_Gr <- mean(c(score_SA, score_AF))        # sensitivity
n_hosp   <- sum(inc$n_hospitals_scored)

# ---- reposition every uptake parameter at score s ---------------------------
# Bounds are the PSA uniform ranges (Table S24; PSA_IC_FullRerun_CO.R)
rp <- function(lo, hi, s) lo + s * (hi - lo)
reposition_CHW_ref <- function(df, s) df %>% mutate(uptake = case_when(
  type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss")           ~ rp(0.25, 0.55, s),
  type_2 == "5 to 14" & condition == "Cataract" & priority_group == "priority_1"                ~ rp(0.15, 0.45, s),
  type_2 == "5 to 14" & condition == "Cataract" & priority_group == "priority_2"                ~ rp(0.35, 0.65, s),
  type_2 != "5 to 14" & condition == "Refractive disorders" & priority_group == "priority_1"    ~ rp(0.20, 0.40, s),
  type_2 != "5 to 14" & condition == "Refractive disorders" & priority_group == "priority_2"    ~ rp(0.50, 0.80, s),
  type_2 != "5 to 14" & condition == "Near vision loss"     & priority_group == "priority_1"    ~ rp(0.15, 0.35, s),
  type_2 != "5 to 14" & condition == "Near vision loss"     & priority_group == "priority_2"    ~ rp(0.50, 0.80, s),
  type_2 != "5 to 14" & condition == "Cataract"             & priority_group == "priority_1"    ~ rp(0.15, 0.45, s),
  type_2 != "5 to 14" & condition == "Cataract"             & priority_group == "priority_2"    ~ rp(0.35, 0.65, s),
  TRUE ~ uptake))
reposition_VC <- function(df, s) df %>% mutate(uptake = case_when(
  type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ rp(0.25, 0.55, s),
  type_2 == "5 to 14" & condition == "Cataract"                                      ~ rp(0.35, 0.65, s),
  type_2 != "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ rp(0.50, 0.80, s),
  type_2 != "5 to 14" & condition == "Cataract"                                      ~ rp(0.35, 0.65, s),
  TRUE ~ uptake))
reposition_CHW_NR <- function(df, s) df %>% mutate(uptake = case_when(
  type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ rp(0.25, 0.55, s),
  type_2 == "5 to 14" & condition == "Cataract"                                      ~ rp(0.40, 0.80, s),
  type_2 != "5 to 14" & condition == "Refractive disorders"                          ~ rp(0.60, 1.00, s),
  type_2 != "5 to 14" & condition == "Cataract"                                      ~ rp(0.40, 0.80, s),
  TRUE ~ uptake))   # adult NVL is held in params$CHW_NR_NVL_uptake (below)

tier_params <- function(s) {
  p <- baseline_params
  p$platform$CHW_ref   <- reposition_CHW_ref(baseline_params$platform$CHW_ref, s)
  p$platform$VC        <- reposition_VC(baseline_params$platform$VC, s)
  p$platform$CHW_NR    <- reposition_CHW_NR(baseline_params$platform$CHW_NR, s)
  p$CHW_NR_NVL_uptake  <- list(adult_P1 = rp(0.15, 0.35, s), adult_P2 = rp(0.50, 0.80, s))
  p
}

# ---- country-level extraction -----------------------------------------------
country_level <- function(env) {
  mon <- env$df_country_curr_prod %>% group_by(country_code) %>%
    summarise(region = first(region),
              mon = sum(emp_gain + prod_gain + care_gain, na.rm = TRUE), .groups = "drop")
  edu <- env$df_model_school %>% group_by(country_code) %>%
    summarise(edu = sum(total_1yr_26, total_1yr_27, total_1yr_28,
                        total_1yr_29, total_1yr_30, na.rm = TRUE), .groups = "drop")
  cost <- env$df_CD_full %>% group_by(country_code) %>%
    summarise(cost = sum(total_cost_fin, na.rm = TRUE), .groups = "drop")
  mon %>% left_join(edu,  by = "country_code") %>%
          left_join(cost, by = "country_code") %>%
    mutate(edu = coalesce(edu, 0), ben = mon + edu)
}
run_tier <- function(p) {
  env <- new.env(parent = globalenv())
  env$params <- p
  env$PSA_SKIP_DATA_LOADING <- TRUE
  suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", local = env)))
  country_level(env)
}

# ---- identity gate ----------------------------------------------------------
base_cl <- country_level(globalenv())
stopifnot(isTRUE(all.equal(sum(base_cl$ben),  ben_total,  tolerance = 1e-9)),
          isTRUE(all.equal(sum(base_cl$cost), cost_total, tolerance = 1e-9)))

# ---- tier runs ---------------------------------------------------------------
sa_cl <- run_tier(tier_params(score_SA))
af_cl <- run_tier(tier_params(score_AF))
g_cl  <- run_tier(tier_params(score_G))
gr_cl <- run_tier(tier_params(score_Gr))

# ---- combine by region -------------------------------------------------------
tier_of <- function(region) case_when(region == "South Asia"         ~ "SA",
                                      region == "Sub-Saharan Africa" ~ "AF",
                                      TRUE                           ~ "G")
combine_tiers <- function(g_frame) {
  base_cl %>% mutate(tier = tier_of(region)) %>%
    left_join(sa_cl   %>% select(country_code, ben_sa = ben, cost_sa = cost), by = "country_code") %>%
    left_join(af_cl   %>% select(country_code, ben_af = ben, cost_af = cost), by = "country_code") %>%
    left_join(g_frame %>% select(country_code, ben_g  = ben, cost_g  = cost), by = "country_code") %>%
    mutate(ben_sc  = case_when(tier == "SA" ~ ben_sa,  tier == "AF" ~ ben_af,  TRUE ~ ben_g),
           cost_sc = case_when(tier == "SA" ~ cost_sa, tier == "AF" ~ cost_af, TRUE ~ cost_g))
}
main <- combine_tiers(g_cl)     # headline: regions without data at the pooled score
alt  <- combine_tiers(gr_cl)    # sensitivity: regions without data at the region-mean score

# ---- write results -------------------------------------------------------------
res <- list(
  summary = tibble::tibble(
    variant     = c("base",
                    "Regional incentive scores (regions without data at pooled score) [headline]",
                    "Regional incentive scores (regions without data at region-mean score)"),
    score_SA    = c(NA, score_SA, score_SA),
    score_SSA   = c(NA, score_AF, score_AF),
    score_other = c(NA, score_G, score_Gr),
    benefits_bn = c(ben_total, sum(main$ben_sc), sum(alt$ben_sc)) / 1e9,
    cost_bn     = c(cost_total, sum(main$cost_sc), sum(alt$cost_sc)) / 1e9) %>%
    mutate(BCR = benefits_bn / cost_bn),
  by_region_headline = main %>% group_by(region, tier) %>%
    summarise(n_countries = n(), ben_base_bn = sum(ben) / 1e9, ben_sc_bn = sum(ben_sc) / 1e9,
              cost_base_bn = sum(cost) / 1e9, cost_sc_bn = sum(cost_sc) / 1e9, .groups = "drop") %>%
    mutate(BCR_base = ben_base_bn / cost_base_bn, BCR_sc = ben_sc_bn / cost_sc_bn),
  scores = tibble::tibble(
    sample = c("South Asia (pooled)", "Sub-Saharan Africa (pooled)",
               "All hospitals (pooled) -> regions without data [headline]",
               "Unweighted mean of the two regions -> regions without data [sensitivity]"),
    n_hospitals = c(sum(inc$n_hospitals_scored[inc$wb_region == "South Asia"]),
                    sum(inc$n_hospitals_scored[inc$wb_region == "Sub-Saharan Africa"]), n_hosp, NA),
    score = c(score_SA, score_AF, score_G, score_Gr)),
  country_summary_input = inc)
write_xlsx(res, file.path(results_dir, "Provider_uptake_check.xlsx"))
