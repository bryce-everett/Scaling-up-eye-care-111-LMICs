# ================================ 0. Packages =================================

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(stringr)
library(ggplot2)
library(tidyselect)
library(readr)
library(dplyr)
library(tidyr) 
library(readxl)
library(writexl)
library(gtools) 
library(purrr)
library(nleqslv)
library(stringr)

# ================================== 1. Data ===================================

# PSA OPTIMIZATION: Skip data loading if pre-loaded data already exists
PSA_SKIP_LOADING <- exists("PSA_SKIP_DATA_LOADING") && PSA_SKIP_DATA_LOADING

if (!exists("DATA_DIR")) {
  DATA_DIR <- if (dir.exists("../data")) normalizePath("../data") else getwd()
}
dp <- function(f) file.path(DATA_DIR, f)

if (!PSA_SKIP_LOADING) {
  # Standard data loading

  ## Prevalence Data
  df_env1     <- read_excel(dp("env_EA_OC_ME_AF.xlsx"))
  df_env2     <- read_excel(dp("env_EU_HI_LAC_SA.xlsx"))
  df_cause1   <- read_excel(dp("cause_EA_OC_ME_AF.xlsx"))
  df_cause2   <- read_excel(dp("cause_EU_HI_LAC_SA.xlsx"))
  df_causereg <- read_excel(dp("cause_region.xlsx"))

  ## Classification and country code data
  df_classification <- read_excel(dp("country_classifications.xlsx"))
  country_IDs       <- read_excel(dp("country_codes.xlsx"))

  # GNIpc Data (current PPP & current US$ with Atlas method)
  df_GNIpc_PPP <- read_excel(dp("WDI_GNIpc_countries_PPPcurrent.xlsx"))
  df_GNIpc_USD <- read_excel(dp("WDI_GNIpc_countries_AtlasCurrentUSD.xlsx"))
  df_GNI_23    <- read_excel(dp("GNI_23_WDI.xlsx"))

  # GNI growth data (SSP)
  df_proj_GNI <- read_excel(dp("growth_proj_SSP.xlsx"))

  # GDPpc data (Current PPP, current US$ & current LCU)
  df_GDPpc_PPP <- read_excel(dp("GDPpc_PPP_WDI.xlsx"))
  df_GDPpc_USD <- read_excel(dp("GDPpc_USD_WDI.xlsx"))
  df_GDPpc_LCU <- read_excel(dp("GDPpc_LCU_WDI.xlsx"))

  # GDP data (Current PPP, current US$ & current LCU)
  df_GDP_PPP <- read_excel(dp("GDP_PPP_WDI.xlsx"))
  df_GDP_USD <- read_excel(dp("GDP_USD_WDI.xlsx"))
  df_GDP_LCU <- read_excel(dp("GDP_LCU_WDI.xlsx"))

  # Employment to population ratio data (15-64 modeled ILO)
  df_EPR <- read_excel(dp("EPR_15plus_ILO_10yr.xlsx"))

  # Population data
  df_pop_perc    <- read_excel(dp("population_percentages_WDI.xlsx"))
  df_pop_1yr     <- read_excel(dp("population_1yr_UN.xlsx"))
  df_life_exp    <- read_excel(dp("life_expectancy_UN.xlsx"))
  df_pop_30_wide <- read_excel(dp("UN_pop_30.xlsx"))
  df_pop_29_wide <- read_excel(dp("UN_pop_29.xlsx"))
  df_pop_28_wide <- read_excel(dp("UN_pop_28.xlsx"))
  df_pop_27_wide <- read_excel(dp("UN_pop_27.xlsx"))
  df_pop_26_wide <- read_excel(dp("UN_pop_26.xlsx"))
  df_pop_25_wide <- read_excel(dp("UN_pop_25.xlsx"))

  ## GBD Data
  # All cause mortality data
  df_allcause_mort_n    <- read_excel(dp("allcause_mort_n.xlsx"))
  df_allcause_mort_rate <- read_excel(dp("allcause_mort_rate.xlsx"))

  # Visual impairment prevalence data
  df_VI_20_n        <- read_excel(dp("VI_prev_2020_n.xlsx"))
  df_VI_20_rate     <- read_excel(dp("VI_prev_2020_rate.xlsx"))
  df_VI_20_tot_n    <- read_excel(dp("VI_totprev_20_n.xlsx"))
  df_VI_20_tot_rate <- read_excel(dp("VI_totprev_20_rate.xlsx"))
  df_VI_comb_prev_n <- read_excel(dp("VI_comb_prev_20_n.xlsx"))
  df_VI_comb_tot_n  <- read_excel(dp("VI_comb_totprev_20_n.xlsx"))

  # Traffic accident data
  df_road_mort_n         <- read_excel(dp("road_mort_n_all.xlsx"))
  df_road_mort_rate      <- read_excel(dp("road_mort_rate.xlsx"))
  df_road_incidence_n    <- read_excel(dp("road_incidence_n.xlsx"))
  df_road_incidence_rate <- read_excel(dp("road_incidence_rate.xlsx"))
  df_traffic_mort        <- read_excel(dp("traffic_mortality_per100K_WHO.xls")) # WHO

  # VI driver prevalence data from systematic review & GBD (Piyasena et al. 2021)
  df_driver_prev_SR   <- read_excel(dp("SR_VI_prev_extraction.xlsx"))
  df_GBD_prev_male_SR <- read_excel(dp("VI_prev_rate_m_SR.xlsx"))
  df_21_driverprev    <- read_excel(dp("driverprev_IND_IRN_NGR.xlsx"))
  df_avg_driverprev   <- read_excel(dp("avg_driverprev.xlsx"))

  # Education data
  df_enr          <- read_csv(dp("enroll_rates.csv"), show_col_types = FALSE)
  df_educ         <- read_csv(dp("edu_return.csv"), show_col_types = FALSE)
  df_prim_sec_inc <- read_excel(dp("disc_prim_sec_rates.xlsx"))
  df_envsev_5_19  <- read_excel(dp("env_edu_5_19.xlsx"))
  df_envsev_0_4   <- read_excel(dp("env_edu_0_4.xlsx"))

  # eCSC and eREC data
  df_eREC_full      <- read_excel(dp("eREC_table_updated.xlsx"))
  eCSC_region_QG    <- read_xlsx(dp("eCSC_quality_gap_26.xlsx"))

  # Vision Atlas Data
  df_ophth <- read_excel(dp("32_Ophthalmologists.xlsx"))
  df_opto  <- read_excel(dp("33_Optometrists.xlsx"))
  df_CSR   <- read_excel(dp("47_surgical_rate.xlsx"))

  # Road deaths (Cause and Risk factor)
  df_road_mort_cause <- read_excel(dp("road_cause.xlsx"))
  df_road_occ_risk   <- read_excel(dp("road_occ_risk.xlsx"))
  df_inj_ratio       <- read_excel(dp("inj_ratio.xlsx"))

  # Life expectancy (at age 60)
  df_life_exp_60 <- read_xlsx(dp("life_exp_60.xlsx"))
}

# ============================ 2. Master Parameters ============================

# If params already exists (from PSA), extract platform tables from it
# Otherwise, create them with default values
if (exists("params") && !is.null(params$platform)) {
  params_platform_CHW_ref <- params$platform$CHW_ref
  params_platform_VC <- params$platform$VC
  params_platform_CHW_NR <- params$platform$CHW_NR
} else {

# CHW + refractionist parameters
params_platform_CHW_ref <- tidyr::crossing(
  type_2         = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
  condition      = c("Refractive disorders", "Near vision loss", "Cataract"),
  priority_group = c("priority_1", "priority_2")
) %>%
  mutate(
    # 1) Relative yield
    rel_yield = 1.0,
    
    # 2) Referral success
    ref_success = dplyr::case_when(
      # 5 to 14
      type_2 == "5 to 14" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.3,
      type_2 == "5 to 14" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 1.0,
      type_2 == "5 to 14" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 0.3,
      type_2 == "5 to 14" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "5 to 14" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.6,
      type_2 == "5 to 14" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 1.0,
      # 15 to 39
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.8,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 1.0,
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.6,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 1.0,
      # 40 to 64
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.8,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 1.0,
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.6,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 1.0,
      # 65+
      type_2 == "65 plus" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.8,
      type_2 == "65 plus" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 1.0,
      type_2 == "65 plus" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "65 plus" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 1.0,
      type_2 == "65 plus" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.6,
      type_2 == "65 plus" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 1.0,
      # All else
      TRUE ~ NA_real_
    ),
    
    # 3) Uptake
    uptake = dplyr::case_when(
      # 5 to 14
      type_2 == "5 to 14"  & 
        condition %in% c("Refractive disorders","Near vision loss") ~ 0.40,
      type_2 == "5 to 14"  & priority_group == "priority_1" & 
        condition == "Cataract"   ~ 0.30,
      type_2 == "5 to 14"  & priority_group == "priority_2" & 
        condition == "Cataract"   ~ 0.50,
      # 15 to 39
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.30,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 0.65,
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 0.24,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 0.65,
      type_2 == "15 to 39" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.30,
      type_2 == "15 to 39" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 0.50,
      # 40 to 64
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.30,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 0.65,
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 0.24,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 0.65,
      type_2 == "40 to 64" & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.30,
      type_2 == "40 to 64" & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 0.50,
      # 65+
      type_2 == "65 plus"  & priority_group == "priority_1" & 
        condition == "Refractive disorders" ~ 0.30,
      type_2 == "65 plus"  & priority_group == "priority_2" & 
        condition == "Refractive disorders" ~ 0.65,
      type_2 == "65 plus"  & priority_group == "priority_1" & 
        condition == "Near vision loss"     ~ 0.24,
      type_2 == "65 plus"  & priority_group == "priority_2" & 
        condition == "Near vision loss"     ~ 0.65,
      type_2 == "65 plus"  & priority_group == "priority_1" & 
        condition == "Cataract"             ~ 0.30,
      type_2 == "65 plus"  & priority_group == "priority_2" & 
        condition == "Cataract"             ~ 0.50,
      # All else
      TRUE ~ NA_real_
    ),
    
    # 4) Quality factor
    quality_factor = dplyr::case_when(
      condition %in% c("Refractive disorders","Near vision loss") ~ 0.9,
      condition == "Cataract"                                     ~ 0.8,
      TRUE ~ NA_real_
    )
  )

# CHW no-refractonist parameters
params_platform_CHW_NR <- tidyr::crossing(
  type_2    = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
  condition = c("Refractive disorders", "Near vision loss", "Cataract")
) %>%
  mutate(
    rel_yield = 1.0,
    ref_success = dplyr::case_when(
      type_2 == "5 to 14" ~ 0.3,
      type_2 %in% c("15 to 39","40 to 64","65 plus") & 
        condition == "Near vision loss" ~ 1.0,
      type_2 %in% c("15 to 39","40 to 64","65 plus") & 
        condition != "Near vision loss" ~ 0.3,
      TRUE ~ NA_real_
    ),
    uptake = dplyr::case_when(
      type_2 == "5 to 14" & 
        condition %in% c("Refractive disorders","Near vision loss") ~ 0.40,
      type_2 == "5 to 14" & condition == "Cataract"                 ~ 0.60,
      
      type_2 %in% c("15 to 39","40 to 64","65 plus") & 
        condition == "Refractive disorders"                         ~ 0.80,
      # Adult NVL uptake is priority-specific and is NOT held in this table:
      # it is supplied by params$CHW_NR_NVL_uptake (adult_P1 / adult_P2) and
      # applied at join time in Section 4. Kept NA here deliberately.
      type_2 %in% c("15 to 39","40 to 64","65 plus") & 
        condition == "Near vision loss"                             ~ NA_real_,
      condition == "Cataract" & type_2 %in% c("15 to 39","40 to 64","65 plus") 
      ~ 0.60,
      # All else
      TRUE ~ NA_real_
    ),
    quality_factor = dplyr::case_when(
      condition %in% c("Refractive disorders","Near vision loss") ~ 0.9,
      condition == "Cataract" ~ 0.8,
      TRUE ~ NA_real_
    )
  )

# Vision center parameters
params_platform_VC <- tidyr::crossing(
  type_2    = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
  condition = c("Refractive disorders", "Near vision loss", "Cataract")
) %>%
  mutate(
    rel_yield   = 1.0,
    # Referral success
    ref_success = 1.0,
    # Uptake
    uptake = dplyr::case_when(
      type_2 == "5 to 14"  & 
        condition %in% c("Refractive disorders","Near vision loss") ~ 0.40,
      type_2 == "5 to 14"  & condition == "Cataract"                ~ 0.50,
      type_2 %in% c("15 to 39","40 to 64","65 plus") &
        condition %in% c("Refractive disorders","Near vision loss") ~ 0.65,
      type_2 %in% c("15 to 39","40 to 64","65 plus") & 
        condition == "Cataract"                                     ~ 0.50,
      TRUE ~ NA_real_
    ),
    quality_factor = dplyr::case_when(
      condition %in% c("Refractive disorders","Near vision loss")   ~ 0.9,
      condition == "Cataract"                                       ~ 0.8,
      TRUE ~ NA_real_
    )
  )
}  # End of else block for platform tables

# Master Parameters list
if (!exists("params")) {
params <- list(

  # ------------------------------- Global ------------------------------------
  global = list(
    base_year = 2025,
    end_year  = 2030
  ),
  
  # -------------------------- Scenario Switches ------------------------------
  switches = list(
    apply_telehealth_uplift   = TRUE,
    include_postop_refraction = TRUE
  ),
  
  # -------------------------- Costing Parameters -----------------------------
  costing = list(
    # Inflation (GDPDEF levels; used to compute factors)
    USD_25_GDP = 128.059,
    USD_07_GDP = 85.576,
    USD_12_GDP = 92.525,
    USD_14_GDP = 95.788,
    USD_17_GDP = 99.390,
    USD_20_GDP = 104.999,
    USD_23_GDP = 121.251,
    
    # Overhead
    OH_costs = 0.30,
    
    # India anchors for GDPpc scaling
    counsel_total_cost_IND = 2800,
    counsel_prod_LIC       = 4000,
    counsel_prod_nonLIC    = 4800,
    pat_travel_cost_IND    = 4.60,
    
    # CHW anchor (Bangladesh scaling)
    CHW_cost_anchor = 125,
    
    # Surgical quality / biometry
    biom_equip  = 1.93,
    biom_consum = 0.03,
    
    # Post-op refraction target success
    postop_success_target = 0.80
  ),
  
  # --------------------------- Delivery Parameters ---------------------------
  # Platform- and workflow-related assumptions used in benefits/workforce logic
  delivery = list(
    # Core assumptions
    CHW_cap         = 5500,  # annual screening capacity per CHW
    glasses_replace = 3,     # replacement period (years)
    working_days    = 240,   # working days per year
    P1_ceiling      = 4000,  # optometrist productivity ceiling (priority 1)
    P2_ceiling      = 4800,  # optometrist productivity ceiling (priority 2)
    opto_prop       = 4,     # number of CHWs per refractionist/optometrist
    opto_split      = 0.5,   # share of optometrists allocated to mobile vs VC
    ophth_growth    = 0.05,  # annual growth of ophthalmologist workforce
    
    # eREC workforce plausibility bounds (pairs/day censoring)
    ppd_min = 0,
    ppd_max = 20,
    
    # Workforce expansion assumption
    opto_increase_rate          = 0.10,
    opto_increase_split_refract = 0.50,  # remainder goes to vis_tech
    
    # CHW scale-up rule (40+): 1 CHW per N adults, ramped over X years
    chw_per_pop40  = 10000,
    chw_ramp_years = 5
  ),
  
  # ---------------------------- Benefits Parameters --------------------------
  
  benefits = list(
    disc_mult   = 1.4,
    emp_inc     = 0.302,
    prod_inc    = 0.100,
    msviCG_inc  = 0.050,
    blindCG_inc = 0.100,
    RE_glasses  = 3.000,
    NVL_glasses = 3.000,
    dep_prev    = 0.25,
    dep_red     = 0.20,

    # Traffic/driver risk parameters
    RR_drivers     = 1.46,
    comm_driv_prev = 0.132,

    # Fall mortality observed risk ratios
    obs_rr1 = 1.29,
    obs_rr2 = 1.43,
    obs_rr3 = 1.89,

    # Learning benefit transformation parameters (ITT -> EYOS)
    LL_impact_ITT        = 0.106,  # Intent-to-Treat effect (meta-analysis)
    LL_compliance_rate   = 0.50,   # Compliance rate (50%)
    LL_RE_compliers      = 1.66,   # Refractive error in compliers (D)
    LL_RE_non_compliers  = 1.40,   # Refractive error in non-compliers (D)
    LL_BAU_learning_gain = 0.44    # BAU learning gain benchmark (Glewwe et al.)
  ),
  
  # ----------------------------- Time Shares ---------------------------------
  # Time share parameters; stored as tibbles so PSA can swap them.
  time_shares = list(
    # Used splitting screening_time_CHW_total / footfall_VC_total by n_rows
    type2_base = tibble::tibble(
      type_2                 = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
      screen_time_CHW_total  = c(0.30, 0.20, 0.25, 0.25),
      footfall_VC_total      = c(0.05, 0.10, 0.70, 0.15)
    ),
    # type_2 split for time allocation
    type2 = tibble::tibble(
      type_2         = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
      t2_time_CHW    = c(0.30, 0.20, 0.25, 0.25),
      t2_footfall_VC = c(0.05, 0.10, 0.70, 0.15)
    ),
    # type_3 split for time allocation
    type3 = tibble::tibble(
      type_3         = c("School children", "All else", "40 plus"),
      t3_time_CHW    = c(0.30, 0.20, 0.50),
      t3_footfall_VC = c(0.05, 0.10, 0.85)
    )
  ),
  
  # -------------------------- Platform Parameter Tables ----------------------
  platform = list(
    CHW_ref = params_platform_CHW_ref,
    VC      = params_platform_VC,
    CHW_NR  = params_platform_CHW_NR
  ),
  
  # ------------- Adult near-vision uptake, CHW without refractionist ---------
  # Uptake of on-the-spot near-vision spectacles by adults screened by CHWs
  # without a refractionist. Priority-specific (P1 = low-income countries,
  # P2 = all others) and therefore keyed by country at join time (Section 4)
  # rather than stored in the CHW_NR platform table, which has no priority
  # dimension. This list is the single authoritative source of the two values:
  # the PSA (Table S24), the OWSA (Table S25) and the scenario scripts vary
  # them by replacing this element of params.
  CHW_NR_NVL_uptake = list(
    adult_P1 = 0.24,
    adult_P2 = 0.65
  )
)
}  # End of if (!exists("params"))

# Adult NVL uptake must arrive through params (built above or supplied by the
# PSA, OWSA or a scenario script).
if (is.null(params$CHW_NR_NVL_uptake) ||
    !all(c("adult_P1", "adult_P2") %in% names(params$CHW_NR_NVL_uptake)) ||
    !all(is.finite(c(params$CHW_NR_NVL_uptake$adult_P1,
                     params$CHW_NR_NVL_uptake$adult_P2)))) {
  stop("params$CHW_NR_NVL_uptake must be a list with finite adult_P1 and ",
       "adult_P2 (adult near-vision uptake, CHW without refractionist).")
}
if (!all(is.finite(c(params$delivery$chw_per_pop40, params$delivery$chw_ramp_years))) ||
    params$delivery$chw_per_pop40 <= 0 || params$delivery$chw_ramp_years <= 0) {
  stop("params$delivery$chw_per_pop40 and params$delivery$chw_ramp_years must be ",
       "finite positive numbers (CHW scale-up rule).")
}

# ------------------- Counterfactual prevalence trajectory ---------------------
# Base case: constant age-specific prevalence (every multiplier below is 1).
# An alternative baseline (SI Appendix, sections 4.3.6-4.3.8) supplies
# params$counterfactual$prev_mult, a data frame with one row per modelled
# country x condition and the columns
#   country_code, cause_name,
#   m_26 .. m_30   multiplier on the counterfactual (business-as-usual)
#                  prevalence RATE in each year relative to 2025, applied to
#                  every age/sex/severity cell of that country and condition;
#                  this rebuilds the counterfactual stocks and hence the annual
#                  flows, the with-investment stocks, cases averted and the
#                  non-monetised outcomes that depend on them;
#   m_yield        workforce-ramp-weighted average of m_26..m_30, applied to
#                  the prevalence used at the screening-yield step, which is
#                  computed once per worker rather than year by year;
#   v_26 .. v_30   multiplier on the volume of spectacles dispensed by existing
#                  refractive-error services relative to the base case (v = 1:
#                  existing services keep pace with need). Only refractive error
#                  has an existing-service volume derived from the stock, so v
#                  is inert for the other conditions.
# Conditions or countries absent from the table get multiplier 1. Near vision
# loss is carried as a severity of "Visual impairment" until Section 4, so the
# stock step keys it by severity (cf_cause).
cf_prev_mult <- params$counterfactual$prev_mult
cf_cols <- c(paste0("m_", 26:30), "m_yield", paste0("v_", 26:30))
if (!is.null(cf_prev_mult)) {
  cf_prev_mult <- as.data.frame(cf_prev_mult)
  if (!all(c("country_code", "cause_name", cf_cols) %in% names(cf_prev_mult)))
    stop("params$counterfactual$prev_mult must have columns country_code, cause_name, ",
         paste(cf_cols, collapse = ", "))
  cf_key <- paste(cf_prev_mult$country_code, cf_prev_mult$cause_name)
  if (anyDuplicated(cf_key))
    stop("params$counterfactual$prev_mult has duplicate country_code x cause_name rows")
  if (!all(is.finite(as.matrix(cf_prev_mult[cf_cols]))) ||
      any(as.matrix(cf_prev_mult[cf_cols]) <= 0))
    stop("params$counterfactual$prev_mult multipliers must be finite and positive")
}
cf_m <- function(cc, cause, col) {
  if (is.null(cf_prev_mult)) return(rep(1, length(cc)))
  m <- cf_prev_mult[[col]][match(paste(cc, cause), cf_key)]
  m[is.na(m)] <- 1
  m
}
cf_cause <- function(cause, severity) {
  ifelse(!is.na(severity) & severity == "near vision loss", "Near vision loss", cause)
}

# ----------------------- Derived costing inflation factors --------------------
params$costing$USD_07_factor <- params$costing$USD_25_GDP / 
                                params$costing$USD_07_GDP
params$costing$USD_12_factor <- params$costing$USD_25_GDP / 
                                params$costing$USD_12_GDP
params$costing$USD_14_factor <- params$costing$USD_25_GDP / 
                                params$costing$USD_14_GDP
params$costing$USD_17_factor <- params$costing$USD_25_GDP / 
                                params$costing$USD_17_GDP
params$costing$USD_20_factor <- params$costing$USD_25_GDP / 
                                params$costing$USD_20_GDP
params$costing$USD_23_factor <- params$costing$USD_25_GDP /
                                params$costing$USD_23_GDP

# ----------------------- Learning Benefit Transformation -----------------------
# Function to calculate EYOS from ITT


calculate_EYOS <- function(ITT, compliance_rate, RE_compliers, RE_non_compliers,
                           BAU_learning_gain) {
  # Step 1: Calculate ATT for compliers
  ATT_compliers <- ITT / compliance_rate

  # Step 2: Calculate ATT for non-compliers using RE ratio
  ATT_non_compliers <- ATT_compliers * (RE_non_compliers / RE_compliers)

  # Step 3: Calculate overall ATT
  share_compliers <- compliance_rate
  share_non_compliers <- 1 - compliance_rate
  ATT <- share_compliers * ATT_compliers + share_non_compliers * ATT_non_compliers

  # Step 4: Convert to EYOS
  EYOS <- ATT / BAU_learning_gain

  return(EYOS)
}

# Calculate EYOS from parameters
params$benefits$LL_impact_EYOS <- calculate_EYOS(
  ITT               = params$benefits$LL_impact_ITT,
  compliance_rate   = params$benefits$LL_compliance_rate,
  RE_compliers      = params$benefits$LL_RE_compliers,
  RE_non_compliers  = params$benefits$LL_RE_non_compliers,
  BAU_learning_gain = params$benefits$LL_BAU_learning_gain
)

# ================================= 3. Prep ====================================

# Investment case countries
df_IC <- df_classification %>%
  filter(country_code != "CPV" & country_code != "PSE" & country_code != "AFG" &
           income_group == "LMIC") %>%
  dplyr::select(country_code)

# Melt GNIpc data (PPP)
df_GNIpc_long_PPP <- df_GNIpc_PPP %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GNIpc_PPP") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GNIpc (PPP) value for each country
recent_GNIpc_PPP <- df_GNIpc_long_PPP %>%
  filter(!is.na(GNIpc_PPP)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%      # sort by most recent year
  slice(1) %>%                 # keep only the most recent year
  dplyr::select(country_code, GNIpc_PPP)

# Melt GNIpc data (USD)
df_GNIpc_long_USD <- df_GNIpc_USD %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GNIpc_USD") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GNIpc (USD) value for each country
recent_GNIpc_USD <- df_GNIpc_long_USD %>%
  filter(!is.na(GNIpc_USD)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%    
  slice(1) %>%    
  dplyr::select(country_code, GNIpc_USD)

# Melt growth projection data
df_growth_proj_long <- df_proj_GNI %>%
  pivot_longer(cols      = starts_with("YR"), 
               names_to  = "year", 
               values_to = "GNI") %>%
  mutate(year = as.numeric(sub("YR", "", year)))

# Calculate GNI growth rate
df_growth_long <- df_growth_proj_long %>%
  arrange(country_code, year) %>%
  group_by(country_code) %>%
  mutate(growth_rate = (GNI / dplyr::lag(GNI) - 1) + 1) %>%
  ungroup()

# Calculate country-specific discount rates
df_discount <- df_growth_long %>%
  filter(year >= 2025 & year <= 2030) %>%
  group_by(country_code) %>%
  summarise(
    disc_growth = mean(growth_rate, na.rm = TRUE),
    .groups = "drop") %>%
  mutate(
    # Calculate country-specific discount rate
    disc_rate = pmax((disc_growth - 1) * params$benefits$disc_mult + 0.01, 1e-8)
  ) %>%                                                                         # Set zero discount rates to epsilon for stability (r → 0 limit)
  dplyr::select(country_code, disc_rate)                                        # Angola is the only country affected

# Create list of countries present in growth data for filtering
filtered_countries <- df_growth_long %>%
  distinct(country_code)

# Extract GNIpc data (PPP & USD)
df_GNIpc_23_PPP <- df_GNIpc_long_PPP %>%
  filter(year == 2023 & country_code %in% filtered_countries$country_code) %>%
  dplyr::select(country, country_code, year, GNIpc_PPP)

df_GNIpc_23_USD <- df_GNIpc_long_USD %>%
  filter(year == 2023 & country_code %in% filtered_countries$country_code) %>%
  dplyr::select(country, country_code, year, GNIpc_USD) 

# Merge PPP, USD, & Growth Rate Data
df_GNIpc_proj <- df_GNIpc_23_PPP %>%
  full_join(df_GNIpc_23_USD, by = c("country_code", "year")) %>%
  full_join(df_growth_long, by = c("country_code", "year")) %>%
  arrange(country_code, year)

# Apply Growth Rate Iteratively Using accumulate()
df_GNIpc_proj <- df_GNIpc_proj %>%
  group_by(country_code) %>%
  mutate(
    growth_multiplier = cumprod(ifelse(is.na(growth_rate), 1, growth_rate)),    # Cumulative growth factor
    GNIpc_PPP = GNIpc_PPP[year == 2023] * growth_multiplier,                    # Apply multiplier
    GNIpc_USD = GNIpc_USD[year == 2023] * growth_multiplier
  ) %>%
  ungroup()

# Ensure numeric values
df_GNIpc_proj <- df_GNIpc_proj %>%
  mutate(
    GNIpc_PPP = as.numeric(GNIpc_PPP),
    GNIpc_USD = as.numeric(GNIpc_USD)
  ) %>%
  dplyr::select(-c(country.x, country.y, GNI))

# Convert to wide format (PPP)
df_GNIpc_proj_PPP <- df_GNIpc_proj %>%
  dplyr::select(country_code, year, GNIpc_PPP) %>%
  pivot_wider(names_from = year, values_from = GNIpc_PPP, names_prefix = "gni_")

# Convert to wide format (USD)
df_GNIpc_proj_USD <- df_GNIpc_proj %>%
  dplyr::select(country_code, year, GNIpc_USD) %>%
  pivot_wider(names_from = year, values_from = GNIpc_USD, names_prefix = "gni_")

# GNI data for analytic period
df_GNI_IC <- df_GNIpc_proj_USD %>%
  dplyr::select(country_code, gni_2025:gni_2030)

# Melt GDPpc data (USD)
df_GDPpc_long_USD <- df_GDPpc_USD %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDPpc_USD") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GDPpc (USD) value for each country
recent_GDPpc_USD <- df_GDPpc_long_USD %>%
  filter(!is.na(GDPpc_USD)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, GDPpc_USD)

# Melt GDPpc data (LCU)
df_GDPpc_long_LCU <- df_GDPpc_LCU %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDPpc_LCU") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GDP (LCU) value for each country
recent_GDPpc_LCU <- df_GDPpc_long_LCU %>%
  filter(!is.na(GDPpc_LCU)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, GDPpc_LCU)

# Melt GDP data (PPP)
df_GDP_long_PPP <- df_GDP_PPP %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDP_PPP") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GDP (PPP) value for each country
recent_GDP_PPP <- df_GDP_long_PPP %>%
  filter(!is.na(GDP_PPP)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, GDP_PPP)

# Melt GDP data (USD)
df_GDP_long_USD <- df_GDP_USD %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDP_USD") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GDP (USD) value for each country
recent_GDP_USD <- df_GDP_long_USD %>%
  filter(!is.na(GDP_USD)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, GDP_USD)

# Melt GDP data (LCU)
df_GDP_long_LCU <- df_GDP_LCU %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDP_LCU") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent GDP (LCU) value for each country
recent_GDP_LCU <- df_GDP_long_LCU %>%
  filter(!is.na(GDP_LCU)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, GDP_LCU)

# Melt EPR data
df_long_EPR <- df_EPR %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "EPR_rate") %>%
  mutate(year     = as.numeric(gsub("YR", "", year)),
         EPR_rate = EPR_rate / 100)  # out of 1 rather than 100

# Extract most recent EPR rate value for each country
recent_EPR <- df_long_EPR %>%
  filter(!is.na(EPR_rate)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%  
  slice(1) %>%   
  dplyr::select(country_code, EPR_rate)

# UN population projections for 2025
df_pop_25 <- df_pop_25_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_25") %>%
  mutate(pop_25 = pop_25 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# UN population projections for 2026
df_pop_26 <- df_pop_26_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_26") %>%
  mutate(pop_26 = pop_26 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# UN population projections for 2027
df_pop_27 <- df_pop_27_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_27") %>%
  mutate(pop_27 = pop_27 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# UN population projections for 2028
df_pop_28 <- df_pop_28_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_28") %>%
  mutate(pop_28 = pop_28 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# UN population projections for 2029
df_pop_29 <- df_pop_29_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_29") %>%
  mutate(pop_29 = pop_29 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# UN population projections for 2030
df_pop_30 <- df_pop_30_wide %>%
  pivot_longer(cols = c("0 to 4":"95 plus"),
               names_to = "type",
               values_to= "pop_30") %>%
  mutate(pop_30 = pop_30 * 1000) %>%
  dplyr::select(-c(Year, UN_country))

# Merge UN population data
df_UN_pop_wide <- df_pop_25 %>%
  left_join(df_pop_26, by = c("country_code", "sex", "type")) %>%
  left_join(df_pop_27, by = c("country_code", "sex", "type")) %>%
  left_join(df_pop_28, by = c("country_code", "sex", "type")) %>%
  left_join(df_pop_29, by = c("country_code", "sex", "type")) %>%
  left_join(df_pop_30, by = c("country_code", "sex", "type"))

# Population for school children
df_pop_school <- df_UN_pop_wide %>%
  filter(type %in% c("5 to 9", "10 to 14")) %>%
  group_by(country_code) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE))
 
# Total population
df_total_pop <- df_UN_pop_wide %>%
  group_by(country_code) %>%
  summarise(tot_pop_25 = sum(pop_25, na.rm = TRUE),
            tot_pop_26 = sum(pop_26, na.rm = TRUE),
            tot_pop_27 = sum(pop_27, na.rm = TRUE),
            tot_pop_28 = sum(pop_28, na.rm = TRUE),
            tot_pop_29 = sum(pop_29, na.rm = TRUE),
            tot_pop_30 = sum(pop_30, na.rm = TRUE))

# Population totals for driving age by sex
df_pop_drivers <- df_UN_pop_wide %>%
  filter(type %in% c("20 to 24", "25 to 29", "30 to 34", "35 to 39", 
                     "40 to 44", "45 to 49", "50 to 54", "55 to 59", 
                     "60 to 64", "65 to 69", "70 to 74")
  ) %>%
  group_by(country_code, sex) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE))

# Population for commercial drivers
df_pop_comm <- df_UN_pop_wide %>%
  filter(type %in% c("20 to 24", "25 to 29", "30 to 34", "35 to 39", 
                     "40 to 44", "45 to 49", "50 to 54") & sex == "Male"
  ) %>%
  group_by(country_code, sex) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE))

# Population for averted mortality
df_pop_avert <- df_UN_pop_wide %>%
  filter(type %in% c("65 to 69", "70 to 74")
  ) %>%
  group_by(country_code, sex) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE))

# Population totals by sex
df_pop_sex <- df_UN_pop_wide %>%
  group_by(country_code, sex) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE))

# Melt life expectancy data
df_life_exp_long <- df_life_exp %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "life_exp") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent life expectancy value for each country
recent_life_exp <- df_life_exp_long %>%
  filter(!is.na(life_exp)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, life_exp)

# Calculate average age of population
df_adult_pop <- df_pop_1yr %>%
  filter(age >= 18) %>% 
  group_by(country_code) %>%
  summarize(
    total_adult_pop = sum(value, na.rm = TRUE),
    avg_adult_age   = sum(age * value, na.rm = TRUE) / sum(value, na.rm = TRUE)
  ) %>%
  mutate(global_avg_adult_age = sum(avg_adult_age) / 236) # Countries in df

# Melt traffic mortality per 100,000 data
df_long_traffic_mort <- df_traffic_mort %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "TM_rate") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract most recent traffic mortality rate for each country
recent_TM_rate <- df_long_traffic_mort %>%
  filter(!is.na(TM_rate)) %>%
  group_by(country_code) %>% 
  arrange(desc(year)) %>%   
  slice(1) %>%   
  dplyr::select(country_code, TM_rate)

# Calculate prevalence rate for GBD / systematic review data (cases per 100,000)
df_GBD_prev_male_SR <- df_GBD_prev_male_SR %>%
  mutate(prev_rate = val / 100000)

# Calculate total life expectancy
df_life_exp_60 <- df_life_exp_60 %>%
  filter(sex != "Both" & country_code %in% df_IC$country_code) %>%
  mutate(life_exp_tot = life_exp_60 + 60) %>%
  dplyr::select(country_code, sex, life_exp_60, life_exp_tot)

# ---------------------------------- Merge -------------------------------------

# merge all mortality data and assign ISO 3 country codes
df_mortality <- df_allcause_mort_rate %>%
  left_join(df_allcause_mort_n,     by = c("location_id", "sex", "type")) %>%
  left_join(df_road_mort_rate,      by = c("location_id", "sex", "type")) %>%
  left_join(df_road_mort_n,         by = c("location_id", "sex", "type")) %>%
  left_join(df_road_incidence_rate, by = c("location_id", "sex", "type")) %>%
  left_join(df_road_incidence_n,    by = c("location_id", "sex", "type")) %>%
  left_join(country_IDs,            by =   "location_id") %>%
  dplyr::select(country_code, sex, type, 
         allcause_mort_rate, road_mort_rate, 
         road_incidence_rate, allcause_mort_n, 
         road_mort_n, road_incidence_n)

# Merge GBD data (env & cause)
df_env_full <- bind_rows(df_env1, df_env2)
df_cause    <- bind_rows(df_cause1, df_cause2)

# Merge Classification data
df_cause <- df_cause %>%
  left_join(df_classification, by = "country_code")

# Merge country codes to envelope mild data
df_env <- df_cause %>%
  dplyr::select(gbd_region, country_code, country, region, 
         income_group, income_subgroup) %>%
  distinct() %>%
  left_join(df_env_full, by = "gbd_region") %>%
  filter(severity %in% c("mild", "near vision loss"))

# Create envelop df with MSVI for driver calculations
df_env_driver <- df_cause %>%
  dplyr::select(gbd_region, country_code, country, region, 
         income_group, income_subgroup) %>%
  distinct() %>%
  left_join(df_env_full, by = "gbd_region") %>%
  filter(severity == "mild" | severity == "msvi")

# Merge rows in cause and envelope data
df_cause_env <- df_cause %>%
  bind_rows(df_env)

# Merge GNI, GDP, EPR & GBD mortality data with GBD cause data
df_full <- df_cause_env %>%
  left_join(recent_GDPpc_USD, by = "country_code") %>%
  left_join(recent_GDPpc_LCU, by = "country_code") %>%
  left_join(recent_GDP_USD,   by = "country_code") %>%
  left_join(recent_GDP_LCU,   by = "country_code") %>%
  left_join(recent_EPR,       by = "country_code") %>%
  left_join(recent_life_exp,  by = "country_code") %>%
  left_join(df_adult_pop,     by = "country_code")

# -------------------------------- Population ----------------------------------

# Filter for 2020 data
df_20_full <- df_full %>%
  filter(year == 2020)

# Merge UN population and all cause and road mortality data
df_20_full <- df_20_full %>%
  left_join(df_UN_pop_wide, by = c("country_code", "sex", "type")) %>%
  left_join(df_mortality, by = c("country_code", "sex", "type")) %>%
  filter(sex != "Both")

## Adjust value for 0 to 4 and 80 plus categories

#* Assumptions: 
#* Ages 0 to 4
#* [1] Early/Late Neonatal lasts 30 days (15 & 15) 
#* [2] Post Neonatal lasts 11 months
#* [3] Early Neonatal = n * 1/24
#* [4] Late Neonatal  = n * 1/24
#* [5] Post Neonatal  = n * 11/12

#* Ages 80+
#* [1] 80 to 84 = n * 0.5535
#* [2] 85 to 89 = n * 0.3010
#* [3] 90 to 94 = n * 0.1152
#* [4] 95 plus  = n * 0.0303
#* [5] Global pop 80+ (5 year age brackets) divided by total LMIC pop 80+ 

# Define parameters
early_nn   <- 1/24
late_nn    <- 1/24
post_nn    <- 11/12
one_four   <- 3/4
prop80_84  <- 0.5897
prop85_89  <- 0.2939
prop90_94  <- 0.0961
prop95plus <- 0.0203

# Calculate population and add 2025 & 2030 projections
df_20_full <- df_20_full %>%
  mutate(
    pop_25 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_25 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_25 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_25 / 4),
      type == "1 to 4"         ~ one_four *  pop_25,
      TRUE ~ pop_25),
    pop_26 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_26 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_26 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_26 / 4),
      type == "1 to 4"         ~ one_four *  pop_26,
      TRUE ~ pop_26),
    pop_27 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_27 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_27 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_27 / 4),
      type == "1 to 4"         ~ one_four *  pop_27,
      TRUE ~ pop_27),
    pop_28 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_28 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_28 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_28 / 4),
      type == "1 to 4"         ~ one_four *  pop_28,
      TRUE ~ pop_28),
    pop_29 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_29 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_29 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_29 / 4),
      type == "1 to 4"         ~ one_four *  pop_29,
      TRUE ~ pop_29),
    pop_30 = case_when(
      type == "Early Neonatal" ~ early_nn * (pop_30 / 4),
      type == "Late Neonatal"  ~ late_nn  * (pop_30 / 4),
      type == "Post Neonatal"  ~ post_nn  * (pop_30 / 4),
      type == "1 to 4"         ~ one_four *  pop_30,
      TRUE ~ pop_30),
    prev_25 = pop_25 * mean_prevalence,
    prev_26 = pop_26 * mean_prevalence * cf_m(country_code, cf_cause(cause_name, severity), "m_26"),
    prev_27 = pop_27 * mean_prevalence * cf_m(country_code, cf_cause(cause_name, severity), "m_27"),
    prev_28 = pop_28 * mean_prevalence * cf_m(country_code, cf_cause(cause_name, severity), "m_28"),
    prev_29 = pop_29 * mean_prevalence * cf_m(country_code, cf_cause(cause_name, severity), "m_29"),
    prev_30 = pop_30 * mean_prevalence * cf_m(country_code, cf_cause(cause_name, severity), "m_30")
  )

# -------------------------------- Cataracts -----------------------------------

# Extract moderate prevalence
mod_cat_prev <- df_20_full %>%
  filter(cause_name == "Cataract" & severity == "moderate") %>%
  dplyr::select(country_code, sex, type, mod_cat_prev = mean_prevalence)

# Cataract data frame
df_cat_full <- df_20_full %>%
  left_join(mod_cat_prev, by = c("country_code","sex","type")) %>%
  filter(severity %in% c("mild", "moderate", "severe", "blindness") &
           cause_name %in% c("Visual impairment", "Cataract") &
           country_code %in% df_IC$country_code) %>%
  mutate(cat_prev = case_when(severity == "mild" ~ mod_cat_prev,
                              TRUE  ~ mean_prevalence),
         cat_n_25 = cat_prev * pop_25,
         cat_n_26 = cat_prev * pop_26 * cf_m(country_code, "Cataract", "m_26"),
         cat_n_27 = cat_prev * pop_27 * cf_m(country_code, "Cataract", "m_27"),
         cat_n_28 = cat_prev * pop_28 * cf_m(country_code, "Cataract", "m_28"),
         cat_n_29 = cat_prev * pop_29 * cf_m(country_code, "Cataract", "m_29"),
         cat_n_30 = cat_prev * pop_30 * cf_m(country_code, "Cataract", "m_30"),
         cause_name = "Cataract") %>%
  dplyr::select(country, country_code, sex, type, year, severity, cause_name,
         cat_n_25:cat_n_30)

# Country level summary
df_cataract <- df_cat_full %>%
  group_by(country, country_code) %>%
  summarise(prev_n_25 = sum(cat_n_25, na.rm = TRUE),
            prev_n_26 = sum(cat_n_26, na.rm = TRUE),
            prev_n_27 = sum(cat_n_27, na.rm = TRUE),
            prev_n_28 = sum(cat_n_28, na.rm = TRUE),
            prev_n_29 = sum(cat_n_29, na.rm = TRUE),
            prev_n_30 = sum(cat_n_30, na.rm = TRUE))

# Ophthalmologist increase
ophth_growth <- params$delivery$ophth_growth
df_ophth <- df_ophth %>%
  mutate(ophth_increase = ophth_n * ophth_growth)

# Cataract workforce df
df_cat_workforce <- df_cataract %>%
  left_join(df_ophth, by = "country_code") %>%
  left_join(df_CSR,   by = "country_code") %>%
  filter(country_code %in% df_IC$country_code)

# Calculate log(GNIpc) and log(pop) to predict CSR for missing countries
df_CSR_predict <- df_cat_workforce %>%
  left_join(df_classification, by = c("country", "country_code")) %>%
  left_join(df_total_pop,      by = "country_code") %>%
  left_join(df_GNI_IC,         by = "country_code") %>%
  mutate(log_GNIpc_25 = log(gni_2025),
         log_GNIpc_26 = log(gni_2026),
         log_GNIpc_27 = log(gni_2027),
         log_GNIpc_28 = log(gni_2028),
         log_GNIpc_29 = log(gni_2029),
         log_GNIpc_30 = log(gni_2030),
         log_pop_25   = log(tot_pop_25),
         log_pop_26   = log(tot_pop_26),
         log_pop_27   = log(tot_pop_27),
         log_pop_28   = log(tot_pop_28),
         log_pop_29   = log(tot_pop_29),
         log_pop_30   = log(tot_pop_30)
  )

# Filter for countries to use in prediction model
df_CSR_nm <- df_CSR_predict %>%
  filter((country_code != "GMB" & country_code != "SOM" & country_code != "MRT" 
        & country_code != "LKA" & country_code != "MWI" & country_code != "NER") 
        & !is.na(CSR))

# Regress for CSR prediction
CSR_predict <- lm(CSR ~ log_GNIpc_25 + log_pop_25 + region, 
                  data = df_CSR_nm)

# Filter for countries missing CSR or with unrealistic values
df_m_CSR <- df_CSR_predict %>%
  filter(country_code %in% c("GMB", "SOM", "MRT", "LKA", "MWI", "NER") | 
           is.na(CSR))

# Predict
df_m_CSR$CSR_prediction <- predict(CSR_predict, newdata = df_m_CSR)

# Combine with non-missing CSR data to replace NAs
df_cat_wf <- df_cat_workforce %>%
  left_join(df_m_CSR %>% dplyr::select(country, country_code, CSR_prediction), 
            by = c("country", "country_code")) %>%
  mutate(new_CSR = case_when(
    country_code %in% df_CSR_nm$country_code ~ CSR, 
    country_code %in% df_m_CSR$country_code  ~ CSR_prediction, 
    TRUE ~ NA),
    surg_per_ophth = new_CSR / ophth_per_million,
    total_surg     = ophth_n * surg_per_ophth
  )

# =========================== 4. Model Assumptions =============================

# Assumptions (from master parameters)
CHW_cap         <- params$delivery$CHW_cap
glasses_replace <- params$delivery$glasses_replace
working_days    <- params$delivery$working_days
P1_ceiling      <- params$delivery$P1_ceiling
P2_ceiling      <- params$delivery$P2_ceiling
opto_prop       <- params$delivery$opto_prop
opto_split      <- params$delivery$opto_split
opto_increase_rate   <- params$delivery$opto_increase_rate
opto_increase_split  <- params$delivery$opto_increase_split_refract

# Isolate mild visual impairment and calculate crude prevalence
mild_vi <- df_20_full %>%
  filter(severity == "mild") %>%
  dplyr::select(country, country_code, sex, type, severity, cause_name, 
         mean_prevalence)

# Isolate moderate visual impairment, convert to wide, and calculate proportions
mild_mod_vi  <- df_20_full %>%
  filter(severity == "moderate") %>%
  dplyr::select(country, country_code, region, income_group, cause_name, 
         type, sex, mean_prevalence, pop_25:pop_30) %>%
  pivot_wider(
    names_from = cause_name,
    values_from = mean_prevalence
  ) %>%
  mutate(other_25    = `Other vision loss`    * pop_25,
         dr_25       = `Diabetic retinopathy` * pop_25,
         md_25       = `Macular degeneration` * pop_25,
         glauc_25    = `Glaucoma`             * pop_25,
         re_25       = `Refractive disorders` * pop_25,
         cat_25      = `Cataract`             * pop_25,
         tot_mod_25  =  other_25 + dr_25 + md_25 + glauc_25 + re_25 + cat_25,
         re_prop_25  = re_25  / tot_mod_25,
         cat_prop_25 = cat_25 / tot_mod_25
  ) %>%
  left_join(mild_vi, by = c("country", "country_code", "sex", "type")) %>%
  mutate(re_mild  = re_prop_25  * mean_prevalence,
         cat_mild = cat_prop_25 * mean_prevalence) %>%
  dplyr::select(-c(`Other vision loss`:cat_prop_25))

# Assign moderate cataract prevalence to mild cataract
mild_cat <- mild_mod_vi %>%
  mutate(
    cause_name      = "Cataract",
    mean_prevalence = cat_mild,
    prev_25         = cat_mild * pop_25,
    prev_26         = cat_mild * pop_26 * cf_m(country_code, cause_name, "m_26"),
    prev_27         = cat_mild * pop_27 * cf_m(country_code, cause_name, "m_27"),
    prev_28         = cat_mild * pop_28 * cf_m(country_code, cause_name, "m_28"),
    prev_29         = cat_mild * pop_29 * cf_m(country_code, cause_name, "m_29"),
    prev_30         = cat_mild * pop_30 * cf_m(country_code, cause_name, "m_30")
  )

# Assign moderate RE prevalence to mild RE
mild_re <- mild_mod_vi %>%
  mutate(
    cause_name      = "Refractive disorders",
    mean_prevalence = re_mild,
    prev_25         = re_mild * pop_25,
    prev_26         = re_mild * pop_26 * cf_m(country_code, cause_name, "m_26"),
    prev_27         = re_mild * pop_27 * cf_m(country_code, cause_name, "m_27"),
    prev_28         = re_mild * pop_28 * cf_m(country_code, cause_name, "m_28"),
    prev_29         = re_mild * pop_29 * cf_m(country_code, cause_name, "m_29"),
    prev_30         = re_mild * pop_30 * cf_m(country_code, cause_name, "m_30")
  ) %>%
  dplyr::select(-c(re_mild, cat_mild))

# Define time spent assumptions
time_shares <- params$time_shares$type2_base
t2_shares   <- params$time_shares$type2
t3_shares   <- params$time_shares$type3

# Create df with cataract and RE data and add assumptions
df_screen_refract <- df_20_full %>%
  # Join mild rows
  bind_rows(mild_cat, mild_re) %>%
  filter((cause_name == "Cataract" | cause_name == "Refractive disorders" |
            severity == "near vision loss") & severity != "msvi") %>%
  mutate(cause_name = if_else(severity == "near vision loss", 
                              "Near vision loss", cause_name),
         condition  = cause_name) %>%
  mutate(
    type_2   = case_when(
      type %in% c("Early Neonatal", "Late Neonatal", 
                  "Post Neonatal", "1 to 4")  ~ "0 to 4",
      type %in% c("5 to 9", "10 to 14")       ~ "5 to 14",
      type %in% c("15 to 19", "20 to 24", 
                  "25 to 29", "30 to 34", 
                  "35 to 39")                 ~ "15 to 39",
      type %in% c("40 to 44", "45 to 49", 
                  "50 to 54", "55 to 59", 
                  "60 to 64")                 ~ "40 to 64",
      type %in% c("65 to 69", "70 to 74", 
                  "75 to 79", "80 to 84", 
                  "85 to 89", "90 to 94",
                  "95 plus")                  ~ "65 plus"),
    type_3    = case_when(
      type %in% c("Early Neonatal", "Late Neonatal", 
                  "Post Neonatal", "1 to 4",
                  "15 to 19", "20 to 24", 
                  "25 to 29", "30 to 34", 
                  "35 to 39")                 ~ "All else",
      type %in% c("5 to 9", "10 to 14")       ~ "School children",
      type %in% c("40 to 44", "45 to 49", 
                  "50 to 54", "55 to 59", 
                  "60 to 64", "65 to 69", 
                  "70 to 74", "75 to 79",
                  "80 to 84", "85 to 89", 
                  "90 to 94", "95 plus")      ~ "40 plus")
  ) %>%
  filter(type_2 %in% time_shares$type_2) %>%
  group_by(country_code, type_2) %>%
  mutate(n_rows = n()) %>%
  ungroup() %>%
  left_join(time_shares, by = "type_2") %>%
  mutate(
    screen_time_CHW = screen_time_CHW_total / n_rows,
    footfall_VC     = footfall_VC_total / n_rows
  ) %>%
  mutate(
    # Intervention priority marker
    priority_1 = case_when(income_subgroup == "Low income" ~ 1,
                           TRUE ~ 0),
    priority_2 = case_when(income_subgroup == "Low income" ~ 0,
                           TRUE ~ 1),
    priority_group = dplyr::case_when(
      priority_1 == 1 ~ "priority_1",
      priority_2 == 1 ~ "priority_2",
      TRUE ~ NA_character_)
    ) %>%
    # CHW + ref
    left_join(
      params$platform$CHW_ref %>%
        rename(rel_yield_CHW = rel_yield,
               ref_success_CHW = ref_success,
               uptake_CHW_ref = uptake,
               quality_factor_CHW = quality_factor),
      by = c("type_2","condition","priority_group")
    ) %>%
      # VC
    left_join(
      params$platform$VC %>%
        rename(rel_yield_VC = rel_yield,
               ref_success_VC = ref_success,
               uptake_VC = uptake,
               quality_factor_VC = quality_factor),
      by = c("type_2","condition")
    ) %>%
      # CHW no-ref
    left_join(
      params$platform$CHW_NR %>%
        rename(rel_yield_CHW_NR = rel_yield,
               ref_success_CHW_NR = ref_success,
               uptake_CHW_NR_base = uptake,
               quality_factor_CHW_NR = quality_factor),
      by = c("type_2","condition")
    ) %>%
  
      # Priority-specific adult NVL uptake for CHW_NR, taken from the single
      # authoritative source params$CHW_NR_NVL_uptake (Section 2); the platform
      # table carries NA for these cells, so every other cell keeps its table
      # value.
      mutate(
        uptake_CHW_NR = dplyr::case_when(
          condition == "Near vision loss" & priority_1 == 1 & 
            type_2 %in% c("15 to 39","40 to 64","65 plus")     ~ 
            params$CHW_NR_NVL_uptake$adult_P1,
          condition == "Near vision loss" & priority_2 == 1 & 
            type_2 %in% c("15 to 39","40 to 64","65 plus")     ~ 
            params$CHW_NR_NVL_uptake$adult_P2,
          TRUE ~ uptake_CHW_NR_base
        ),
    # Refractive error counts
    RE_n_25  = case_when(
      cause_name == "Refractive disorders" ~ prev_25, TRUE ~ NA),
    RE_n_26  = case_when(
      cause_name == "Refractive disorders" ~ prev_26, TRUE ~ NA),
    RE_n_27  = case_when(
      cause_name == "Refractive disorders" ~ prev_27, TRUE ~ NA),
    RE_n_28  = case_when(
      cause_name == "Refractive disorders" ~ prev_28, TRUE ~ NA),
    RE_n_29  = case_when(
      cause_name == "Refractive disorders" ~ prev_29, TRUE ~ NA),
    RE_n_30  = case_when(
      cause_name == "Refractive disorders" ~ prev_30, TRUE ~ NA),
    # Near vision loss counts
    NVL_n_25 = case_when(
      cause_name == "Near vision loss"     ~ prev_25, TRUE ~ NA),
    NVL_n_26 = case_when(
      cause_name == "Near vision loss"     ~ prev_26, TRUE ~ NA),
    NVL_n_27 = case_when(
      cause_name == "Near vision loss"     ~ prev_27, TRUE ~ NA),
    NVL_n_28 = case_when(
      cause_name == "Near vision loss"     ~ prev_28, TRUE ~ NA),
    NVL_n_29 = case_when(
      cause_name == "Near vision loss"     ~ prev_29, TRUE ~ NA),
    NVL_n_30 = case_when(
      cause_name == "Near vision loss"     ~ prev_30, TRUE ~ NA),
    # Cataract counts
    cat_n_25 = case_when(
      cause_name == "Cataract"             ~ prev_25, TRUE ~ NA),
    cat_n_26 = case_when(
      cause_name == "Cataract"             ~ prev_26, TRUE ~ NA),
    cat_n_27 = case_when(
      cause_name == "Cataract"             ~ prev_27, TRUE ~ NA),
    cat_n_28 = case_when(
      cause_name == "Cataract"             ~ prev_28, TRUE ~ NA),
    cat_n_29 = case_when(
      cause_name == "Cataract"             ~ prev_29, TRUE ~ NA),
    cat_n_30 = case_when(
      cause_name == "Cataract"             ~ prev_30, TRUE ~ NA)
  ) %>% 
  filter(country_code %in% df_IC$country_code & 
           type_2 != "0 to 4") # Only IC countries and 5+

# Group to calculate total VI for proportions by severity
df_prev_tot <- df_screen_refract %>%
  group_by(country, country_code, sex, type, cause_name) %>%
  summarise(tot_prev_25 = sum(prev_25, na.rm = TRUE),
            tot_prev_26 = sum(prev_26, na.rm = TRUE),
            tot_prev_27 = sum(prev_27, na.rm = TRUE),
            tot_prev_28 = sum(prev_28, na.rm = TRUE),
            tot_prev_29 = sum(prev_29, na.rm = TRUE),
            tot_prev_30 = sum(prev_30, na.rm = TRUE))

df_severity_share <- df_screen_refract %>%
  left_join(df_prev_tot, 
            by = c("country", "country_code", "sex", 
                   "type", "cause_name")) %>%
  mutate(sev_share_25 = prev_25 / tot_prev_25,
         sev_share_26 = prev_26 / tot_prev_26,
         sev_share_27 = prev_27 / tot_prev_27,
         sev_share_28 = prev_28 / tot_prev_28,
         sev_share_29 = prev_29 / tot_prev_29,
         sev_share_30 = prev_30 / tot_prev_30) %>%
  dplyr::select(country_code, sex, type, cause_name, severity, 
         sev_share_25:sev_share_30) %>%
  pivot_wider(
    names_from  = severity,
    values_from = sev_share_25, # 2025 shares
  ) %>%
  group_by(country_code, sex, type, cause_name) %>%
  summarise(share_mild  = first(mild, na_rm = TRUE),
            share_mod   = first(moderate, na_rm = TRUE),
            share_sev   = first(severe, na_rm = TRUE),
            share_blind = first(blindness, na_rm = TRUE),
            share_nvl   = first(`near vision loss`, na_rm = TRUE))

# ----------------------------- Refractive Error -------------------------------

# Wide eREC data
df_eREC <- df_eREC_full %>%
  mutate(mean_eREC = mean_eREC / 100,
         sex_year  = paste0(sex, "_", year_eREC)) %>%  # new combined column
  dplyr::select(country_code, sex_year, mean_eREC) %>%
  pivot_wider(
    names_from  = sex_year,
    values_from = mean_eREC) %>%
  mutate(eREC_23 = (male_2023 + female_2023) / 2,
         eREC_30 = (male_2030 + female_2030) / 2)

# Merge to screen + refract data
df_eREC_SR <- df_screen_refract %>%
  left_join(df_eREC, by = c("country_code")) %>%
  left_join(df_opto, by =   "country_code") %>%
  mutate(need_25      = RE_n_25 / (1 - eREC_23),
         need_26      = RE_n_26 / cf_m(country_code, cause_name, "m_26") / (1 - eREC_23),
         need_27      = RE_n_27 / cf_m(country_code, cause_name, "m_27") / (1 - eREC_23),
         need_28      = RE_n_28 / cf_m(country_code, cause_name, "m_28") / (1 - eREC_23),
         need_29      = RE_n_29 / cf_m(country_code, cause_name, "m_29") / (1 - eREC_23),
         need_30      = RE_n_30 / cf_m(country_code, cause_name, "m_30") / (1 - eREC_23),
         glasses_25   = need_25 * eREC_23,
         glasses_26   = need_26 * eREC_23 * cf_m(country_code, cause_name, "v_26"),
         glasses_27   = need_27 * eREC_23 * cf_m(country_code, cause_name, "v_27"),
         glasses_28   = need_28 * eREC_23 * cf_m(country_code, cause_name, "v_28"),
         glasses_29   = need_29 * eREC_23 * cf_m(country_code, cause_name, "v_29"),
         glasses_30   = need_30 * eREC_23 * cf_m(country_code, cause_name, "v_30"),
         dispensed_25 = glasses_25 / glasses_replace,
         dispensed_26 = glasses_26 / glasses_replace,
         dispensed_27 = glasses_27 / glasses_replace,
         dispensed_28 = glasses_28 / glasses_replace,
         dispensed_29 = glasses_29 / glasses_replace,
         dispensed_30 = glasses_30 / glasses_replace,
         opto_prod_25 = dispensed_25 / opto_n,
         opto_prod_26 = dispensed_26 / opto_n,
         opto_prod_27 = dispensed_27 / opto_n,
         opto_prod_28 = dispensed_28 / opto_n,
         opto_prod_29 = dispensed_29 / opto_n,
         opto_prod_30 = dispensed_30 / opto_n,
         pairs_day_25 = opto_prod_25 / working_days,
         pairs_day_26 = opto_prod_26 / working_days,
         pairs_day_27 = opto_prod_27 / working_days,
         pairs_day_28 = opto_prod_28 / working_days,
         pairs_day_29 = opto_prod_29 / working_days,
         pairs_day_30 = opto_prod_30 / working_days
  ) %>%
  filter(country_code %in% df_IC$country_code)

# Summarise eREC / current workforce data
df_eREC_wf <- df_eREC_SR %>%
  group_by(country, country_code) %>%
  summarise(region = first(region, na_rm = TRUE),
            # Pairs dispensed per day
            pairs_day_25 = sum(pairs_day_25, na.rm = TRUE),
            pairs_day_26 = sum(pairs_day_26, na.rm = TRUE),
            pairs_day_27 = sum(pairs_day_27, na.rm = TRUE),
            pairs_day_28 = sum(pairs_day_28, na.rm = TRUE),
            pairs_day_29 = sum(pairs_day_29, na.rm = TRUE),
            pairs_day_30 = sum(pairs_day_30, na.rm = TRUE),
            # Population
            pop_25       = sum(unique(pop_25, na.rm = TRUE)),
            pop_26       = sum(unique(pop_26, na.rm = TRUE)),
            pop_27       = sum(unique(pop_27, na.rm = TRUE)),
            pop_28       = sum(unique(pop_28, na.rm = TRUE)),
            pop_29       = sum(unique(pop_29, na.rm = TRUE)),
            pop_30       = sum(unique(pop_30, na.rm = TRUE)),
            # Total need
            need_25      = sum(need_25, na.rm = TRUE),
            need_26      = sum(need_26, na.rm = TRUE),
            need_27      = sum(need_27, na.rm = TRUE),
            need_28      = sum(need_28, na.rm = TRUE),
            need_29      = sum(need_29, na.rm = TRUE),
            need_30      = sum(need_30, na.rm = TRUE),
            # People with glasses
            glasses_25   = sum(glasses_25, na.rm = TRUE),
            glasses_26   = sum(glasses_26, na.rm = TRUE),
            glasses_27   = sum(glasses_27, na.rm = TRUE),
            glasses_28   = sum(glasses_28, na.rm = TRUE),
            glasses_29   = sum(glasses_29, na.rm = TRUE),
            glasses_30   = sum(glasses_30, na.rm = TRUE),
            # Glasses dispensed
            dispensed_25 = sum(dispensed_25, na.rm = TRUE),
            dispensed_26 = sum(dispensed_26, na.rm = TRUE),
            dispensed_27 = sum(dispensed_27, na.rm = TRUE),
            dispensed_28 = sum(dispensed_28, na.rm = TRUE),
            dispensed_29 = sum(dispensed_29, na.rm = TRUE),
            dispensed_30 = sum(dispensed_30, na.rm = TRUE),
            # Orgiginal optometrist estimate
            opto_n       = first(opto_n)
  ) %>%
  # Merge GNIpc data for 2025 to 2030
  left_join(df_GNI_IC, by = "country_code") %>%
  # log transform GNIpc and population for regression estimation
  mutate(log_GNIpc_25 = log(gni_2025),
         log_GNIpc_26 = log(gni_2026),
         log_GNIpc_27 = log(gni_2027),
         log_GNIpc_28 = log(gni_2028),
         log_GNIpc_29 = log(gni_2029),
         log_GNIpc_30 = log(gni_2030),
         log_pop_25   = log(pop_25),
         log_pop_26   = log(pop_26),
         log_pop_27   = log(pop_27),
         log_pop_28   = log(pop_28),
         log_pop_29   = log(pop_29),
         log_pop_30   = log(pop_30))

# Filter for countries to use in prediction model
df_ppd <- df_eREC_wf %>%
  filter(pairs_day_25 > 0 & pairs_day_25 < 20)

# Regress for pairs per day prediction
ppd_predict <- lm(pairs_day_25 ~ log_GNIpc_25 + log_pop_25 + region, 
                  data = df_ppd)

# Filter for countries missing pairs per day
df_missing_ppd <- df_eREC_wf %>%
  filter(pairs_day_25 == 0 | pairs_day_25 >= 20)

# Predict
df_missing_ppd$ppd_prediction <- predict(ppd_predict, newdata = df_missing_ppd)

# Combine with new pairs per day estimates
df_eREC_ppd <- df_eREC_wf %>%
  left_join(df_missing_ppd %>% dplyr::select(country, country_code, ppd_prediction), 
            by = c("country", "country_code")) %>%
  # replace missing / unrealistic pairs per day estimates
  mutate(ppd_25   = case_when(
    pairs_day_25 == 0 | pairs_day_25 >= 20 ~ ppd_prediction,
    TRUE ~ pairs_day_25),
    # Optometrist productivity
    opto_prod_25  = ppd_25 * working_days,
    # New optometrist estimate (replaces missing and unrealistic)
    new_opto_n    = dispensed_25 / opto_prod_25,
    opto_increase = new_opto_n    * opto_increase_rate,
    new_refract   = opto_increase * opto_increase_split,
    new_vis_tech  = opto_increase * (1 - opto_increase_split)) %>%
  left_join(df_eREC, by = "country_code")

# Calculate prevalence by type_2 for time split
df_type2_prev <- df_screen_refract %>%
  group_by(country_code, type_2) %>%
  summarise(prev_25_type_2 = sum(prev_25, na.rm = TRUE))

# Calculate prevalence by type_3 for time split
df_type3_prev <- df_screen_refract %>%
  group_by(country_code, type_3) %>%
  summarise(prev_25_type_3 = sum(prev_25, na.rm = TRUE))

# Calculate proportion of VI in each 5 year age bracket (type)
df_type_prev <- df_screen_refract %>%
  group_by(country_code, sex, cause_name, type) %>%
  summarise(prev_25_type = sum(prev_25, na.rm = TRUE),
            type_2       = first(type_2),
            type_3       = first(type_3)) %>%
  left_join(df_type2_prev, by = c("country_code", "type_2")) %>%
  left_join(df_type3_prev, by = c("country_code", "type_3")) %>%
  left_join(t2_shares,     by =   "type_2") %>%
  left_join(t3_shares,     by =   "type_3") %>%
  mutate(t2_prop        = prev_25_type / prev_25_type_2,
         t3_prop        = prev_25_type / prev_25_type_3,
         CHW_time_t2    = t2_prop * t2_time_CHW,
         CHW_time_t3    = t3_prop * t3_time_CHW,
         VC_footfall_t2 = t2_prop * t2_footfall_VC,
         VC_footfall_t3 = t3_prop * t3_footfall_VC)

# Check type 2 prevalence rate
df_t2_prev <- df_screen_refract %>%
  group_by(country_code, type_2, cause_name) %>%
  summarise(prev_25_type_2 = sum(prev_25, na.rm = TRUE),
            pop_25 = sum(unique(pop_25), na.rm = TRUE)) %>%
  mutate(prev_25 = prev_25_type_2 / pop_25)

# 1 CHW per 10,000 adults (40+)

# Calculate CHW screening + refraction intervention results
df_CHW_VC_results <- df_screen_refract %>%
  left_join(df_type_prev, by = c("country_code", "sex", "cause_name",
                                 "type", "type_2", "type_3")
  ) %>%
  mutate(
    # Maximum vision exams by priority level
    opto_cap = case_when(priority_1 == 1 ~ P1_ceiling,                                # opto_ceiling must be changed too
                         priority_2 == 1 ~ P2_ceiling),
    # Number that have vision exam
    CHW_n_exams    = rel_yield_CHW * CHW_time_t2   * 
                     CHW_cap  * ref_success_CHW,
    VC_n_exams     = rel_yield_VC * VC_footfall_t2 *
                     opto_cap * ref_success_VC,
    CHW_NR_n_exams = rel_yield_CHW_NR * CHW_time_t2 * 
                     CHW_cap  * ref_success_CHW_NR,
    # Number diagnosed 
    CHW_n_diagnosed    = mean_prevalence * cf_m(country_code, cause_name, "m_yield") * CHW_n_exams,
    VC_n_diagnosed     = mean_prevalence * cf_m(country_code, cause_name, "m_yield") * VC_n_exams,
    CHW_NR_n_diagnosed = mean_prevalence * cf_m(country_code, cause_name, "m_yield") * CHW_NR_n_exams,
    # Number treated per CHW / VC worker
    CHW_n_treated      = CHW_n_diagnosed    * uptake_CHW_ref,
    VC_n_treated       = VC_n_diagnosed     * uptake_VC,
    CHW_NR_n_treated   = CHW_NR_n_diagnosed * uptake_CHW_NR,
    # Number successfully treated per CHW / VC worker
    CHW_n_success      = quality_factor_CHW    * CHW_n_treated,
    VC_n_success       = quality_factor_VC     * VC_n_treated,
    CHW_NR_n_success   = quality_factor_CHW_NR * CHW_NR_n_treated,
    
    # Baseline Incidence (Flow) ~ Refractive error
    RE_flow_25      = 0,
    RE_flow_26      = RE_n_26 - RE_n_25,
    RE_flow_27      = RE_n_27 - RE_n_26,
    RE_flow_28      = RE_n_28 - RE_n_27,
    RE_flow_29      = RE_n_29 - RE_n_28,
    RE_flow_30      = RE_n_30 - RE_n_29,
    # Baseline Incidence (Flow) ~ Near vision loss
    NVL_flow_25     = 0,
    NVL_flow_26     = NVL_n_26 - NVL_n_25,
    NVL_flow_27     = NVL_n_27 - NVL_n_26,
    NVL_flow_28     = NVL_n_28 - NVL_n_27,
    NVL_flow_29     = NVL_n_29 - NVL_n_28,
    NVL_flow_30     = NVL_n_30 - NVL_n_29,
    # Baseline Incidence (Flow) ~ Cataract
    cat_flow_25     = 0,
    cat_flow_26     = cat_n_26 - cat_n_25,
    cat_flow_27     = cat_n_27 - cat_n_26,
    cat_flow_28     = cat_n_28 - cat_n_27,
    cat_flow_29     = cat_n_29 - cat_n_28,
    cat_flow_30     = cat_n_30 - cat_n_29
  )

# ------------------------------ CHW workforce ---------------------------------
df_CHW_wf <- df_CHW_VC_results %>%
  filter(type_3 == "40 plus") %>%
  group_by(country_code) %>%
  summarise(pop_25 = sum(unique(pop_25), na.rm = TRUE), .groups = "drop") %>%
  left_join(df_eREC_ppd %>% dplyr::select(country_code, opto_increase), 
            by = "country_code") %>%
  left_join(df_ophth %>% dplyr::select(country_code, ophth_n, ophth_increase), 
            by = "country_code") %>%
  left_join(df_classification, by = "country_code") %>%
  mutate(
    priority_1 = if_else(income_subgroup == "Low income", 1, 0),
    priority_2 = if_else(income_subgroup != "Low income", 1, 0),
    new_CHW_25 = 0,
    # One CHW per chw_per_pop40 adults aged 40+, phased in linearly over
    # chw_ramp_years
    new_CHW_26 = (pop_25 / params$delivery$chw_per_pop40) / 
                 params$delivery$chw_ramp_years,
    new_CHW_27 = new_CHW_26 * pmin(2, params$delivery$chw_ramp_years),
    new_CHW_28 = new_CHW_26 * pmin(3, params$delivery$chw_ramp_years),
    new_CHW_29 = new_CHW_26 * pmin(4, params$delivery$chw_ramp_years),
    new_CHW_30 = new_CHW_26 * pmin(5, params$delivery$chw_ramp_years),
    new_opto_25 = 0,
    new_opto_26 = 0,
    new_opto_27 = if_else(priority_1 == 0, opto_increase, 0),
    new_opto_28 = if_else(priority_1 == 0, opto_increase * 2, 0),
    new_opto_29 = if_else(priority_1 == 0, opto_increase * 3, 0),
    new_opto_30 = if_else(priority_1 == 0, opto_increase * 4, 0),
    new_ophth_25 = 0,
    new_ophth_26 = 0,
    new_ophth_27 = 0,
    new_ophth_28 = 0,
    new_ophth_29 = if_else(priority_1 == 0, ophth_increase, 0),
    new_ophth_30 = if_else(priority_1 == 0, ophth_increase * 2, 0),
    new_mobrefs_25 = new_opto_25 * opto_split,
    new_mobrefs_26 = new_opto_26 * opto_split,
    new_mobrefs_27 = new_opto_27 * opto_split,
    new_mobrefs_28 = new_opto_28 * opto_split,
    new_mobrefs_29 = new_opto_29 * opto_split,
    new_mobrefs_30 = new_opto_30 * opto_split,
    new_VCrefs_25 = new_opto_25 - new_mobrefs_25,
    new_VCrefs_26 = new_opto_26 - new_mobrefs_26,
    new_VCrefs_27 = new_opto_27 - new_mobrefs_27,
    new_VCrefs_28 = new_opto_28 - new_mobrefs_28,
    new_VCrefs_29 = new_opto_29 - new_mobrefs_29,
    new_VCrefs_30 = new_opto_30 - new_mobrefs_30,
    new_CHW_ref_25 = 0,
    new_CHW_ref_26 = pmin(new_mobrefs_26 * opto_prop, new_CHW_26),
    new_CHW_ref_27 = pmin(new_mobrefs_27 * opto_prop, new_CHW_27),
    new_CHW_ref_28 = pmin(new_mobrefs_28 * opto_prop, new_CHW_28),
    new_CHW_ref_29 = pmin(new_mobrefs_29 * opto_prop, new_CHW_29),
    new_CHW_ref_30 = pmin(new_mobrefs_30 * opto_prop, new_CHW_30),
    new_CHW_NR_25 = new_CHW_25 - new_CHW_ref_25,
    new_CHW_NR_26 = new_CHW_26 - new_CHW_ref_26,
    new_CHW_NR_27 = new_CHW_27 - new_CHW_ref_27,
    new_CHW_NR_28 = new_CHW_28 - new_CHW_ref_28,
    new_CHW_NR_29 = new_CHW_29 - new_CHW_ref_29,
    new_CHW_NR_30 = new_CHW_30 - new_CHW_ref_30,
    ext_screened_25 = CHW_cap * new_CHW_25,
    ext_screened_26 = CHW_cap * new_CHW_26,
    ext_screened_27 = CHW_cap * new_CHW_27,
    ext_screened_28 = CHW_cap * new_CHW_28,
    ext_screened_29 = CHW_cap * new_CHW_29,
    ext_screened_30 = CHW_cap * new_CHW_30,
    screened_ref_25 = 0,
    screened_ref_26 = new_CHW_ref_26 * CHW_cap,
    screened_ref_27 = new_CHW_ref_27 * CHW_cap,
    screened_ref_28 = new_CHW_ref_28 * CHW_cap,
    screened_ref_29 = new_CHW_ref_29 * CHW_cap,
    screened_ref_30 = new_CHW_ref_30 * CHW_cap,
    screened_NR_25 = 0,
    screened_NR_26 = ext_screened_26 - screened_ref_26,
    screened_NR_27 = ext_screened_27 - screened_ref_27,
    screened_NR_28 = ext_screened_28 - screened_ref_28,
    screened_NR_29 = ext_screened_29 - screened_ref_29,
    screened_NR_30 = ext_screened_30 - screened_ref_30,
    
    # kids vs adult time share splits
    screened_kids_25 = ext_screened_25 * 0.3,
    screened_kids_26 = ext_screened_26 * 0.3,
    screened_kids_27 = ext_screened_27 * 0.3,
    screened_kids_28 = ext_screened_28 * 0.3,
    screened_kids_29 = ext_screened_29 * 0.3,
    screened_kids_30 = ext_screened_30 * 0.3,
    
    screened_adlt_25 = ext_screened_25 - screened_kids_25,
    screened_adlt_26 = ext_screened_26 - screened_kids_26,
    screened_adlt_27 = ext_screened_27 - screened_kids_27,
    screened_adlt_28 = ext_screened_28 - screened_kids_28,
    screened_adlt_29 = ext_screened_29 - screened_kids_29,
    screened_adlt_30 = ext_screened_30 - screened_kids_30
  ) %>%
  dplyr::select(-c(region, income_group, income_subgroup))

# -------------------------- Cause disaggregation ------------------------------

# Calculate model by cause
df_model_cause <- df_CHW_VC_results %>%
  group_by(country, country_code, cause_name, type, sex) %>%
  summarise(CHW_exams        = sum(CHW_n_exams,        na.rm = TRUE),
            CHW_diagnosed    = sum(CHW_n_diagnosed,    na.rm = TRUE),
            CHW_treated      = sum(CHW_n_treated,      na.rm = TRUE),
            CHW_success      = sum(CHW_n_success,      na.rm = TRUE),
            VC_exams         = sum(VC_n_exams,         na.rm = TRUE),
            VC_diagnosed     = sum(VC_n_diagnosed,     na.rm = TRUE),
            VC_treated       = sum(VC_n_treated,       na.rm = TRUE),
            VC_n_success     = sum(VC_n_success,       na.rm = TRUE),
            CHW_NR_exams     = sum(CHW_NR_n_exams,     na.rm = TRUE),
            CHW_NR_diagnosed = sum(CHW_NR_n_diagnosed, na.rm = TRUE),
            CHW_NR_treated   = sum(CHW_NR_n_treated,   na.rm = TRUE),
            CHW_NR_success   = sum(CHW_NR_n_success,   na.rm = TRUE),
            RE_n_25       = sum(RE_n_25,      na.rm = TRUE),
            RE_n_26       = sum(RE_n_26,      na.rm = TRUE),
            RE_n_27       = sum(RE_n_27,      na.rm = TRUE),
            RE_n_28       = sum(RE_n_28,      na.rm = TRUE),
            RE_n_29       = sum(RE_n_29,      na.rm = TRUE),
            RE_n_30       = sum(RE_n_30,      na.rm = TRUE),
            RE_flow_25    = sum(RE_flow_25,   na.rm = TRUE),
            RE_flow_26    = sum(RE_flow_26,   na.rm = TRUE),
            RE_flow_27    = sum(RE_flow_27,   na.rm = TRUE),
            RE_flow_28    = sum(RE_flow_28,   na.rm = TRUE),
            RE_flow_29    = sum(RE_flow_29,   na.rm = TRUE),
            RE_flow_30    = sum(RE_flow_30,   na.rm = TRUE),
            NVL_n_25      = sum(NVL_n_25,     na.rm = TRUE),
            NVL_n_26      = sum(NVL_n_26,     na.rm = TRUE),
            NVL_n_27      = sum(NVL_n_27,     na.rm = TRUE),
            NVL_n_28      = sum(NVL_n_28,     na.rm = TRUE),
            NVL_n_29      = sum(NVL_n_29,     na.rm = TRUE),
            NVL_n_30      = sum(NVL_n_30,     na.rm = TRUE),
            NVL_flow_25   = sum(NVL_flow_25,  na.rm = TRUE),
            NVL_flow_26   = sum(NVL_flow_26,  na.rm = TRUE),
            NVL_flow_27   = sum(NVL_flow_27,  na.rm = TRUE),
            NVL_flow_28   = sum(NVL_flow_28,  na.rm = TRUE),
            NVL_flow_29   = sum(NVL_flow_29,  na.rm = TRUE),
            NVL_flow_30   = sum(NVL_flow_30,  na.rm = TRUE),
            cat_n_25      = sum(cat_n_25,     na.rm = TRUE),
            cat_n_26      = sum(cat_n_26,     na.rm = TRUE),
            cat_n_27      = sum(cat_n_27,     na.rm = TRUE),
            cat_n_28      = sum(cat_n_28,     na.rm = TRUE),
            cat_n_29      = sum(cat_n_29,     na.rm = TRUE),
            cat_n_30      = sum(cat_n_30,     na.rm = TRUE),
            cat_flow_25   = sum(cat_flow_25,  na.rm = TRUE),
            cat_flow_26   = sum(cat_flow_26,  na.rm = TRUE),
            cat_flow_27   = sum(cat_flow_27,  na.rm = TRUE),
            cat_flow_28   = sum(cat_flow_28,  na.rm = TRUE),
            cat_flow_29   = sum(cat_flow_29,  na.rm = TRUE),
            cat_flow_30   = sum(cat_flow_30,  na.rm = TRUE),
  ) %>%
  left_join(df_CHW_wf %>% dplyr::select(-c(pop_25, opto_increase)), 
            by = c("country_code")) %>%
  left_join(df_eREC_ppd, by = c("country", "country_code")) %>%
  mutate(
    # Workforce Constraint Steps
    # Optometrists / Refractionists
    # Extra vision exam / fitting (Flow) - Unconstrained
    # Distance RE - Optometrist
    opto_RE_u_25 = case_when(
      cause_name == "Refractive disorders" ~ 0, TRUE ~ NA),
    opto_RE_u_26 = case_when(
      cause_name == "Refractive disorders" ~ (new_CHW_NR_26 * CHW_NR_diagnosed) +
        (new_VCrefs_26 * VC_diagnosed),
      TRUE ~ NA),
    opto_RE_u_27 = case_when(
      cause_name == "Refractive disorders" ~ (new_CHW_NR_27 * CHW_NR_diagnosed) +
        (new_VCrefs_27 * VC_diagnosed),
      TRUE ~ NA),
    opto_RE_u_28 = case_when(
      cause_name == "Refractive disorders" ~ (new_CHW_NR_28 * CHW_NR_diagnosed) +
        (new_VCrefs_28 * VC_diagnosed),
      TRUE ~ NA),
    opto_RE_u_29 = case_when(
      cause_name == "Refractive disorders" ~ (new_CHW_NR_29 * CHW_NR_diagnosed) +
        (new_VCrefs_29 * VC_diagnosed),
      TRUE ~ NA),
    opto_RE_u_30 = case_when(
      cause_name == "Refractive disorders" ~ (new_CHW_NR_30 * CHW_NR_diagnosed) +
        (new_VCrefs_30 * VC_diagnosed),
      TRUE ~ NA),
    # Near RE - Optometrist
    opto_NVL_u_25 = case_when(
      cause_name == "Near vision loss" ~ 0, TRUE ~ NA),
    opto_NVL_u_26 = case_when(
      cause_name == "Near vision loss"    ~ new_VCrefs_26 * VC_diagnosed,
      TRUE ~ NA),
    opto_NVL_u_27 = case_when(
      cause_name == "Near vision loss"    ~ new_VCrefs_27 * VC_diagnosed,
      TRUE ~ NA),
    opto_NVL_u_28 = case_when(
      cause_name == "Near vision loss"    ~ new_VCrefs_28 * VC_diagnosed,
      TRUE ~ NA),
    opto_NVL_u_29 = case_when(
      cause_name == "Near vision loss"    ~ new_VCrefs_29 * VC_diagnosed,
      TRUE ~ NA),
    opto_NVL_u_30 = case_when(
      cause_name == "Near vision loss"    ~ new_VCrefs_30 * VC_diagnosed,
      TRUE ~ NA),
    # Cataract - Optometrist
    opto_cat_u_25 = case_when(
      cause_name == "Cataract"            ~ 0, TRUE ~ NA),
    opto_cat_u_26 = case_when(
      cause_name == "Cataract"            ~ (new_CHW_NR_26 * CHW_NR_diagnosed) +
        (new_VCrefs_26 * VC_diagnosed),
      TRUE ~ NA),
    opto_cat_u_27 = case_when(
      cause_name == "Cataract"            ~ (new_CHW_NR_27 * CHW_NR_diagnosed) +
        (new_VCrefs_27 * VC_diagnosed),
      TRUE ~ NA),
    opto_cat_u_28 = case_when(
      cause_name == "Cataract"            ~ (new_CHW_NR_28 * CHW_NR_diagnosed) +
        (new_VCrefs_28 * VC_diagnosed),
      TRUE ~ NA),
    opto_cat_u_29 = case_when(
      cause_name == "Cataract"            ~ (new_CHW_NR_29 * CHW_NR_diagnosed) +
        (new_VCrefs_29 * VC_diagnosed),
      TRUE ~ NA),
    opto_cat_u_30 = case_when(
      cause_name == "Cataract"            ~ (new_CHW_NR_30 * CHW_NR_diagnosed) +
        (new_VCrefs_30 * VC_diagnosed),
      TRUE ~ NA),
    P1_ceiling_cond = pmax(opto_prod_25, P1_ceiling),
    P2_ceiling_cond = pmax(opto_prod_25, P2_ceiling),
    # Optometrists Productivity (ceiling)
    opto_ceiling = case_when(priority_1 == 1 ~ P1_ceiling,
                             priority_2 == 1 ~ P2_ceiling) # _cond)
  )

df_model_sums <- df_model_cause %>%
  group_by(country_code) %>%
  summarise(
    tot_uncon_26 = sum(opto_RE_u_26,  na.rm = TRUE) +
      sum(opto_NVL_u_26, na.rm = TRUE) +
      sum(opto_cat_u_26, na.rm = TRUE),
    tot_uncon_27 = sum(opto_RE_u_27,  na.rm = TRUE) +
      sum(opto_NVL_u_27, na.rm = TRUE) +
      sum(opto_cat_u_27, na.rm = TRUE),
    tot_uncon_28 = sum(opto_RE_u_28,  na.rm = TRUE) +
      sum(opto_NVL_u_28, na.rm = TRUE) +
      sum(opto_cat_u_28, na.rm = TRUE),
    tot_uncon_29 = sum(opto_RE_u_29,  na.rm = TRUE) +
      sum(opto_NVL_u_29, na.rm = TRUE) +
      sum(opto_cat_u_29, na.rm = TRUE),
    tot_uncon_30 = sum(opto_RE_u_30,  na.rm = TRUE) +
      sum(opto_NVL_u_30, na.rm = TRUE) +
      sum(opto_cat_u_30, na.rm = TRUE),
    .groups = "drop"
  )

# Full model
df_model_full <- df_model_cause %>%
  left_join(df_model_sums, by = c("country_code")) %>%
  mutate(
    # Total optometrists including newly trained
    tot_opto_25   = new_opto_n,
    tot_opto_26   = new_opto_n + new_opto_26,
    tot_opto_27   = new_opto_n + new_opto_27,
    tot_opto_28   = new_opto_n + new_opto_28,
    tot_opto_29   = new_opto_n + new_opto_29,
    tot_opto_30   = new_opto_n + new_opto_30,
    # Total mobile refractionists
    tot_refs_25   = 0,
    tot_refs_26   = new_opto_26 * opto_split,
    tot_refs_27   = new_opto_27 * opto_split,
    tot_refs_28   = new_opto_28 * opto_split,
    tot_refs_29   = new_opto_29 * opto_split,
    tot_refs_30   = new_opto_30 * opto_split,
    # Total vision center refractionists / technicians
    tot_VCrefs_25 = new_opto_n + new_VCrefs_25,
    tot_VCrefs_26 = new_opto_n + new_VCrefs_26,
    tot_VCrefs_27 = new_opto_n + new_VCrefs_27,
    tot_VCrefs_28 = new_opto_n + new_VCrefs_28,
    tot_VCrefs_29 = new_opto_n + new_VCrefs_29,
    tot_VCrefs_30 = new_opto_n + new_VCrefs_30)

# ------------------------------ Share Doable ----------------------------------
# computes share_doable ONCE per country using a 5-step recursion then join back
# The RE-derived share is applied to all causes

df_share_inputs <- df_model_full %>%
  group_by(country_code) %>%
  summarise(
    opto_ceiling = first(opto_ceiling, na_rm = TRUE),
    
    glasses_25 = sum(glasses_25, na.rm = TRUE),
    glasses_26 = sum(glasses_26, na.rm = TRUE),
    glasses_27 = sum(glasses_27, na.rm = TRUE),
    glasses_28 = sum(glasses_28, na.rm = TRUE),
    glasses_29 = sum(glasses_29, na.rm = TRUE),
    glasses_30 = sum(glasses_30, na.rm = TRUE),
    
    tot_VCrefs_25 = sum(tot_VCrefs_25, na.rm = TRUE),
    tot_VCrefs_26 = sum(tot_VCrefs_26, na.rm = TRUE),
    tot_VCrefs_27 = sum(tot_VCrefs_27, na.rm = TRUE),
    tot_VCrefs_28 = sum(tot_VCrefs_28, na.rm = TRUE),
    tot_VCrefs_29 = sum(tot_VCrefs_29, na.rm = TRUE),
    tot_VCrefs_30 = sum(tot_VCrefs_30, na.rm = TRUE),
    
    # already country-level; keep as first() to avoid accidental multiplication
    tot_uncon_26 = first(tot_uncon_26, na_rm = TRUE),
    tot_uncon_27 = first(tot_uncon_27, na_rm = TRUE),
    tot_uncon_28 = first(tot_uncon_28, na_rm = TRUE),
    tot_uncon_29 = first(tot_uncon_29, na_rm = TRUE),
    tot_uncon_30 = first(tot_uncon_30, na_rm = TRUE),
    
    new_CHW_NR_26 = sum(new_CHW_NR_26, na.rm = TRUE),
    new_CHW_NR_27 = sum(new_CHW_NR_27, na.rm = TRUE),
    new_CHW_NR_28 = sum(new_CHW_NR_28, na.rm = TRUE),
    new_CHW_NR_29 = sum(new_CHW_NR_29, na.rm = TRUE),
    new_CHW_NR_30 = sum(new_CHW_NR_30, na.rm = TRUE),
    
    new_VCrefs_26 = sum(new_VCrefs_26, na.rm = TRUE),
    new_VCrefs_27 = sum(new_VCrefs_27, na.rm = TRUE),
    new_VCrefs_28 = sum(new_VCrefs_28, na.rm = TRUE),
    new_VCrefs_29 = sum(new_VCrefs_29, na.rm = TRUE),
    new_VCrefs_30 = sum(new_VCrefs_30, na.rm = TRUE),
    
    CHW_NR_treated = sum(CHW_NR_treated, na.rm = TRUE),
    VC_treated     = sum(VC_treated,     na.rm = TRUE),
    
    .groups = "drop"
  )

calc_share_doable_one_country <- function(
    opto_ceiling,
    glasses_25, glasses_26, glasses_27, glasses_28, glasses_29, glasses_30,
    tot_VCrefs_25, tot_VCrefs_26,  tot_VCrefs_27, tot_VCrefs_28, tot_VCrefs_29, 
    tot_VCrefs_30, tot_uncon_26,   tot_uncon_27,  tot_uncon_28,  tot_uncon_29, 
    tot_uncon_30,  new_CHW_NR_26,  new_CHW_NR_27, new_CHW_NR_28, new_CHW_NR_29,
    new_CHW_NR_30, new_VCrefs_26,  new_VCrefs_27, new_VCrefs_28, new_VCrefs_29, 
    new_VCrefs_30, CHW_NR_treated, VC_treated,    glasses_replace
) {
  prev_new_cust <- 0
  
  glasses <- c(`26` = glasses_26, `27` = glasses_27, `28` = glasses_28, 
               `29` = glasses_29, `30` = glasses_30)
  vc_refs <- c(`26` = tot_VCrefs_26, `27` = tot_VCrefs_27, `28` = tot_VCrefs_28, 
               `29` = tot_VCrefs_29, `30` = tot_VCrefs_30)
  uncon   <- c(`26` = tot_uncon_26,  `27` = tot_uncon_27,  `28` = tot_uncon_28,  
               `29` = tot_uncon_29,  `30` = tot_uncon_30)
  chw_nr  <- c(`26` = new_CHW_NR_26, `27` = new_CHW_NR_27, `28` = new_CHW_NR_28, 
               `29` = new_CHW_NR_29, `30` = new_CHW_NR_30)
  vc_new  <- c(`26` = new_VCrefs_26, `27` = new_VCrefs_27, `28` = new_VCrefs_28, 
               `29` = new_VCrefs_29, `30` = new_VCrefs_30)
  
  out <- numeric(5)
  names(out) <- c("26","27","28","29","30")
  
  for (y in c(26,27,28,29,30)) {
    tot_effort_y <- (glasses[as.character(y)] + prev_new_cust) / glasses_replace
    per_effort_y <- tot_effort_y / vc_refs[as.character(y)]                     # preserves Inf
    exam_slack_y <- pmax(0, (opto_ceiling - per_effort_y)) * 
                             vc_refs[as.character(y)]
    share_y      <- pmin((exam_slack_y / uncon[as.character(y)]), 1)            # preserves NaN/Inf style behavior
    
    re_treat_sc_y <- ((chw_nr[as.character(y)] * CHW_NR_treated) + 
                      (vc_new[as.character(y)] * VC_treated)) * share_y
    
    prev_new_cust <- prev_new_cust + re_treat_sc_y
    
    out[as.character(y)] <- share_y
  }
  
  out
}

sd_mat <- do.call(
  rbind,
  Map(
    f = calc_share_doable_one_country,
    opto_ceiling   = df_share_inputs$opto_ceiling,
    glasses_25     = df_share_inputs$glasses_25,
    glasses_26     = df_share_inputs$glasses_26,
    glasses_27     = df_share_inputs$glasses_27,
    glasses_28     = df_share_inputs$glasses_28,
    glasses_29     = df_share_inputs$glasses_29,
    glasses_30     = df_share_inputs$glasses_30,
    tot_VCrefs_25  = df_share_inputs$tot_VCrefs_25,
    tot_VCrefs_26  = df_share_inputs$tot_VCrefs_26,
    tot_VCrefs_27  = df_share_inputs$tot_VCrefs_27,
    tot_VCrefs_28  = df_share_inputs$tot_VCrefs_28,
    tot_VCrefs_29  = df_share_inputs$tot_VCrefs_29,
    tot_VCrefs_30  = df_share_inputs$tot_VCrefs_30,
    tot_uncon_26   = df_share_inputs$tot_uncon_26,
    tot_uncon_27   = df_share_inputs$tot_uncon_27,
    tot_uncon_28   = df_share_inputs$tot_uncon_28,
    tot_uncon_29   = df_share_inputs$tot_uncon_29,
    tot_uncon_30   = df_share_inputs$tot_uncon_30,
    new_CHW_NR_26  = df_share_inputs$new_CHW_NR_26,
    new_CHW_NR_27  = df_share_inputs$new_CHW_NR_27,
    new_CHW_NR_28  = df_share_inputs$new_CHW_NR_28,
    new_CHW_NR_29  = df_share_inputs$new_CHW_NR_29,
    new_CHW_NR_30  = df_share_inputs$new_CHW_NR_30,
    new_VCrefs_26  = df_share_inputs$new_VCrefs_26,
    new_VCrefs_27  = df_share_inputs$new_VCrefs_27,
    new_VCrefs_28  = df_share_inputs$new_VCrefs_28,
    new_VCrefs_29  = df_share_inputs$new_VCrefs_29,
    new_VCrefs_30  = df_share_inputs$new_VCrefs_30,
    CHW_NR_treated = df_share_inputs$CHW_NR_treated,
    VC_treated     = df_share_inputs$VC_treated,
    MoreArgs       = list(glasses_replace = glasses_replace)
  )
)

df_share_doable <- df_share_inputs %>%
  transmute(
    country_code,
    share_doable_25 = 0,
    share_doable_26 = sd_mat[, "26"],
    share_doable_27 = sd_mat[, "27"],
    share_doable_28 = sd_mat[, "28"],
    share_doable_29 = sd_mat[, "29"],
    share_doable_30 = sd_mat[, "30"]
  )

# -------------------------- Use share doable in model --------------------------
df_model_full <- df_model_full %>%
  left_join(df_share_doable, by = "country_code") %>%
  mutate(
    is_RE  = cause_name == "Refractive disorders",
    is_NVL = cause_name == "Near vision loss",
    is_cat = cause_name == "Cataract",
    
    # RE_treat_sc recursion is rowwise and uses country-level shares
    RE_treat_sc_25     = if_else(is_RE, 0, NA_real_),
    new_cust_25        = 0,
    
    tot_opto_effort_25 = (glasses_25 + new_cust_25) / glasses_replace,
    per_opto_effort_25 = tot_opto_effort_25 / tot_VCrefs_25,
    exam_slack_25      = 0,
    
    new_cust_26        = new_cust_25 + RE_treat_sc_25,
    tot_opto_effort_26 = (glasses_26 + new_cust_26) / glasses_replace,
    per_opto_effort_26 = tot_opto_effort_26 / tot_VCrefs_26,
    exam_slack_26      = pmax(0, (opto_ceiling - per_opto_effort_26)) * 
                                  tot_VCrefs_26,
    RE_treat_sc_26     = if_else(is_RE, ((new_CHW_NR_26 * CHW_NR_treated) + 
                                         (new_VCrefs_26 * VC_treated)) * 
                                         share_doable_26, 
                                 NA_real_),
    
    new_cust_27        = new_cust_26 + RE_treat_sc_26,
    tot_opto_effort_27 = (glasses_27 + new_cust_27) / glasses_replace,
    per_opto_effort_27 = tot_opto_effort_27 / tot_VCrefs_27,
    exam_slack_27      = pmax(0, (opto_ceiling - per_opto_effort_27)) * 
                                  tot_VCrefs_27,
    RE_treat_sc_27     = if_else(is_RE, ((new_CHW_NR_27 * CHW_NR_treated) + 
                                         (new_VCrefs_27 * VC_treated)) * 
                                          share_doable_27, 
                                 NA_real_),
    
    new_cust_28        = new_cust_27 + RE_treat_sc_27,
    tot_opto_effort_28 = (glasses_28 + new_cust_28) / glasses_replace,
    per_opto_effort_28 = tot_opto_effort_28 / tot_VCrefs_28,
    exam_slack_28      = pmax(0, (opto_ceiling - per_opto_effort_28)) * 
                                  tot_VCrefs_28,
    RE_treat_sc_28     = if_else(is_RE, ((new_CHW_NR_28 * CHW_NR_treated) + 
                                         (new_VCrefs_28 * VC_treated)) * 
                                          share_doable_28, 
                                 NA_real_),
    
    new_cust_29        = new_cust_28 + RE_treat_sc_28,
    tot_opto_effort_29 = (glasses_29 + new_cust_29) / glasses_replace,
    per_opto_effort_29 = tot_opto_effort_29 / tot_VCrefs_29,
    exam_slack_29      = pmax(0, (opto_ceiling - per_opto_effort_29)) * 
                                  tot_VCrefs_29,
    RE_treat_sc_29     = if_else(is_RE, ((new_CHW_NR_29 * CHW_NR_treated) + 
                                         (new_VCrefs_29 * VC_treated)) * 
                                          share_doable_29, 
                                 NA_real_),
    
    new_cust_30        = new_cust_29 + RE_treat_sc_29,
    tot_opto_effort_30 = (glasses_30 + new_cust_30) / glasses_replace,
    per_opto_effort_30 = tot_opto_effort_30 / tot_VCrefs_30,
    exam_slack_30      = pmax(0, (opto_ceiling - per_opto_effort_30)) * 
                                  tot_VCrefs_30,
    RE_treat_sc_30     = if_else(is_RE, ((new_CHW_NR_30 * CHW_NR_treated) + 
                                         (new_VCrefs_30 * VC_treated)) * 
                                          share_doable_30, 
                                 NA_real_),
    
    # Optometrist effort requirement (faster than repeating case_when)
    opto_effort_25 = tot_opto_effort_25 + if_else(is_RE,  opto_RE_u_25,
                                           if_else(is_NVL, opto_NVL_u_25,
                                            if_else(is_cat, opto_cat_u_25, 
                                                  NA_real_))),
    opto_effort_26 = tot_opto_effort_26 + if_else(is_RE,  opto_RE_u_26,
                                           if_else(is_NVL, opto_NVL_u_26,
                                            if_else(is_cat, opto_cat_u_26, 
                                                  NA_real_))),
    opto_effort_27 = tot_opto_effort_27 + if_else(is_RE,  opto_RE_u_27,
                                           if_else(is_NVL, opto_NVL_u_27,
                                            if_else(is_cat, opto_cat_u_27, 
                                                  NA_real_))),
    opto_effort_28 = tot_opto_effort_28 + if_else(is_RE,  opto_RE_u_28,
                                           if_else(is_NVL, opto_NVL_u_28,
                                            if_else(is_cat, opto_cat_u_28, 
                                                  NA_real_))),
    opto_effort_29 = tot_opto_effort_29 + if_else(is_RE,  opto_RE_u_29,
                                           if_else(is_NVL, opto_NVL_u_29,
                                            if_else(is_cat, opto_cat_u_29, 
                                                    NA_real_))),
    opto_effort_30 = tot_opto_effort_30 + if_else(is_RE,  opto_RE_u_30,
                                           if_else(is_NVL, opto_NVL_u_30,
                                            if_else(is_cat, opto_cat_u_30, 
                                                    NA_real_))),
    # constrained optometrist flows
    opto_RE_oc_25  = 0,
    opto_RE_oc_26  = opto_RE_u_26  * share_doable_26,
    opto_RE_oc_27  = opto_RE_u_27  * share_doable_27,
    opto_RE_oc_28  = opto_RE_u_28  * share_doable_28,
    opto_RE_oc_29  = opto_RE_u_29  * share_doable_29,
    opto_RE_oc_30  = opto_RE_u_30  * share_doable_30,
    
    opto_NVL_oc_25 = 0,
    opto_NVL_oc_26 = opto_NVL_u_26 * share_doable_26,
    opto_NVL_oc_27 = opto_NVL_u_27 * share_doable_27,
    opto_NVL_oc_28 = opto_NVL_u_28 * share_doable_28,
    opto_NVL_oc_29 = opto_NVL_u_29 * share_doable_29,
    opto_NVL_oc_30 = opto_NVL_u_30 * share_doable_30,
    
    opto_cat_oc_25 = 0,
    opto_cat_oc_26 = opto_cat_u_26 * share_doable_26,
    opto_cat_oc_27 = opto_cat_u_27 * share_doable_27,
    opto_cat_oc_28 = opto_cat_u_28 * share_doable_28,
    opto_cat_oc_29 = opto_cat_u_29 * share_doable_29,
    opto_cat_oc_30 = opto_cat_u_30 * share_doable_30,
    
    # CHW NVL oc
    CHW_NVL_oc_25 = if_else(
      is_NVL, new_mobrefs_25 * CHW_diagnosed + new_VCrefs_25 * CHW_NR_diagnosed, 
      NA_real_),
    CHW_NVL_oc_26 = if_else(
      is_NVL, new_mobrefs_26 * CHW_diagnosed + new_VCrefs_26 * CHW_NR_diagnosed, 
      NA_real_),
    CHW_NVL_oc_27 = if_else(
      is_NVL, new_mobrefs_27 * CHW_diagnosed + new_VCrefs_27 * CHW_NR_diagnosed, 
      NA_real_),
    CHW_NVL_oc_28 = if_else(
      is_NVL, new_mobrefs_28 * CHW_diagnosed + new_VCrefs_28 * CHW_NR_diagnosed, 
      NA_real_),
    CHW_NVL_oc_29 = if_else(
      is_NVL, new_mobrefs_29 * CHW_diagnosed + new_VCrefs_29 * CHW_NR_diagnosed, 
      NA_real_),
    CHW_NVL_oc_30 = if_else(
      is_NVL, new_mobrefs_30 * CHW_diagnosed + new_VCrefs_30 * CHW_NR_diagnosed, 
      NA_real_),
    
    # cataract surgeries unconstrained
    ext_surg_u_25 = if_else(is_cat, 0, NA_real_),
    ext_surg_u_26 = if_else(
      is_cat, new_CHW_ref_26 * CHW_treated + new_VCrefs_26 * VC_treated + 
              new_CHW_NR_26 * CHW_NR_treated, 
      NA_real_),
    ext_surg_u_27 = if_else(
      is_cat, new_CHW_ref_27 * CHW_treated + new_VCrefs_27 * VC_treated + 
              new_CHW_NR_27 * CHW_NR_treated, 
      NA_real_),
    ext_surg_u_28 = if_else(
      is_cat, new_CHW_ref_28 * CHW_treated + new_VCrefs_28 * VC_treated + 
              new_CHW_NR_28 * CHW_NR_treated, 
      NA_real_),
    ext_surg_u_29 = if_else(
      is_cat, new_CHW_ref_29 * CHW_treated + new_VCrefs_29 * VC_treated + 
              new_CHW_NR_29 * CHW_NR_treated, 
      NA_real_),
    ext_surg_u_30 = if_else(
      is_cat, new_CHW_ref_30 * CHW_treated + new_VCrefs_30 * VC_treated + 
              new_CHW_NR_30 * CHW_NR_treated, 
      NA_real_),
    
    # Cataract exams (CHW with refractionist)
    cat_ref_exams_25 = if_else(is_cat, 0, NA_real_),
    cat_ref_exams_26 = if_else(is_cat, new_CHW_ref_26 * CHW_diagnosed, 
                               NA_real_),
    cat_ref_exams_27 = if_else(is_cat, new_CHW_ref_27 * CHW_diagnosed, 
                               NA_real_),
    cat_ref_exams_28 = if_else(is_cat, new_CHW_ref_28 * CHW_diagnosed, 
                               NA_real_),
    cat_ref_exams_29 = if_else(is_cat, new_CHW_ref_29 * CHW_diagnosed, 
                               NA_real_),
    cat_ref_exams_30 = if_else(is_cat, new_CHW_ref_30 * CHW_diagnosed, 
                               NA_real_),
    
    # opto-constraint applied to surgery testing
    ext_surg_oc_25 = 0,
    ext_surg_oc_26 = pmax(ext_surg_u_26 * share_doable_26, 0),
    ext_surg_oc_27 = pmax(ext_surg_u_27 * share_doable_27, 0),
    ext_surg_oc_28 = pmax(ext_surg_u_28 * share_doable_28, 0),
    ext_surg_oc_29 = pmax(ext_surg_u_29 * share_doable_29, 0),
    ext_surg_oc_30 = pmax(ext_surg_u_30 * share_doable_30, 0)
  ) %>%
    left_join(df_cat_wf %>% dplyr::select(-c(ophth_n, ophth_increase)),
            by = c("country", "country_code")) %>% 
  left_join(df_severity_share,
            by = c("country_code", "sex", "type", "cause_name")) %>%
  mutate(
    # Near RE - CHW (treated)
    CHW_NVL_sc_25 = if_else(is_NVL, 0, NA_real_),
    CHW_NVL_sc_26 = if_else(
      is_NVL, new_CHW_ref_26 * CHW_treated + new_CHW_NR_26 * CHW_NR_treated, 
      NA_real_),
    CHW_NVL_sc_27 = if_else(
      is_NVL, new_CHW_ref_27 * CHW_treated + new_CHW_NR_27 * CHW_NR_treated, 
      NA_real_),
    CHW_NVL_sc_28 = if_else(
      is_NVL, new_CHW_ref_28 * CHW_treated + new_CHW_NR_28 * CHW_NR_treated, 
      NA_real_),
    CHW_NVL_sc_29 = if_else(
      is_NVL, new_CHW_ref_29 * CHW_treated + new_CHW_NR_29 * CHW_NR_treated, 
      NA_real_),
    CHW_NVL_sc_30 = if_else(
      is_NVL, new_CHW_ref_30 * CHW_treated + new_CHW_NR_30 * CHW_NR_treated, 
      NA_real_),
    
    # NVL exams for kids (CHW with refractionist)
    CHW_kids_exams_26 = if_else(is_NVL & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_26 * CHW_diagnosed, 
                                NA_real_),
    CHW_kids_exams_27 = if_else(is_NVL & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_27 * CHW_diagnosed, 
                                NA_real_),
    CHW_kids_exams_28 = if_else(is_NVL & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_28 * CHW_diagnosed, 
                                NA_real_),
    CHW_kids_exams_29 = if_else(is_NVL & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_29 * CHW_diagnosed, 
                                NA_real_),
    CHW_kids_exams_30 = if_else(is_NVL & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_30 * CHW_diagnosed, 
                                NA_real_),
    
    # Distance RE - Mobile Refractionist
    mobref_RE_25 = if_else(is_RE, 0, NA_real_),
    mobref_RE_26 = if_else(is_RE, new_CHW_ref_26 * CHW_treated, NA_real_),
    mobref_RE_27 = if_else(is_RE, new_CHW_ref_27 * CHW_treated, NA_real_),
    mobref_RE_28 = if_else(is_RE, new_CHW_ref_28 * CHW_treated, NA_real_),
    mobref_RE_29 = if_else(is_RE, new_CHW_ref_29 * CHW_treated, NA_real_),
    mobref_RE_30 = if_else(is_RE, new_CHW_ref_30 * CHW_treated, NA_real_),
    
    # Adult / kid split versions
    adlt_mobref_RE_25 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                0, NA_real_),
    adlt_mobref_RE_26 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                new_CHW_ref_26 * CHW_treated, NA_real_),
    adlt_mobref_RE_27 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                new_CHW_ref_27 * CHW_treated, NA_real_),
    adlt_mobref_RE_28 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                new_CHW_ref_28 * CHW_treated, NA_real_),
    adlt_mobref_RE_29 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                new_CHW_ref_29 * CHW_treated, NA_real_),
    adlt_mobref_RE_30 = if_else(is_RE & !(type %in% c("5 to 9", "10 to 14")), 
                                new_CHW_ref_30 * CHW_treated, NA_real_),
    
    kid_mobref_RE_25  = if_else(type %in% c("5 to 9", "10 to 14"), 
                                0, NA_real_),
    kid_mobref_RE_26  = if_else(is_RE & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_26 * CHW_treated, NA_real_),
    kid_mobref_RE_27  = if_else(is_RE & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_27 * CHW_treated, NA_real_),
    kid_mobref_RE_28  = if_else(is_RE & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_28 * CHW_treated, NA_real_),
    kid_mobref_RE_29  = if_else(is_RE & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_29 * CHW_treated, NA_real_),
    kid_mobref_RE_30  = if_else(is_RE & type %in% c("5 to 9", "10 to 14"), 
                                new_CHW_ref_30 * CHW_treated, NA_real_),
    
    # Non-refractionist RE treated
    NR_RE_treat_26 = if_else(is_RE, new_CHW_NR_26 * CHW_NR_treated, NA_real_),
    NR_RE_treat_27 = if_else(is_RE, new_CHW_NR_27 * CHW_NR_treated, NA_real_),
    NR_RE_treat_28 = if_else(is_RE, new_CHW_NR_28 * CHW_NR_treated, NA_real_),
    NR_RE_treat_29 = if_else(is_RE, new_CHW_NR_29 * CHW_NR_treated, NA_real_),
    NR_RE_treat_30 = if_else(is_RE, new_CHW_NR_30 * CHW_NR_treated, NA_real_),
    
    # Mobile refractionist diagnosed / exams
    mobref_RE_25diagnosed = if_else(is_RE, 0, NA_real_),
    mobref_RE_26diagnosed = if_else(is_RE, new_CHW_ref_26 * CHW_diagnosed, 
                                    NA_real_),
    mobref_RE_27diagnosed = if_else(is_RE, new_CHW_ref_27 * CHW_diagnosed, 
                                    NA_real_),
    mobref_RE_28diagnosed = if_else(is_RE, new_CHW_ref_28 * CHW_diagnosed, 
                                    NA_real_),
    mobref_RE_29diagnosed = if_else(is_RE, new_CHW_ref_29 * CHW_diagnosed, 
                                    NA_real_),
    mobref_RE_30diagnosed = if_else(is_RE, new_CHW_ref_30 * CHW_diagnosed, 
                                    NA_real_),
    
    # Near RE - Optometrist treated
    opto_NVL_sc_25 = if_else(is_NVL, 0, NA_real_),
    opto_NVL_sc_26 = if_else(
      is_NVL, new_VCrefs_26 * VC_treated * share_doable_26, NA_real_),
    opto_NVL_sc_27 = if_else(
      is_NVL, new_VCrefs_27 * VC_treated * share_doable_27, NA_real_),
    opto_NVL_sc_28 = if_else(
      is_NVL, new_VCrefs_28 * VC_treated * share_doable_28, NA_real_),
    opto_NVL_sc_29 = if_else(
      is_NVL, new_VCrefs_29 * VC_treated * share_doable_29, NA_real_),
    opto_NVL_sc_30 = if_else(
      is_NVL, new_VCrefs_30 * VC_treated * share_doable_30, NA_real_),
    
    # ---------------------- success_* flows ----------------------
    
    # Successes = treated x platform quality factor (CHW_success, CHW_NR_success
    # and VC_n_success are quality_factor x treated per worker, by platform)
    # Near RE - CHW success
    success_NVL_CHW_25 = if_else(is_NVL, 0, NA_real_),
    success_NVL_CHW_26 = if_else(
      is_NVL, new_CHW_ref_26 * CHW_success + new_CHW_NR_26 * CHW_NR_success,
      NA_real_),
    success_NVL_CHW_27 = if_else(
      is_NVL, new_CHW_ref_27 * CHW_success + new_CHW_NR_27 * CHW_NR_success,
      NA_real_),
    success_NVL_CHW_28 = if_else(
      is_NVL, new_CHW_ref_28 * CHW_success + new_CHW_NR_28 * CHW_NR_success,
      NA_real_),
    success_NVL_CHW_29 = if_else(
      is_NVL, new_CHW_ref_29 * CHW_success + new_CHW_NR_29 * CHW_NR_success,
      NA_real_),
    success_NVL_CHW_30 = if_else(
      is_NVL, new_CHW_ref_30 * CHW_success + new_CHW_NR_30 * CHW_NR_success,
      NA_real_),
    
    # Distance RE - Mobile Refractionist success
    success_mobref_RE_25 = if_else(is_RE, 0, NA_real_),
    success_mobref_RE_26 = if_else(is_RE, new_CHW_ref_26 * CHW_success, NA_real_),
    success_mobref_RE_27 = if_else(is_RE, new_CHW_ref_27 * CHW_success, NA_real_),
    success_mobref_RE_28 = if_else(is_RE, new_CHW_ref_28 * CHW_success, NA_real_),
    success_mobref_RE_29 = if_else(is_RE, new_CHW_ref_29 * CHW_success, NA_real_),
    success_mobref_RE_30 = if_else(is_RE, new_CHW_ref_30 * CHW_success, NA_real_),
    
    # Distance RE - VC optometrist/refractionist success
    success_RE_opto_25 = if_else(is_RE, 0, NA_real_),
    success_RE_opto_26 = if_else(
      is_RE, ((new_CHW_NR_26 * CHW_NR_success) + (new_VCrefs_26 * VC_n_success)) *
               share_doable_26,
      NA_real_),
    success_RE_opto_27 = if_else(
      is_RE, ((new_CHW_NR_27 * CHW_NR_success) + (new_VCrefs_27 * VC_n_success)) *
               share_doable_27,
      NA_real_),
    success_RE_opto_28 = if_else(
      is_RE, ((new_CHW_NR_28 * CHW_NR_success) + (new_VCrefs_28 * VC_n_success)) *
               share_doable_28,
      NA_real_),
    success_RE_opto_29 = if_else(
      is_RE, ((new_CHW_NR_29 * CHW_NR_success) + (new_VCrefs_29 * VC_n_success)) *
               share_doable_29,
      NA_real_),
    success_RE_opto_30 = if_else(
      is_RE, ((new_CHW_NR_30 * CHW_NR_success) + (new_VCrefs_30 * VC_n_success)) *
               share_doable_30,
      NA_real_),
    
    # Near RE - Optometrist success
    success_NVL_opto_25 = if_else(is_NVL, 0, NA_real_),
    success_NVL_opto_26 = if_else(
      is_NVL, new_VCrefs_26 * VC_n_success * share_doable_26, NA_real_),
    success_NVL_opto_27 = if_else(
      is_NVL, new_VCrefs_27 * VC_n_success * share_doable_27, NA_real_),
    success_NVL_opto_28 = if_else(
      is_NVL, new_VCrefs_28 * VC_n_success * share_doable_28, NA_real_),
    success_NVL_opto_29 = if_else(
      is_NVL, new_VCrefs_29 * VC_n_success * share_doable_29, NA_real_),
    success_NVL_opto_30 = if_else(
      is_NVL, new_VCrefs_30 * VC_n_success * share_doable_30, NA_real_),
    
    # ---------------------- Dispensing outputs ----------------------
    
    # Extra Glasses Dispensed (actual flow)
    tot_dispensed_25 = mobref_RE_25 + RE_treat_sc_25,
    tot_dispensed_26 = mobref_RE_26 + RE_treat_sc_26,
    tot_dispensed_27 = mobref_RE_27 + RE_treat_sc_27,
    tot_dispensed_28 = mobref_RE_28 + RE_treat_sc_28,
    tot_dispensed_29 = mobref_RE_29 + RE_treat_sc_29,
    tot_dispensed_30 = mobref_RE_30 + RE_treat_sc_30,
    
    # Extra readymade glasses dispensed
    tot_RM_dispensed_25 = opto_NVL_sc_25 + CHW_NVL_sc_25,
    tot_RM_dispensed_26 = opto_NVL_sc_26 + CHW_NVL_sc_26,
    tot_RM_dispensed_27 = opto_NVL_sc_27 + CHW_NVL_sc_27,
    tot_RM_dispensed_28 = opto_NVL_sc_28 + CHW_NVL_sc_28,
    tot_RM_dispensed_29 = opto_NVL_sc_29 + CHW_NVL_sc_29,
    tot_RM_dispensed_30 = opto_NVL_sc_30 + CHW_NVL_sc_30
  )

# Incorporate surgeon constraint
df_surg_constraint <- df_model_full %>%
  group_by(country, country_code) %>%
  summarise(# New extra surgeries
    ext_surg_25   = sum(ext_surg_oc_25, na.rm = TRUE),
    ext_surg_26   = sum(ext_surg_oc_26, na.rm = TRUE),
    ext_surg_27   = sum(ext_surg_oc_27, na.rm = TRUE),
    ext_surg_28   = sum(ext_surg_oc_28, na.rm = TRUE),
    ext_surg_29   = sum(ext_surg_oc_29, na.rm = TRUE),
    ext_surg_30   = sum(ext_surg_oc_30, na.rm = TRUE),
    # Number of ophthalmologists & priority
    ophth_n       = first(ophth_n,    na_rm = TRUE),
    priority_1    = first(priority_1, na_rm = TRUE),
    priority_2    = first(priority_2, na_rm = TRUE),
    # Surgeries per ophthalmologist
    surg_per_ophth = first(surg_per_ophth, na_rm = TRUE)
  ) %>%
  left_join(df_classification, by = c("country", "country_code")) %>%
  left_join(eCSC_region_QG, by = "region") %>%
  mutate(# Percentage increase in ophthalmologists
    ophth_increase = case_when(priority_1 == 1 ~ 0,
                               priority_2 == 1 ~ ophth_n * ophth_growth,
                               TRUE ~ NA),
    # Number of new ophthalmologists
    new_ophth_25  = 0,
    new_ophth_26  = 0,
    new_ophth_27  = 0,
    new_ophth_28  = 0,
    new_ophth_29  = ophth_increase,
    new_ophth_30  = ophth_increase * 2,
    # Productivity increase recommendation
    surg_prod_inc  = case_when(priority_1 == 1 ~ 1.2, 
                               priority_2 == 1 ~ 1.5),
    # Maximum surgical capacity (annual) by priority level
    surg_cap       = case_when(priority_1 == 1 ~ 600,
                               priority_2 == 1 ~ 800),
    # Maximum Productivity (Surgeries per Year)
    max_surg_prod  = pmin(surg_per_ophth * surg_prod_inc, surg_cap),
    # Total Ophthalmologists
    ophth_25 = ophth_n + new_ophth_25,
    ophth_26 = ophth_n + new_ophth_26,
    ophth_27 = ophth_n + new_ophth_27,
    ophth_28 = ophth_n + new_ophth_28,
    ophth_29 = ophth_n + new_ophth_29,
    ophth_30 = ophth_n + new_ophth_30,
    # Extra Surgeries Available Within System
    surg_avail_25 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_25 * max_surg_prod), 0),
    surg_avail_26 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_26 * max_surg_prod), 0),
    surg_avail_27 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_27 * max_surg_prod), 0),
    surg_avail_28 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_28 * max_surg_prod), 0),
    surg_avail_29 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_29 * max_surg_prod), 0),
    surg_avail_30 = pmax(ophth_n * (max_surg_prod - surg_per_ophth) + 
                           (new_ophth_30 * max_surg_prod), 0),
    # Proportion attributable to increased productivity
    prod_prop_26 = pmin((ophth_n * (max_surg_prod - surg_per_ophth)) /
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_26 * max_surg_prod)), 1),
    prod_prop_27 = pmin((ophth_n * (max_surg_prod - surg_per_ophth)) /
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_27 * max_surg_prod)), 1),
    prod_prop_28 = pmin((ophth_n * (max_surg_prod - surg_per_ophth)) /
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_28 * max_surg_prod)), 1),
    prod_prop_29 = pmin((ophth_n * (max_surg_prod - surg_per_ophth)) /
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_29 * max_surg_prod)), 1),
    prod_prop_30 = pmin((ophth_n * (max_surg_prod - surg_per_ophth)) /
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_30 * max_surg_prod)), 1),
    # Proportion attributable to new surgeons 
    surg_prop_26 = pmax((new_ophth_26 * max_surg_prod) / 
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_26 * max_surg_prod)), 0),
    surg_prop_27 = pmax((new_ophth_27 * max_surg_prod) / 
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_27 * max_surg_prod)), 0),
    surg_prop_28 = pmax((new_ophth_28 * max_surg_prod) / 
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_28 * max_surg_prod)), 0),
    surg_prop_29 = pmax((new_ophth_29 * max_surg_prod) / 
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_29 * max_surg_prod)), 0),
    surg_prop_30 = pmax((new_ophth_30 * max_surg_prod) / 
                          (ophth_n * (max_surg_prod - surg_per_ophth) + 
                             (new_ophth_30 * max_surg_prod)), 0),
    # Proportion of surgeries doable
    surg_doable_25 = pmin(surg_avail_25 / ext_surg_25, 1),
    surg_doable_26 = pmin(surg_avail_26 / ext_surg_26, 1),
    surg_doable_27 = pmin(surg_avail_27 / ext_surg_27, 1),
    surg_doable_28 = pmin(surg_avail_28 / ext_surg_28, 1),
    surg_doable_29 = pmin(surg_avail_29 / ext_surg_29, 1),
    surg_doable_30 = pmin(surg_avail_30 / ext_surg_30, 1),
    # Number of extra surgeries actually done
    surg_soc_25    = ext_surg_25 * surg_doable_25,
    surg_soc_26    = ext_surg_26 * surg_doable_26,
    surg_soc_27    = ext_surg_27 * surg_doable_27,
    surg_soc_28    = ext_surg_28 * surg_doable_28,
    surg_soc_29    = ext_surg_29 * surg_doable_29,
    surg_soc_30    = ext_surg_30 * surg_doable_30,
    # Total Surgeries including baseline
    tot_surg_25 = ophth_n * surg_per_ophth + surg_soc_25,
    tot_surg_26 = ophth_n * surg_per_ophth + surg_soc_26,
    tot_surg_27 = ophth_n * surg_per_ophth + surg_soc_27,
    tot_surg_28 = ophth_n * surg_per_ophth + surg_soc_28,
    tot_surg_29 = ophth_n * surg_per_ophth + surg_soc_29,
    tot_surg_30 = ophth_n * surg_per_ophth + surg_soc_30,
    # New Surgeries per Ophthalmologist
    new_surg_per_25 = tot_surg_25 / ophth_25,
    new_surg_per_26 = tot_surg_26 / ophth_26,
    new_surg_per_27 = tot_surg_27 / ophth_27,
    new_surg_per_28 = tot_surg_28 / ophth_28,
    new_surg_per_29 = tot_surg_29 / ophth_29,
    new_surg_per_30 = tot_surg_30 / ophth_30,
    # System Productivity Increase
    sys_prod_inc_26 = new_surg_per_26 / new_surg_per_25 - 1,
    sys_prod_inc_27 = new_surg_per_27 / new_surg_per_25 - 1,
    sys_prod_inc_28 = new_surg_per_28 / new_surg_per_25 - 1,
    sys_prod_inc_29 = new_surg_per_29 / new_surg_per_25 - 1,
    sys_prod_inc_30 = new_surg_per_30 / new_surg_per_25 - 1,
    # Number of new surgeries with existing surgeons (All)
    prod_surg_26    = surg_soc_26 * prod_prop_26,
    prod_surg_27    = surg_soc_27 * prod_prop_27,
    prod_surg_28    = surg_soc_28 * prod_prop_28,
    prod_surg_29    = surg_soc_29 * prod_prop_29,
    prod_surg_30    = surg_soc_30 * prod_prop_30,
    # Number of new surgeries with new surgeons (MIC)				
    surgeon_surg_26 = surg_soc_26 * surg_prop_26,
    surgeon_surg_27 = surg_soc_27 * surg_prop_27,
    surgeon_surg_28 = surg_soc_28 * surg_prop_28,
    surgeon_surg_29 = surg_soc_29 * surg_prop_29,
    surgeon_surg_30 = surg_soc_30 * surg_prop_30,
    # Surgury success rate by priority level (P2 assumes post-op refraction)
    surg_success_r = case_when(priority_1 == 1 ~ success_rate_QA,
                               priority_2 == 1 ~ params$costing$postop_success_target),
    # Number of successful surgeries
    success_surg_25 = surg_soc_25 * surg_success_r,
    success_surg_26 = surg_soc_26 * surg_success_r,
    success_surg_27 = surg_soc_27 * surg_success_r,
    success_surg_28 = surg_soc_28 * surg_success_r,
    success_surg_29 = surg_soc_29 * surg_success_r,
    success_surg_30 = surg_soc_30 * surg_success_r
  )

# Create df with necessary data to merge
df_surg_merge <- df_surg_constraint %>%
  dplyr::select(country, country_code, surg_success_r, surg_doable_25:surg_doable_30)

# Join new surgery proportions to calculate by age bracket
df_model_full <- df_model_full %>%
  left_join(df_surg_merge, by = c("country", "country_code")) %>%
  mutate(
    # Extra surgeries with surgeon and optometrist constraint incorporated
    ext_surg_soc_25 = ext_surg_oc_25 * surg_doable_25,
    ext_surg_soc_26 = ext_surg_oc_26 * surg_doable_26,
    ext_surg_soc_27 = ext_surg_oc_27 * surg_doable_27,
    ext_surg_soc_28 = ext_surg_oc_28 * surg_doable_28,
    ext_surg_soc_29 = ext_surg_oc_29 * surg_doable_29,
    ext_surg_soc_30 = ext_surg_oc_30 * surg_doable_30,
    # Successful extra surgeries
    success_cat_surg_25 = ext_surg_soc_25 * surg_success_r,
    success_cat_surg_26 = ext_surg_soc_26 * surg_success_r,
    success_cat_surg_27 = ext_surg_soc_27 * surg_success_r,
    success_cat_surg_28 = ext_surg_soc_28 * surg_success_r,
    success_cat_surg_29 = ext_surg_soc_29 * surg_success_r,
    success_cat_surg_30 = ext_surg_soc_30 * surg_success_r
  )

# ========================= 5. Monetized Benefits ==============================

#* Assumptions: 
#* [1] 30.2% increase in employment
#* [2] 10% boost to productivity (income)
#* [3] 5% boost from averted caregiving (MSVI)
#* [4] 10% boost from averted caregiving (Blindness)
#* [5] Country-specific discount rates
#* [6] Expected life of 3 years for distance VI glasses
#* [7] Expected life of 3 years for near VI glasses

# Define parameters
emp_inc     <- params$benefits$emp_inc
prod_inc    <- params$benefits$prod_inc
msviCG_inc  <- params$benefits$msviCG_inc
blindCG_inc <- params$benefits$blindCG_inc
# disc_rate   <- params$benefits$disc_rate
RE_glasses  <- params$benefits$RE_glasses      
NVL_glasses <- params$benefits$NVL_glasses  

# Create benefits data frame
df_model_benefits <- df_model_full %>% 
  dplyr::select(-c(gni_2025:gni_2030)) %>%
  left_join(df_GNIpc_proj_USD, by =   "country_code") %>%
  left_join(recent_EPR,        by =   "country_code") %>%
  left_join(df_life_exp_60,    by = c("country_code", "sex")) %>%
  dplyr::select(-region) %>%
  left_join(df_classification, by = c("country", "country_code")) %>%
  dplyr::select(country:sex, region:income_subgroup, priority_1, life_exp_tot, 
         EPR_rate, share_mild:share_nvl, success_NVL_CHW_25:success_cat_surg_30, 
         gni_2025:gni_2100, RE_n_25:RE_n_30, cat_n_25:cat_n_30, 
         NVL_n_25:NVL_n_30, RE_flow_25:RE_flow_30, cat_flow_25:cat_flow_30) %>%
  pivot_longer(cols = c(share_mild, share_mod, share_sev, 
                        share_blind, share_nvl),
               names_to     = "severity",
               names_prefix = "share_",
               values_to    = "severity_share") %>% 
  # Only keep relevant severity rows by cause_name
  filter(
    (cause_name == "Refractive disorders" & 
       severity %in% c("mild", "mod", "sev", "blind")) |
      (cause_name == "Cataract" & 
         severity %in% c("mild", "mod", "sev", "blind")) |
      (cause_name == "Near vision loss" & severity == "nvl")
  ) %>%
  mutate(
    across(
      .cols = starts_with("success_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("RE_n_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("cat_n_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("RE_flow_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("cat_flow_"),
      .fns  = ~ .x * severity_share),
    severity = case_when(
      severity == "mild" ~ "mild",
      severity == "mod"   ~ "moderate",
      severity == "sev"   ~ "severe",
      severity == "blind" ~ "blindness",
      severity == "nvl"   ~ "near vision loss",
      TRUE ~ severity),
    total_success = rowSums(across(starts_with("success_")), na.rm = TRUE),
  )

# Map age midpoints
age_midpoints <- tibble::tibble(
  type = c("5 to 9", "10 to 14", "15 to 19", "20 to 24", "25 to 29", "30 to 34", 
           "35 to 39", "40 to 44", "45 to 49", "50 to 54", "55 to 59", 
           "60 to 64", "65 to 69", "70 to 74", "75 to 79", "80 to 84", 
           "85 to 89", "90 to 94"),
  midpoint = c(7, 12, 17, 22, 27, 32, 37, 42, 47, 
               52, 57, 62, 67, 72, 77, 82, 87, 92))

# Long form GNIpc data
df_gni_long <- df_GNIpc_proj_USD %>%
  pivot_longer(
    cols = starts_with("gni_"),
    names_to = "year",
    names_prefix = "gni_",
    values_to = "gni_value"
  ) %>%
  mutate(year = as.numeric(year))

# Long form benefits
df_benefits_long <- df_model_benefits %>%
  left_join(age_midpoints, by = "type") %>%
  left_join(df_discount, by = "country_code") %>%
  pivot_longer(
    cols = starts_with("success_"),
    names_to = "benefit_type",
    values_to = "count_success"
  ) %>%
  mutate(
    year = 2000 + as.numeric(str_extract(benefit_type, "\\d+")),
    benefit_group = str_remove(benefit_type, "_\\d+"),
    years_remaining = case_when(
     benefit_group %in% c("success_RE_opto", "success_mobref_RE") ~ RE_glasses,
     benefit_group %in% c("success_NVL_CHW", "success_NVL_opto")  ~ NVL_glasses,
     benefit_group == "success_cat_surg" ~ pmax(65 - midpoint, 0),
      TRUE ~ 0),
    # NPV multiplier
    npv_mult = case_when(
      # Cataract
      benefit_group == "success_cat_surg" & years_remaining > 0 ~
        ((1 - (1 + disc_rate)^(-years_remaining)) / disc_rate) / 
        (1 + disc_rate)^(year - 2025),
      # Distance RE
      benefit_group %in% c("success_RE_opto", "success_mobref_RE") ~
       ((1 - (1 + disc_rate)^(-3)) / disc_rate) / (1 + disc_rate)^(year - 2025),
      # Near vision loss
      benefit_group %in% c("success_NVL_CHW", "success_NVL_opto") ~
       ((1 - (1 + disc_rate)^(-3)) / disc_rate) / (1 + disc_rate)^(year - 2025),
      TRUE ~ NA_real_),
    # Total years of life remaining
    years_remaining_cg = case_when(
      cause_name == "Cataract"             ~ pmax(life_exp_tot - midpoint, 0),
      cause_name == "Refractive disorders" ~ RE_glasses,
      cause_name == "Near vision loss"     ~ NVL_glasses,
      TRUE ~ 0),
    # Calculate NPV multiplier for caregiver benefit
    npv_mult_cg = case_when(
     !is.na(years_remaining_cg) ~ ((1 - (1 + disc_rate)^(-years_remaining_cg)) / 
                                    disc_rate) / (1 + disc_rate)^(year - 2025),
      TRUE ~ NA_real_)) %>%
  left_join(df_gni_long, by = c("country_code", "year"))

# All those who receive second pair of glasses in the analytic period
df_second_glasses <- df_benefits_long %>%
  filter(benefit_group %in% c("success_RE_opto", "success_mobref_RE",
                              "success_NVL_CHW", "success_NVL_opto"),
         year %in% c(2026, 2027)) %>%
  # shift to new treatment year and GNIpc value
  mutate(year = ifelse(year == 2026, 2029, 2030),
         gni_value = case_when(
           year == 2029 ~ gni_2029,
           year == 2030 ~ gni_2030,
           TRUE ~ gni_value),
         # New NPV multiplier
         npv_mult = (1 / (1 + disc_rate)^(year - 2025)) * 
           (1 - (1 / (1 + disc_rate))^3) / disc_rate)

# Bind to original long benefit data
df_benefits_long_extended <- bind_rows(df_benefits_long, df_second_glasses)

# Summarize second near vision glasses for cost calculations (2029)
df_NVL_second_29 <- df_second_glasses %>%
  filter((benefit_group == "success_NVL_CHW" | 
            benefit_group == "success_NVL_opto")
         & year == 2029) %>%
  group_by(country, country_code) %>%
  summarise(second_RM_29 = sum(count_success, na.rm = TRUE))

# Summarize second near vision glasses for cost calculations (2030)
df_NVL_second_30 <- df_second_glasses %>%
  filter((benefit_group == "success_NVL_CHW" | 
            benefit_group == "success_NVL_opto")
         & year == 2030) %>%
  group_by(country, country_code) %>%
  summarise(second_RM_30 = sum(count_success, na.rm = TRUE))

# Second pair of distance glasses dispensed by country (2029)
df_RE_second_29 <- df_second_glasses %>%
  filter((benefit_group == "success_mobref_RE" | 
            benefit_group == "success_RE_opto")
         & year == 2029) %>%
  group_by(country, country_code) %>%
  summarise(second_CM_29 = sum(count_success, na.rm = TRUE)) 

# Second pair of distance glasses dispensed by country (2030)
df_RE_second_30 <- df_second_glasses %>%
  filter((benefit_group == "success_mobref_RE" | 
            benefit_group == "success_RE_opto")
         & year == 2030) %>%
  group_by(country, country_code) %>%
  summarise(second_CM_30 = sum(count_success, na.rm = TRUE)) 

# Total second pairs of glasses dispensed
df_second_disp <- df_NVL_second_29 %>%
  left_join(df_NVL_second_30, by = c("country", "country_code")) %>%
  left_join(df_RE_second_29,  by = c("country", "country_code")) %>%
  left_join(df_RE_second_30,  by = c("country", "country_code"))

# ---------------------- Current Productivity Benefits -------------------------

# Calculate VI population by cause & boosts from correction (USD)
df_benefits_USD <- df_benefits_long_extended %>%
  mutate(emp_boost_USD = case_when(
    type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                "55 to 59", "60 to 64") & 
      severity %in% c("moderate", "severe", "blindness") ~ 
      emp_inc * EPR_rate * gni_value,
    TRUE ~ NA_real_), # NA for non-working age groups
    emp_cases = (emp_boost_USD / gni_value) * count_success,
    prod_boost_USD = case_when(
      type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                  "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                  "55 to 59", "60 to 64") & 
        severity %in% c("mild", "near vision loss") ~ 
        prod_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    prod_cases = (prod_boost_USD / gni_value) * count_success,
    care_msvi_boost_USD = case_when(
      severity %in% c("moderate", "severe") ~ msviCG_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    care_blind_boost_USD = case_when(
      severity == "blindness" ~ blindCG_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    msvi_blind_cases    = case_when(
      severity %in% c("moderate", "severe", "blindness") ~ count_success,
      TRUE ~ NA_real_),
    emp_gain_USD        = emp_boost_USD        * count_success * npv_mult,
    prod_gain_USD       = prod_boost_USD       * count_success * npv_mult,
    care_msvi_gain_USD  = care_msvi_boost_USD  * count_success * npv_mult_cg,
    care_blind_gain_USD = care_blind_boost_USD * count_success * npv_mult_cg,
  )

# Country current productivity summary
df_country_curr_prod <- df_benefits_USD %>%
  group_by(country, country_code, year) %>%
  summarise(region           = first(region,            na_rm = TRUE),
            income_group     = first(income_group,      na_rm = TRUE),
            income_subgroup  = first(income_subgroup,   na_rm = TRUE),
            priority_1       = first(priority_1,        na_rm = TRUE),
            emp_gain         = sum(emp_gain_USD,        na.rm = TRUE),
            prod_gain        = sum(prod_gain_USD,       na.rm = TRUE),
            care_msvi_gain   = sum(care_msvi_gain_USD,  na.rm = TRUE),
            care_blind_gain  = sum(care_blind_gain_USD, na.rm = TRUE),
            emp_cases        = sum(emp_cases,           na.rm = TRUE),
            prod_cases       = sum(prod_cases,          na.rm = TRUE),
            msvi_blind_cases = sum(msvi_blind_cases,    na.rm = TRUE),
            NVL_n_25         = sum(NVL_n_25,            na.rm = TRUE)
  ) %>%
  mutate(
    care_gain            = care_msvi_gain  + care_blind_gain,
    total_curr_prod_gain = emp_gain + prod_gain + care_gain)

# Annualized current productivity benefits (for results merging)
df_curr_prod_annual <- df_country_curr_prod %>% 
  mutate(year = substr(year, 3, 4)) %>%   # converts 2026 → "26"
  pivot_wider(
    id_cols     = country_code,
    names_from  = year,
    values_from = c(emp_gain, prod_gain, care_gain),
    names_glue  = "{.value}_{year}"
  ) %>%
  arrange(country_code) %>%
  mutate(
    emp_gain  = emp_gain_26 + emp_gain_27 + emp_gain_28 + 
                emp_gain_29 + emp_gain_30,
    prod_gain = prod_gain_26 + prod_gain_27 + prod_gain_28 + 
                prod_gain_29 + prod_gain_30,
    care_gain = care_gain_26 + care_gain_27 + care_gain_28 + 
                care_gain_29 + care_gain_30)


# ---------------------------- Fully eliminate VI ------------------------------

# Create subsamples for VI benefit groups (employment)
df_emp <- df_model_benefits %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64") & 
           severity %in% c("moderate", "severe", "blindness")) %>%
  group_by(country, country_code) %>%
  summarise(RE  = sum(RE_n_25,  na.rm = TRUE),
            cat = sum(cat_n_25, na.rm = TRUE),
            NVL = sum(NVL_n_25, na.rm = TRUE)) %>%
  mutate(VI = RE + cat + NVL)

# Create subsamples for VI benefit groups (occupational productivity)
df_prod <- df_model_benefits %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64") & 
           severity %in% c("mild", "near vision loss")) %>%
  group_by(country, country_code) %>%
  summarise(RE  = sum(RE_n_25,  na.rm = TRUE),
            cat = sum(cat_n_25, na.rm = TRUE),
            NVL = sum(NVL_n_25, na.rm = TRUE)) %>%
  mutate(VI = RE + cat + NVL)

# Create subsample for VI benefit groups (caregiving)
df_care <- df_model_benefits %>%
  filter(severity %in% c("moderate", "severe", "blindness")) %>%
  group_by(country, country_code) %>%
  summarise(RE  = sum(RE_n_25,  na.rm = TRUE),
            cat = sum(cat_n_25, na.rm = TRUE),
            NVL = sum(NVL_n_25, na.rm = TRUE)) %>%
  mutate(VI = RE + cat + NVL)

# Calculate benefits if VI were eliminated (USD)
df_eliminate_VI <- df_benefits_long_extended %>%
  filter(year == 2025) %>%
  mutate(
    emp_boost_USD = case_when(
      type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                  "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                  "55 to 59", "60 to 64") & 
        severity %in% c("moderate", "severe", "blindness") ~ 
        emp_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_), # NA for non-working age groups
    emp_boost_n = case_when(
      type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                  "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                  "55 to 59", "60 to 64") & 
        severity %in% c("moderate", "severe", "blindness") ~ 
        emp_inc * EPR_rate,
      TRUE ~ NA_real_),
    prod_boost_USD = case_when(
      type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                  "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                  "55 to 59", "60 to 64") & 
        severity %in% c("mild", "near vision loss") ~ 
        prod_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    care_msvi_boost_USD = case_when(
      severity %in% c("moderate", "severe") ~ msviCG_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    care_blind_boost_USD = case_when(
      severity == "blindness" ~ blindCG_inc * EPR_rate * gni_value,
      TRUE ~ NA_real_),
    care_boost_n = case_when(
      severity %in% c("moderate", "severe", "blindness") ~ EPR_rate,
      TRUE ~ NA_real_),
    msvi_blind_cases    = case_when(
      severity %in% c("moderate", "severe", "blindness") ~ count_success,
      TRUE ~ NA_real_),
  emp_gain_USD        = emp_boost_USD  * (RE_n_25 + cat_n_25) * npv_mult,
  prod_gain_USD       = prod_boost_USD * (RE_n_25 + cat_n_25  + NVL_n_25) * 
                        npv_mult,
  care_msvi_gain_USD  = care_msvi_boost_USD  * (RE_n_25 + cat_n_25) * 
                        npv_mult_cg,
  care_blind_gain_USD = care_blind_boost_USD * (RE_n_25 + cat_n_25) * 
                        npv_mult_cg,
  care_gain_USD       = care_msvi_gain_USD + care_blind_gain_USD)

emp_eliminate <- df_model_benefits %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64") & 
           severity %in% c("moderate", "severe", "blindness")) %>%
  mutate(emp_boost_n = emp_inc * EPR_rate,
         emp_n_check = (RE_n_30 + cat_n_30) * emp_boost_n)

care_eliminate <- df_model_benefits %>%
  filter(severity %in% c("moderate", "severe", "blindness")) %>%
  mutate(care_n = RE_n_30 + cat_n_30,
         care_n_adj = (RE_n_30 + cat_n_30) * EPR_rate)

# ----------------------- Future Productivity Benefits -------------------------

df_edu_full <- df_model_benefits %>%
  filter(type %in% c("5 to 9", "10 to 14") &
           cause_name == "Refractive disorders") %>%
  group_by(country_code, type) %>%
  summarise(number = sum(total_success, na.rm = TRUE)) %>%                      # Use RE_n_25 to check total VI elimination
  mutate(age_range = case_when(type == "5 to 9"   ~ "5_9",
                               type == "10 to 14" ~ "10_14"),
         start_age = case_when(
           age_range == "5_9"   ~ 5,
           age_range == "10_14" ~ 10
         ),
         end_age = case_when(
           age_range == "5_9"   ~ 9,
           age_range == "10_14" ~ 14
         )) %>%
  left_join(df_prim_sec_inc,   by = c("country_code", "age_range")) %>%
  left_join(df_discount,       by = "country_code") %>%
  left_join(recent_EPR,        by = "country_code") %>%
  left_join(df_GNIpc_proj_USD, by = "country_code")

# Convert to long format
df_longenr <- df_enr %>%
  pivot_longer(
    cols         = starts_with("NE_"),
    names_to     = "year",             # Create "year" column 
    names_prefix = "NE_",              # Remove "NE_" 
    values_to    = "enrollment_rate" 
  ) %>%
  mutate(year = as.numeric(year))  # Convert year to numeric

# Assign enrollment rate from most recent available year
df_recentenr <- df_longenr %>%
  group_by(country_code, Series) %>%
  filter(!is.na(enrollment_rate)) %>%
  arrange(desc(year)) %>%  # Arrange by year descending to inspect order
  summarize(
    recent_rate = enrollment_rate[which.max(year)],
    recent_year = year[which.max(year)],
    .groups = 'drop'
  )

# Separate columns for primary and secondary enrollment rates
df_finalenr <- df_recentenr %>%
  pivot_wider(
    names_from = Series,
    values_from = c(recent_rate, recent_year) # Fill columns with rates/years
  ) 

# Select necessary columns from edu_full and create lost learning variable
df_clean_edu <- df_edu_full %>%
  dplyr::select(country_code, disc_rate, EPR_rate, classification,
         income_group, region, age_range, start_age, end_age, number)%>%
  mutate(LL_impact  = params$benefits$LL_impact_EYOS)

# Move age range values to columns (1 row per country)
df_wide <- df_clean_edu %>%
  pivot_wider(
    names_from  = age_range,
    values_from = c(number, start_age, end_age)
  )

# Calculate projected income from age 18 to 64 for each age within bands
age_income_calc <- function(country, age_range, start_age, end_age, 
                            gni_values, disc_rate, EPR_rate) {
  
  results <- data.frame()  # empty data frame to store the results
  
  # Loop through each age within the current age bracket
  for (age in start_age:end_age) {
    
    # Calculate the year the child will turn 15 and 64
    age_15_year <- 2025 + (15 - age)
    age_64_year <- 2025 + (64 - age)
    
    # Ensure age_18_year does not go below 2024
    age_15_year <- max(age_15_year, 2025)
    
    # Generate sequence of years from 18 to 64
    years <- seq(age_15_year, age_64_year)
    
    # Convert years to column names
    year_columns <- paste0("gni_", years)
    
    # Extract GNIpc values for the relevant years
    gni_values_selected <- gni_values[year_columns]
    
    # Calculate present values
    income_values <- (gni_values_selected * EPR_rate) / 
      ((1 + disc_rate)^(years - 2025))
    
    # Sum present values to get total lifetime income for this age
    total_income <- sum(income_values)
    
    # Add results to the data frame
    results <- rbind(results, data.frame(
      country      = country,
      age_range    = age_range,
      current_age  = age,
      total_income = total_income
    ))
  }
  
  return(results)
}

# Apply across all rows to get income estimates for all ages
df_income_edu <- df_edu_full %>%
  rowwise() %>%
  mutate(
    income_data  = list(age_income_calc(
      country    = country_code,
      age_range  = age_range,
      start_age  = start_age,    # Pass start_age
      end_age    = end_age,      # Pass end_age
      gni_values = across(starts_with("gni_")),  # Pass GNI values as a list
      disc_rate  = disc_rate,
      EPR_rate   = EPR_rate
    ))
  ) %>%
  unnest(income_data, names_sep = "_nested") %>%
  ungroup()

# Rename columns
df_income_edu$current_age  <- df_income_edu$income_data_nestedcurrent_age
df_income_edu$total_income <- df_income_edu$income_data_nestedtotal_income

# Select columns to keep
df_income_edu <- df_income_edu %>%
  dplyr::select(country_code, current_age, total_income)

# 1 column per country
df_wideresults <- df_income_edu %>%
  pivot_wider(
    names_from  = current_age,    # values to become new column names
    values_from = total_income    # values to fill the new columns
  )

# add "age_" to age columns
rename_cols    <- as.character(5:14)
df_wideresults <- df_wideresults %>%
  rename_with(.fn = ~ paste0("age_", .), .cols = rename_cols)                   # (all_of(rename_cols))

# Organize column names
sorted_columns <- mixedsort(names(df_wideresults))

# Reorder
df_wideresults <- df_wideresults %>%
  dplyr::select(all_of(sorted_columns))

# Create df for merging
df_resultmerge <- df_wide %>%
  dplyr::select(country_code, classification, income_group, 
         region, disc_rate, EPR_rate, LL_impact)

# results df
df_results <- df_resultmerge %>%
  left_join(df_wideresults, by = "country_code") %>%
  filter(!is.na(classification))

# Add enrollment rates
df_results <- df_results %>%
  left_join(df_finalenr, by = "country_code")

# Calculate regional averages for primary and secondary enrollment rates
region_averages <- df_results %>%
  group_by(region) %>%
  summarize(
    avg_prim_enr = mean(recent_rate_prim_enr, na.rm = TRUE),
    avg_sec_enr  = mean(recent_rate_sec_enr, na.rm = TRUE)
  )

#  Replace NAs with regional averages
df_results <- df_results %>%
  left_join(region_averages, by = "region") %>%
  mutate(
    recent_rate_prim_enr = ifelse(is.na(recent_rate_prim_enr), avg_prim_enr, 
                                  recent_rate_prim_enr),
    recent_rate_sec_enr  = ifelse(is.na(recent_rate_sec_enr), avg_sec_enr, 
                                  recent_rate_sec_enr)
  ) %>%
  dplyr::select(-avg_prim_enr, -avg_sec_enr)

# Switch to long form
df_long <- df_results %>%
  pivot_longer(
    cols = starts_with("age_"), 
    names_to = "age", 
    names_prefix = "age_",  # Removes "age_" from the column names
    values_to = "expected_income"
  )

# Add country specific return on education
df_long <- df_long %>%
  left_join(df_educ, by = "country_code")

# Make age numeric and calculate year specific benefit
df_long <- df_long %>%
  mutate(
    age = as.numeric(age),
    year_increase = LL_impact * (edu_return / 100),
    benefit       = ((1 + year_increase)^(14 - age + 1))
  )

# calculate URE loss
# Apply different rates based on age groups and calculate adjusted income
df_long <- df_long %>%
  mutate(
    URE_income = case_when(
      age >= 5  & age <= 11 ~ expected_income / benefit,
      age >= 12 & age <= 14 ~ expected_income / benefit
    ),
    REC_gain   = case_when(
      age >= 5  & age <= 11  ~ (expected_income - URE_income) * 
        (recent_rate_prim_enr / 100),
      age >= 12 & age <= 14 ~ (expected_income - URE_income) * 
        (recent_rate_sec_enr / 100)
    )
  )

# Define the age ranges and their corresponding midpoints
age_midpoints_edu <- data.frame(
  age_range = c("5_9", "10_14"),
  midpoint = c(7, 12)
)

# Merge the midpoints with df_clean_edu
df_clean_edu <- df_clean_edu %>%
  left_join(age_midpoints_edu, by = "age_range")

# interpolate "number" across all years and adjust to sum up correctly
interpolate_and_adjust <- function(age_ranges, numbers) {
  # Define the full age sequence (0 to 14)
  ages <- 5:14
  
  # Linear interpolation across all midpoints and numbers
  interpolated_values <- approx(x = age_ranges, 
                                y = numbers, 
                                xout = ages, 
                                rule = 2)$y
  
  # Sum for each of the original age bands to ensure they match total
  bands <- list(
    "5_9"   = 5:9,
    "10_14" = 10:14
  )
  
  # Adjust values so that they sum up correctly within each band
  for (band in names(bands)) {
    band_ages <- bands[[band]]
    band_sum <- sum(interpolated_values[band_ages - 4]) # for 1-based indexing
    total_for_band <- numbers[which(
      age_ranges == age_midpoints_edu$midpoint[which(
        age_midpoints_edu$age_range == band
      )]
    )]
    interpolated_values[band_ages - 4] <- interpolated_values[band_ages - 4] / 
      band_sum * total_for_band
  }
  
  return(data.frame(age = ages, interpolated_number = interpolated_values))
}

# Apply interpolation / adjustment function across entire data frame
df_interpolated <- df_clean_edu %>%
  group_by(country_code) %>%
  summarize(
    interpolated_distribution = list(interpolate_and_adjust(midpoint, number))
  ) %>%
  unnest(interpolated_distribution) %>%
  ungroup()

# Merge for full data frame
df_full_edu <- df_long %>%
  left_join(df_interpolated, by = c("country_code", "age")) %>%
  filter(!is.na(classification) & 
           !(age %in% 0:4))

# Prevalence factor
edu_factor <- 1

# Include age specific years of benefit
df_full_edu <- df_full_edu %>%
  mutate(
    benefit_years = case_when(
      age == 14 ~ 1,
      age == 13 ~ 2,
      age == 12 ~ 3,
      age == 11 ~ 4,
      age == 10 ~ 5,
      age == 9  ~ 6,
      age == 8  ~ 7,
      age == 7  ~ 8,
      age == 6  ~ 9,
      age == 5  ~ 10
    ),
    interpolated_number = interpolated_number * edu_factor,
    URE_cost = (REC_gain / benefit_years) * interpolated_number,
    cost_nby = REC_gain * interpolated_number,
    inc_5    = ifelse(age == 5, (REC_gain / URE_income) * 100, NA)
  )

# Calculate the expected years of schooling loss
df_full_edu <- df_full_edu %>%
  mutate(
    enroll_rate = case_when(
      age <= 11 ~ recent_rate_prim_enr / 100, 
      age >= 12 ~ recent_rate_sec_enr / 100 
    ),
    schooling_loss = (interpolated_number * enroll_rate) * LL_impact,
    age_group = case_when(
      age <= 11 ~ "5-11",
      age >= 12 ~ "12-14"
    )
  )

# Summarize cost_URE for each country
df_cost <- df_full_edu %>%
  group_by(country_code) %>%
  summarize(total_cost_1yr  = sum(URE_cost, na.rm = TRUE),
            total_cost_URE  = sum(cost_nby),
            total_cost_EYOS = sum(schooling_loss, na.rm = TRUE),
            number_RE       = sum(interpolated_number, na.rm = TRUE),
            count_5_11      = sum(case_when(
              age >= 5  & age <= 11 ~ interpolated_number, TRUE ~ 0), 
              na.rm = TRUE),
            count_12_14     = sum(case_when(
              age >= 12 & age <= 14 ~ interpolated_number, TRUE ~ 0), 
              na.rm = TRUE),
            avg_5_11        = mean(case_when(
              age >= 5  & age <= 11 ~ REC_gain, TRUE ~ 0), 
              na.rm = TRUE),
            avg_12_14       = mean(case_when(
              age >= 12 & age <= 14 ~ REC_gain, TRUE ~ 0), 
              na.rm = TRUE),
            inc_5_11        = mean(case_when(
              age >= 5 & age <= 11 ~ expected_income, TRUE ~ 0),
              na.rm = TRUE),
            UREinc_5_11     = mean(case_when(
              age >= 5 & age <= 11 ~ URE_income, TRUE ~ 0),
              na.rm = TRUE),
            inc5_perc       = mean(inc_5, na.rm = TRUE)
  )

# Create df for merging with results
df_widemerge <- df_wide %>%
  dplyr::select(country_code, region, classification, income_group) %>%
  filter(!is.na(region))

# Merge for results df
df_result_edu <- df_cost %>%
  left_join(df_widemerge, by = "country_code")

# Create age group results
df_age_group <- df_full_edu %>%
  group_by(age_group) %>%
  summarize(
    count      = n(),
    total_EYOS = sum(schooling_loss, na.rm = TRUE),
    total_1yr  = sum(URE_cost, na.rm = TRUE),
    total_URE  = sum(cost_nby, na.rm = TRUE),
    number_RE  = sum(interpolated_number, na.rm = TRUE),
    perURE_1yr = total_1yr / number_RE,
    perURE     = total_URE / number_RE
  )

# Calculate prevalence reduction for year breakdown
df_model_school <- df_model_full %>%
  filter(type %in% c("5 to 9", "10 to 14")
  ) %>%
  group_by(country, country_code) %>%
  summarise(
    ## Extra successfully treated ~ Distance RE - VC refractionist / Optometrist
    success_RE_opto_25  = sum(success_RE_opto_25,    na.rm = TRUE),
    success_RE_opto_26  = sum(success_RE_opto_26,    na.rm = TRUE),
    success_RE_opto_27  = sum(success_RE_opto_27,    na.rm = TRUE),
    success_RE_opto_28  = sum(success_RE_opto_28,    na.rm = TRUE),
    success_RE_opto_29  = sum(success_RE_opto_29,    na.rm = TRUE),
    success_RE_opto_30  = sum(success_RE_opto_30,    na.rm = TRUE),
    ## Extra successfully treated ~ Distance RE - Mobile Refractionist
    success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
    success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
    success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
    success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
    success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
    success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
    ## Extra successfully treated ~ Near RE - CHW
    success_NVL_CHW_25   = sum(success_NVL_CHW_25,   na.rm = TRUE),
    success_NVL_CHW_26   = sum(success_NVL_CHW_26,   na.rm = TRUE),
    success_NVL_CHW_27   = sum(success_NVL_CHW_27,   na.rm = TRUE),
    success_NVL_CHW_28   = sum(success_NVL_CHW_28,   na.rm = TRUE),
    success_NVL_CHW_29   = sum(success_NVL_CHW_29,   na.rm = TRUE),
    success_NVL_CHW_30   = sum(success_NVL_CHW_30,   na.rm = TRUE),
    ## Extra successfully treated ~ Near RE - Optometrist
    success_NVL_opto_25  = sum(success_NVL_opto_25,  na.rm = TRUE),
    success_NVL_opto_26  = sum(success_NVL_opto_26,  na.rm = TRUE),
    success_NVL_opto_27  = sum(success_NVL_opto_27,  na.rm = TRUE),
    success_NVL_opto_28  = sum(success_NVL_opto_28,  na.rm = TRUE),
    success_NVL_opto_29  = sum(success_NVL_opto_29,  na.rm = TRUE),
    success_NVL_opto_30  = sum(success_NVL_opto_30,  na.rm = TRUE),
    ## Extra successfully treated ~ Cataract - Surgeon
    success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
    success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
    success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
    success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
    success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
    success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
    # RE prevalence counts (counterfactual)
    RE_n_25     = sum(RE_n_25,     na.rm = TRUE),
    RE_n_26     = sum(RE_n_26,     na.rm = TRUE),
    RE_n_27     = sum(RE_n_27,     na.rm = TRUE),
    RE_n_28     = sum(RE_n_28,     na.rm = TRUE),
    RE_n_29     = sum(RE_n_29,     na.rm = TRUE),
    RE_n_30     = sum(RE_n_30,     na.rm = TRUE),
    # RE flow
    RE_flow_25  = sum(RE_flow_25,  na.rm = TRUE),
    RE_flow_26  = sum(RE_flow_26,  na.rm = TRUE),
    RE_flow_27  = sum(RE_flow_27,  na.rm = TRUE),
    RE_flow_28  = sum(RE_flow_28,  na.rm = TRUE),
    RE_flow_29  = sum(RE_flow_29,  na.rm = TRUE),
    RE_flow_30  = sum(RE_flow_30,  na.rm = TRUE),
    # Near vision loss prevalence counts (counterfactual)
    NVL_n_25    = sum(NVL_n_25,    na.rm = TRUE),
    NVL_n_26    = sum(NVL_n_26,    na.rm = TRUE),
    NVL_n_27    = sum(NVL_n_27,    na.rm = TRUE),
    NVL_n_28    = sum(NVL_n_28,    na.rm = TRUE),
    NVL_n_29    = sum(NVL_n_29,    na.rm = TRUE),
    NVL_n_30    = sum(NVL_n_30,    na.rm = TRUE),
    # NVL flow
    NVL_flow_25 = sum(NVL_flow_25, na.rm = TRUE),
    NVL_flow_26 = sum(NVL_flow_26, na.rm = TRUE),
    NVL_flow_27 = sum(NVL_flow_27, na.rm = TRUE),
    NVL_flow_28 = sum(NVL_flow_28, na.rm = TRUE),
    NVL_flow_29 = sum(NVL_flow_29, na.rm = TRUE),
    NVL_flow_30 = sum(NVL_flow_30, na.rm = TRUE),
  ) %>%
  left_join(df_result_edu, by = "country_code") %>%
  # Optometrists Productivity (unconstrained)
  mutate(
    # Distance RE
    ICP_RE_25  = RE_n_25,
    ICP_RE_26  = ICP_RE_25 + RE_flow_26 - 
                 success_RE_opto_26 - success_mobref_RE_26,
    ICP_RE_27  = ICP_RE_26 + RE_flow_27 - 
                 success_RE_opto_27 - success_mobref_RE_27,
    ICP_RE_28  = ICP_RE_27 + RE_flow_28 - 
                 success_RE_opto_28 - success_mobref_RE_28,
    ICP_RE_29  = ICP_RE_28 + RE_flow_29 - 
                 success_RE_opto_29 - success_mobref_RE_29,
    ICP_RE_30  = ICP_RE_29 + RE_flow_30 - 
                 success_RE_opto_30 - success_mobref_RE_30,
    # Near RE
    ICP_NVL_25 = NVL_n_25,
    ICP_NVL_26 = ICP_NVL_25 + NVL_flow_26 - 
                 success_NVL_CHW_26 - success_NVL_opto_26,
    ICP_NVL_27 = ICP_NVL_26 + NVL_flow_27 - 
                 success_NVL_CHW_27 - success_NVL_opto_27,
    ICP_NVL_28 = ICP_NVL_27 + NVL_flow_28 - 
                 success_NVL_CHW_28 - success_NVL_opto_28,
    ICP_NVL_29 = ICP_NVL_28 + NVL_flow_29 - 
                 success_NVL_CHW_29 - success_NVL_opto_29,
    ICP_NVL_30 = ICP_NVL_29 + NVL_flow_30 - 
                 success_NVL_CHW_30 - success_NVL_opto_30,
    # Crude reduction
    reduction_25  = RE_n_25 + NVL_n_25 - (ICP_RE_25 + ICP_NVL_25),
    reduction_26  = RE_n_26 + NVL_n_26 - (ICP_RE_26 + ICP_NVL_26),
    reduction_27  = RE_n_27 + NVL_n_27 - (ICP_RE_27 + ICP_NVL_27),
    reduction_28  = RE_n_28 + NVL_n_28 - (ICP_RE_28 + ICP_NVL_28),
    reduction_29  = RE_n_29 + NVL_n_29 - (ICP_RE_29 + ICP_NVL_29),
    reduction_30  = RE_n_30 + NVL_n_30 - (ICP_RE_30 + ICP_NVL_30),
    tot_reduction = reduction_25 + reduction_26 + reduction_27 + 
                    reduction_28 + reduction_29 + reduction_30,
    # Proportion of reduction attributable to each year
    red_prop_25   = reduction_25 / tot_reduction,
    red_prop_26   = reduction_26 / tot_reduction,
    red_prop_27   = reduction_27 / tot_reduction,
    red_prop_28   = reduction_28 / tot_reduction,
    red_prop_29   = reduction_29 / tot_reduction,
    red_prop_30   = reduction_30 / tot_reduction,
    # Total cost by year
    total_1yr_25  = total_cost_1yr * red_prop_25,
    total_1yr_26  = total_cost_1yr * red_prop_26,
    total_1yr_27  = total_cost_1yr * red_prop_27,
    total_1yr_28  = total_cost_1yr * red_prop_28,
    total_1yr_29  = total_cost_1yr * red_prop_29,
    total_1yr_30  = total_cost_1yr * red_prop_30,
    # Total EYOS by year
    total_EYOS_25 = total_cost_EYOS * red_prop_25,
    total_EYOS_26 = total_cost_EYOS * red_prop_26,
    total_EYOS_27 = total_cost_EYOS * red_prop_27,
    total_EYOS_28 = total_cost_EYOS * red_prop_28,
    total_EYOS_29 = total_cost_EYOS * red_prop_29,
    total_EYOS_30 = total_cost_EYOS * red_prop_30,
    # Number of kids with corrected vision
    total_count   = count_5_11  + count_12_14,
    tot_count_30  = total_count * red_prop_30,
    edu_gain      = total_1yr_26 + total_1yr_27 + total_1yr_28 + 
                    total_1yr_29 + total_1yr_30,
    EYOS_gain     = total_EYOS_26 + total_EYOS_27 + total_EYOS_28 + 
                    total_EYOS_29 + total_EYOS_30
  ) %>%
  dplyr::select(country, country_code, count_5_11, count_12_14, total_count,
         total_1yr_26:total_1yr_30, total_EYOS_26:total_EYOS_30,
         tot_count_30, edu_gain, EYOS_gain)

# ======================= 6. Non-monetized Benefits ============================

# ---------------------------- Traffic Accidents -------------------------------

# PAF = (Pe * (RR - 1)) / (1 + Pe * (RR - 1))
# Risk Ratio = 1.46
# Mean prevalence for commercial drivers (Piyasena) = 13.2%

# Total population
df_pop_driv <- df_pop_drivers %>%
  group_by(country_code) %>%
  summarise(pop_25 = sum(pop_25, na.rm = TRUE),
            pop_26 = sum(pop_26, na.rm = TRUE),
            pop_27 = sum(pop_27, na.rm = TRUE),
            pop_28 = sum(pop_28, na.rm = TRUE),
            pop_29 = sum(pop_29, na.rm = TRUE),
            pop_30 = sum(pop_30, na.rm = TRUE)
  )

# Aggregate by country
df_model_drivers <- df_model_benefits %>%
  filter(type %in% c("20 to 24", "25 to 29", "30 to 34", "35 to 39", 
                     "40 to 44", "45 to 49", "50 to 54", "55 to 59", 
                     "60 to 64", "65 to 69", "70 to 74") 
         & severity %in% c("mild", "moderate")
  ) %>%
  group_by(country, country_code) %>%
  summarise(
    ## Extra successfully treated ~ Distance RE - VC refractionist / Optometrist
    success_RE_opto_25  = sum(success_RE_opto_25,    na.rm = TRUE),
    success_RE_opto_26  = sum(success_RE_opto_26,    na.rm = TRUE),
    success_RE_opto_27  = sum(success_RE_opto_27,    na.rm = TRUE),
    success_RE_opto_28  = sum(success_RE_opto_28,    na.rm = TRUE),
    success_RE_opto_29  = sum(success_RE_opto_29,    na.rm = TRUE),
    success_RE_opto_30  = sum(success_RE_opto_30,    na.rm = TRUE),
    ## Extra successfully treated ~ Distance RE - Mobile refractionist
    success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
    success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
    success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
    success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
    success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
    success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
    ## Extra successfully treated ~ Cataract - Surgeon
    success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
    success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
    success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
    success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
    success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
    success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
    # RE prevalence counts (counterfactual)
    RE_n_25     = sum(RE_n_25,     na.rm = TRUE),
    RE_n_26     = sum(RE_n_26,     na.rm = TRUE),
    RE_n_27     = sum(RE_n_27,     na.rm = TRUE),
    RE_n_28     = sum(RE_n_28,     na.rm = TRUE),
    RE_n_29     = sum(RE_n_29,     na.rm = TRUE),
    RE_n_30     = sum(RE_n_30,     na.rm = TRUE),
    # RE flow
    RE_flow_25  = sum(RE_flow_25,  na.rm = TRUE),
    RE_flow_26  = sum(RE_flow_26,  na.rm = TRUE),
    RE_flow_27  = sum(RE_flow_27,  na.rm = TRUE),
    RE_flow_28  = sum(RE_flow_28,  na.rm = TRUE),
    RE_flow_29  = sum(RE_flow_29,  na.rm = TRUE),
    RE_flow_30  = sum(RE_flow_30,  na.rm = TRUE),
    # Cataract prevalence counts (counterfactual)
    cat_n_25    = sum(cat_n_25,    na.rm = TRUE),
    cat_n_26    = sum(cat_n_26,    na.rm = TRUE),
    cat_n_27    = sum(cat_n_27,    na.rm = TRUE),
    cat_n_28    = sum(cat_n_28,    na.rm = TRUE),
    cat_n_29    = sum(cat_n_29,    na.rm = TRUE),
    cat_n_30    = sum(cat_n_30,    na.rm = TRUE),
    # Cataract flow
    cat_flow_25 = sum(cat_flow_25, na.rm = TRUE),
    cat_flow_26 = sum(cat_flow_26, na.rm = TRUE),
    cat_flow_27 = sum(cat_flow_27, na.rm = TRUE),
    cat_flow_28 = sum(cat_flow_28, na.rm = TRUE),
    cat_flow_29 = sum(cat_flow_29, na.rm = TRUE),
    cat_flow_30 = sum(cat_flow_30, na.rm = TRUE)
  ) %>%
  left_join(df_pop_driv, by = "country_code") %>%
  # Optometrists Productivity (unconstrained)
  mutate(# Distance RE
    ICP_RE_25  = RE_n_25,
    ICP_RE_26  = ICP_RE_25 + (RE_n_26 - RE_n_25) - 
                 success_RE_opto_26 - success_mobref_RE_26,
    ICP_RE_27  = ICP_RE_26 + (RE_n_27 - RE_n_26) - 
                 success_RE_opto_27 - success_mobref_RE_27,
    ICP_RE_28  = ICP_RE_27 + (RE_n_28 - RE_n_27) - 
                 success_RE_opto_28 - success_mobref_RE_28,
    ICP_RE_29  = ICP_RE_28 + (RE_n_29 - RE_n_28) - 
                 success_RE_opto_29 - success_mobref_RE_29,
    ICP_RE_30  = ICP_RE_29 + (RE_n_30 - RE_n_29) - 
                 success_RE_opto_30 - success_mobref_RE_30,
    # Cataract
    ICP_cat_25 = cat_n_25,
    ICP_cat_26 = ICP_cat_25 + (cat_n_26 - cat_n_25) - success_cat_surg_26,
    ICP_cat_27 = ICP_cat_26 + (cat_n_27 - cat_n_26) - success_cat_surg_27,
    ICP_cat_28 = ICP_cat_27 + (cat_n_28 - cat_n_27) - success_cat_surg_28,
    ICP_cat_29 = ICP_cat_28 + (cat_n_29 - cat_n_28) - success_cat_surg_29,
    ICP_cat_30 = ICP_cat_29 + (cat_n_30 - cat_n_29) - success_cat_surg_30,
    BL_prev_26 = RE_n_26    + cat_n_26,
    BL_prev_27 = RE_n_27    + cat_n_27,
    BL_prev_28 = RE_n_28    + cat_n_28,
    BL_prev_29 = RE_n_29    + cat_n_29,
    BL_prev_30 = RE_n_30    + cat_n_30,
    IC_prev_26 = ICP_RE_26  + ICP_cat_26,
    IC_prev_27 = ICP_RE_27  + ICP_cat_27,
    IC_prev_28 = ICP_RE_28  + ICP_cat_28,
    IC_prev_29 = ICP_RE_29  + ICP_cat_29,
    IC_prev_30 = ICP_RE_30  + ICP_cat_30,
    BL_rate_26 = BL_prev_26 / pop_26,
    BL_rate_27 = BL_prev_27 / pop_27,
    BL_rate_28 = BL_prev_28 / pop_28,
    BL_rate_29 = BL_prev_29 / pop_29,
    BL_rate_30 = BL_prev_30 / pop_30,
    IC_rate_26 = IC_prev_26 / pop_26,
    IC_rate_27 = IC_prev_27 / pop_27,
    IC_rate_28 = IC_prev_28 / pop_28,
    IC_rate_29 = IC_prev_29 / pop_29,
    IC_rate_30 = IC_prev_30 / pop_30
  ) 

# Prep road mortality data (cause)
df_road_cause <- df_road_mort_cause %>%
  left_join(country_IDs,      by = "location_id") %>%
  left_join(df_road_occ_risk, by = "country_code") %>%
  filter(sex.x == "Both" & country_code %in% df_IC$country_code) %>%
  mutate(road_cause = case_when(!is.na(road_cause_n) ~ 
                                  pmax(road_cause_n - road_occ_risk, 0),
                                TRUE ~ NA))

# Grouped road mortality (cause)
df_road_cause_grp <- df_road_cause %>%
  group_by(country, country_code) %>%
  summarise(road_cause = sum(road_cause, na.rm = TRUE))

# Extract driver risk parameters from params
RR_drivers <- params$benefits$RR_drivers

# Calculate PAF (mild to moderate / 20 to 55)
df_driv_PAF <- df_model_drivers %>%
  left_join(df_road_cause_grp, by = "country_code") %>%
  left_join(df_total_pop,      by = "country_code") %>%
  mutate(RR_drivers       = RR_drivers,
         BL_PAF_26        = (BL_rate_26 * (RR_drivers - 1)) /
           (BL_rate_26 * (RR_drivers - 1) + 1),
         BL_PAF_27        = (BL_rate_27 * (RR_drivers - 1)) /
           (BL_rate_27 * (RR_drivers - 1) + 1),
         BL_PAF_28        = (BL_rate_28 * (RR_drivers - 1)) /
           (BL_rate_28 * (RR_drivers - 1) + 1),
         BL_PAF_29        = (BL_rate_29 * (RR_drivers - 1)) /
           (BL_rate_29 * (RR_drivers - 1) + 1),
         BL_PAF_30        = (BL_rate_30 * (RR_drivers - 1)) /
           (BL_rate_30 * (RR_drivers - 1) + 1),
         IC_PAF_26        = (IC_rate_26 * (RR_drivers - 1)) /
           (IC_rate_26 * (RR_drivers - 1) + 1),
         IC_PAF_27        = (IC_rate_27 * (RR_drivers - 1)) /
           (IC_rate_27 * (RR_drivers - 1) + 1),
         IC_PAF_28        = (IC_rate_28 * (RR_drivers - 1)) /
           (IC_rate_28 * (RR_drivers - 1) + 1),
         IC_PAF_29        = (IC_rate_29 * (RR_drivers - 1)) /
           (IC_rate_29 * (RR_drivers - 1) + 1),
         IC_PAF_30        = (IC_rate_30 * (RR_drivers - 1)) /
           (IC_rate_30 * (RR_drivers - 1) + 1),
         road_cause_26    = (tot_pop_26 / tot_pop_25) * road_cause,
         road_cause_27    = (tot_pop_27 / tot_pop_25) * road_cause,
         road_cause_28    = (tot_pop_28 / tot_pop_25) * road_cause,
         road_cause_29    = (tot_pop_29 / tot_pop_25) * road_cause,
         road_cause_30    = (tot_pop_30 / tot_pop_25) * road_cause,
         BL_att_mort_26   = BL_PAF_26 * road_cause_26,
         BL_att_mort_27   = BL_PAF_27 * road_cause_27,
         BL_att_mort_28   = BL_PAF_28 * road_cause_28,
         BL_att_mort_29   = BL_PAF_29 * road_cause_29,
         BL_att_mort_30   = BL_PAF_30 * road_cause_30,
         IC_att_mort_26   = IC_PAF_26 * road_cause_26,
         IC_att_mort_27   = IC_PAF_27 * road_cause_27,
         IC_att_mort_28   = IC_PAF_28 * road_cause_28,
         IC_att_mort_29   = IC_PAF_29 * road_cause_29,
         IC_att_mort_30   = IC_PAF_30 * road_cause_30,
         att_mort_diff_26 = BL_att_mort_26 - IC_att_mort_26,
         att_mort_diff_27 = BL_att_mort_27 - IC_att_mort_27,
         att_mort_diff_28 = BL_att_mort_28 - IC_att_mort_28,
         att_mort_diff_29 = BL_att_mort_29 - IC_att_mort_29,
         att_mort_diff_30 = BL_att_mort_30 - IC_att_mort_30
  )

# Commercial driver prevalence rate (from params)
comm_driv_prev <- params$benefits$comm_driv_prev

# Aggregate by country
df_comm_drivers <- df_model_benefits %>%
  filter(type %in% c("20 to 24", "25 to 29", "30 to 34", "35 to 39", 
                     "40 to 44", "45 to 49", "50 to 54") 
         & severity %in% c("mild", "moderate") & sex == "Male"
  ) %>%
  mutate(RE_flow_25  = RE_flow_25  * severity_share,
         RE_flow_26  = RE_flow_26  * severity_share,
         RE_flow_27  = RE_flow_27  * severity_share,
         RE_flow_28  = RE_flow_28  * severity_share,
         RE_flow_29  = RE_flow_29  * severity_share,
         RE_flow_30  = RE_flow_30  * severity_share,
         cat_flow_25 = cat_flow_25 * severity_share,
         cat_flow_26 = cat_flow_26 * severity_share,
         cat_flow_27 = cat_flow_27 * severity_share,
         cat_flow_28 = cat_flow_28 * severity_share,
         cat_flow_29 = cat_flow_29 * severity_share,
         cat_flow_30 = cat_flow_30 * severity_share) %>%
  group_by(country, country_code, sex) %>%
  summarise(
    ## Extra successfully treated ~ Distance RE - VC refractionist / Optometrist
    success_RE_opto_25   = sum(success_RE_opto_25,    na.rm = TRUE),
    success_RE_opto_26   = sum(success_RE_opto_26,    na.rm = TRUE),
    success_RE_opto_27   = sum(success_RE_opto_27,    na.rm = TRUE),
    success_RE_opto_28   = sum(success_RE_opto_28,    na.rm = TRUE),
    success_RE_opto_29   = sum(success_RE_opto_29,    na.rm = TRUE),
    success_RE_opto_30   = sum(success_RE_opto_30,    na.rm = TRUE),
    ## Extra successfully treated ~ Distance RE - Mobile Refractionist
    success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
    success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
    success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
    success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
    success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
    success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
    ## Extra successfully treated ~ Cataract - Surgeon
    success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
    success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
    success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
    success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
    success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
    success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
    # RE prevalence counts (counterfactual)
    RE_n_25  = sum(RE_n_25,     na.rm = TRUE),
    RE_n_26  = sum(RE_n_26,     na.rm = TRUE),
    RE_n_27  = sum(RE_n_27,     na.rm = TRUE),
    RE_n_28  = sum(RE_n_28,     na.rm = TRUE),
    RE_n_29  = sum(RE_n_29,     na.rm = TRUE),
    RE_n_30  = sum(RE_n_30,     na.rm = TRUE),
    # Cataract prevalence counts (counterfactual)
    cat_n_25 = sum(cat_n_25,    na.rm = TRUE),
    cat_n_26 = sum(cat_n_26,    na.rm = TRUE),
    cat_n_27 = sum(cat_n_27,    na.rm = TRUE),
    cat_n_28 = sum(cat_n_28,    na.rm = TRUE),
    cat_n_29 = sum(cat_n_29,    na.rm = TRUE),
    cat_n_30 = sum(cat_n_30,    na.rm = TRUE)
  ) %>%
  left_join(df_pop_comm, by = "country_code") %>%
  # Optometrists Productivity (unconstrained)
  mutate(
    # Distance RE
    ICP_RE_25  = RE_n_25,
    ICP_RE_26  = ICP_RE_25 + (RE_n_26 - RE_n_25) - 
                 success_RE_opto_26 - success_mobref_RE_26,
    ICP_RE_27  = ICP_RE_26 + (RE_n_27 - RE_n_26) - 
                 success_RE_opto_27 - success_mobref_RE_27,
    ICP_RE_28  = ICP_RE_27 + (RE_n_28 - RE_n_27) - 
                 success_RE_opto_28 - success_mobref_RE_28,
    ICP_RE_29  = ICP_RE_28 + (RE_n_29 - RE_n_28) - 
                 success_RE_opto_29 - success_mobref_RE_29,
    ICP_RE_30  = ICP_RE_29 + (RE_n_30 - RE_n_29) - 
                 success_RE_opto_30 - success_mobref_RE_30,
    # Cataract
    ICP_cat_25 =  cat_n_25,
    ICP_cat_26 =  ICP_cat_25 + (cat_n_26 - cat_n_25) - success_cat_surg_26,
    ICP_cat_27 =  ICP_cat_26 + (cat_n_27 - cat_n_26) - success_cat_surg_27,
    ICP_cat_28 =  ICP_cat_27 + (cat_n_28 - cat_n_27) - success_cat_surg_28,
    ICP_cat_29 =  ICP_cat_28 + (cat_n_29 - cat_n_28) - success_cat_surg_29,
    ICP_cat_30 =  ICP_cat_29 + (cat_n_30 - cat_n_29) - success_cat_surg_30,
    BL_prev_26 =  RE_n_26    + cat_n_26,
    BL_prev_27 =  RE_n_27    + cat_n_27,
    BL_prev_28 =  RE_n_28    + cat_n_28,
    BL_prev_29 =  RE_n_29    + cat_n_29,
    BL_prev_30 =  RE_n_30    + cat_n_30,
    IC_prev_26 =  ICP_RE_26  + ICP_cat_26,
    IC_prev_27 =  ICP_RE_27  + ICP_cat_27,
    IC_prev_28 =  ICP_RE_28  + ICP_cat_28,
    IC_prev_29 =  ICP_RE_29  + ICP_cat_29,
    IC_prev_30 =  ICP_RE_30  + ICP_cat_30,
    IC_rate_26 = (IC_prev_26 / BL_prev_26) * comm_driv_prev,
    IC_rate_27 = (IC_prev_27 / BL_prev_27) * comm_driv_prev,
    IC_rate_28 = (IC_prev_28 / BL_prev_28) * comm_driv_prev,
    IC_rate_29 = (IC_prev_29 / BL_prev_29) * comm_driv_prev,
    IC_rate_30 = (IC_prev_30 / BL_prev_30) * comm_driv_prev
  )

# Calculate PAF (Mild to moderate / 20 to 55)
df_comm_PAF <- df_comm_drivers %>%
  left_join(df_road_cause, by = "country_code") %>%
  left_join(df_total_pop,  by = "country_code") %>%
  mutate(RR_drivers       = RR_drivers,
         PAF_BL_26        = (comm_driv_prev * (RR_drivers - 1)) /
           (comm_driv_prev * (RR_drivers - 1) + 1),
         PAF_BL_27        = (comm_driv_prev * (RR_drivers - 1)) /
           (comm_driv_prev * (RR_drivers - 1) + 1),
         PAF_BL_28        = (comm_driv_prev * (RR_drivers - 1)) /
           (comm_driv_prev * (RR_drivers - 1) + 1),
         PAF_BL_29        = (comm_driv_prev * (RR_drivers - 1)) /
           (comm_driv_prev * (RR_drivers - 1) + 1),
         PAF_BL_30        = (comm_driv_prev * (RR_drivers - 1)) /
           (comm_driv_prev * (RR_drivers - 1) + 1),
         PAF_IC_26        = (IC_rate_26     * (RR_drivers - 1)) /
           (IC_rate_26     * (RR_drivers - 1) + 1),
         PAF_IC_27        = (IC_rate_27     * (RR_drivers - 1)) /
           (IC_rate_27     * (RR_drivers - 1) + 1),
         PAF_IC_28        = (IC_rate_28     * (RR_drivers - 1)) /
           (IC_rate_28     * (RR_drivers - 1) + 1),
         PAF_IC_29        = (IC_rate_29     * (RR_drivers - 1)) /
           (IC_rate_29     * (RR_drivers - 1) + 1),
         PAF_IC_30        = (IC_rate_30     * (RR_drivers - 1)) /
           (IC_rate_30     * (RR_drivers - 1) + 1),
         road_occ_risk_26 = (tot_pop_26 / tot_pop_25) * road_occ_risk,
         road_occ_risk_27 = (tot_pop_27 / tot_pop_25) * road_occ_risk,
         road_occ_risk_28 = (tot_pop_28 / tot_pop_25) * road_occ_risk,
         road_occ_risk_29 = (tot_pop_29 / tot_pop_25) * road_occ_risk,
         road_occ_risk_30 = (tot_pop_30 / tot_pop_25) * road_occ_risk,
         att_mort_BL_26   =  PAF_BL_26  * road_occ_risk_26,
         att_mort_BL_27   =  PAF_BL_27  * road_occ_risk_27,
         att_mort_BL_28   =  PAF_BL_28  * road_occ_risk_28,
         att_mort_BL_29   =  PAF_BL_29  * road_occ_risk_29,
         att_mort_BL_30   =  PAF_BL_30  * road_occ_risk_30,
         att_mort_IC_26   =  PAF_IC_26  * road_occ_risk_26,
         att_mort_IC_27   =  PAF_IC_27  * road_occ_risk_27,
         att_mort_IC_28   =  PAF_IC_28  * road_occ_risk_28,
         att_mort_IC_29   =  PAF_IC_29  * road_occ_risk_29,
         att_mort_IC_30   =  PAF_IC_30  * road_occ_risk_30,
         att_comm_diff_26 =  att_mort_BL_26 - att_mort_IC_26,
         att_comm_diff_27 =  att_mort_BL_27 - att_mort_IC_27,
         att_comm_diff_28 =  att_mort_BL_28 - att_mort_IC_28,
         att_comm_diff_29 =  att_mort_BL_29 - att_mort_IC_29,
         att_comm_diff_30 =  att_mort_BL_30 - att_mort_IC_30
  )

# Combined PAF
df_road_PAF <- df_driv_PAF %>%
  dplyr::select(country.x, country_code, att_mort_diff_26:att_mort_diff_30, 
         BL_att_mort_26:BL_att_mort_30) %>%
  left_join(df_comm_PAF %>% 
              dplyr::select(country_code,att_comm_diff_26:att_comm_diff_30, 
                     att_mort_BL_26:att_mort_BL_30),
    by = "country_code") %>%
  group_by(country.x, country_code) %>%
  summarise(att_reg_26     = sum(att_mort_diff_26, na.rm = TRUE),
            att_reg_27     = sum(att_mort_diff_27, na.rm = TRUE),
            att_reg_28     = sum(att_mort_diff_28, na.rm = TRUE),
            att_reg_29     = sum(att_mort_diff_29, na.rm = TRUE),
            att_reg_30     = sum(att_mort_diff_30, na.rm = TRUE),
            att_comm_26    = sum(att_comm_diff_26, na.rm = TRUE),
            att_comm_27    = sum(att_comm_diff_27, na.rm = TRUE),
            att_comm_28    = sum(att_comm_diff_28, na.rm = TRUE),
            att_comm_29    = sum(att_comm_diff_29, na.rm = TRUE),
            att_comm_30    = sum(att_comm_diff_30, na.rm = TRUE),
            att_com_tot_26 = sum(att_mort_BL_26,   na.rm = TRUE),
            att_com_tot_27 = sum(att_mort_BL_27,   na.rm = TRUE),
            att_com_tot_28 = sum(att_mort_BL_28,   na.rm = TRUE),
            att_com_tot_29 = sum(att_mort_BL_29,   na.rm = TRUE),
            att_com_tot_30 = sum(att_mort_BL_30,   na.rm = TRUE),
            BL_att_mort_26 = sum(BL_att_mort_26,   na.rm = TRUE),
            BL_att_mort_27 = sum(BL_att_mort_27,   na.rm = TRUE),
            BL_att_mort_28 = sum(BL_att_mort_28,   na.rm = TRUE),
            BL_att_mort_29 = sum(BL_att_mort_29,   na.rm = TRUE),
            BL_att_mort_30 = sum(BL_att_mort_30,   na.rm = TRUE)
  ) %>%
  mutate(att_26  = att_reg_26 + att_comm_26,
         att_27  = att_reg_27 + att_comm_27,
         att_28  = att_reg_28 + att_comm_28,
         att_29  = att_reg_29 + att_comm_29,
         att_30  = att_reg_30 + att_comm_30,
         att_tot = att_26 + att_27 + att_28 + att_29 + att_30,
         # Eliminate all VI
         att_reg_tot = BL_att_mort_26 + BL_att_mort_27 + BL_att_mort_28 + 
           BL_att_mort_29 + BL_att_mort_30,
         att_com_tot = att_com_tot_26 + att_com_tot_27 + att_com_tot_28 +
           att_com_tot_29 + att_com_tot_30,
         att_tot_VI  = att_reg_tot    + att_com_tot)

# Merge injury ratio data and calculate injuries
df_road_PAF_results <- df_inj_ratio %>%
  left_join(country_IDs, by = "location_id") %>%
  filter(country_code %in% df_road_PAF$country_code) %>%
  left_join(df_road_PAF, by = "country_code") %>%
  mutate(att_inj_26     = att_26  * inj_ratio,
         att_inj_27     = att_27  * inj_ratio,
         att_inj_28     = att_28  * inj_ratio,
         att_inj_29     = att_29  * inj_ratio,
         att_inj_30     = att_30  * inj_ratio,
         att_inj_tot    = att_tot * inj_ratio,
         #Elinate all VI
         att_inj_VI_26  = (BL_att_mort_26 + att_com_tot_26) * inj_ratio,
         att_inj_VI_27  = (BL_att_mort_27 + att_com_tot_27) * inj_ratio,
         att_inj_VI_28  = (BL_att_mort_28 + att_com_tot_28) * inj_ratio,
         att_inj_VI_29  = (BL_att_mort_29 + att_com_tot_29) * inj_ratio,
         att_inj_VI_30  = (BL_att_mort_30 + att_com_tot_30) * inj_ratio,
         att_inj_tot_VI = att_tot_VI * inj_ratio)

# Results for eliminating all VI
all_VI_road <- df_road_PAF_results %>%
  dplyr::select(country, country_code, BL_att_mort_26:BL_att_mort_30, 
         att_com_tot_26:att_com_tot_30)

# Injuries to baseline deaths
df_road_check <- df_inj_ratio %>%
  left_join(country_IDs, by = "location_id") %>%
  filter(country_code %in% df_road_PAF$country_code) %>%
  left_join(df_road_cause, by = "country_code") %>%
  mutate(reg_inj  = inj_ratio * road_cause,
         comm_inj = inj_ratio * road_occ_risk)

# ------------------------ Averted Falls & Mortality ---------------------------

#* Assumptions:
#* 89% increase in mortality risk (6/60 compared to 6/18)
#* PAF = Pe * (RR - 1) / (Pe * (RR - 1) + 1

## Create new severity share for cataract and 
# Filter to relevant ages and select needed fields
df_mort_sev_share <- df_screen_refract %>%
  filter(type %in% c("65 to 69", "70 to 74") ) %>%                              #& severity != "blindness"
  dplyr::select(country_code, sex, type, cause_name, severity, prev_25) %>%
  # Pivot wider so each severity × cause is a column
  pivot_wider(
    names_from = c(severity, cause_name),
    values_from = prev_25,
    names_sep = "_"
  ) %>%
  # Calculate combined severity-specific prevalence across causes
  mutate(
    mild_total     = `mild_Cataract` + `mild_Refractive disorders`,
    moderate_total = `moderate_Cataract` + `moderate_Refractive disorders`,
    severe_total   = `severe_Cataract` + `severe_Refractive disorders`,
    tot_prev_25    =  mild_total + moderate_total + severe_total
  ) %>%
  # Calculate shares
  mutate(
    share_mild_25  = mild_total / tot_prev_25,
    share_mod_25   = moderate_total / tot_prev_25,
    share_sev_25   = severe_total / tot_prev_25
  ) %>%
  # Keep only necessary cols
  dplyr::select(country_code, sex, type,
         share_mild_25, share_mod_25, share_sev_25) %>%
  pivot_longer(
    cols = starts_with("share_"),
    names_to = "severity",
    values_to = "sev_share"
  ) %>%
  mutate(
    severity = str_remove(severity, "share_"),  # Remove "share_" prefix
    severity = case_when(
      severity == "mild_25"  ~ "mild",
      severity == "mod_25"   ~ "moderate",
      severity == "sev_25"   ~ "severe",
    severity == "blind_25" ~ "blindness",
    TRUE ~ severity)) %>%
  filter(severity != "blindness")

# Aggregate by country
df_model_mort <- df_model_benefits %>%
  filter(type %in% c("65 to 69", "70 to 74")
  ) %>%
  group_by(country, country_code, sex, type, severity) %>%
  summarise(
    ## Extra successfully treated ~ Distance RE - VC refractionist / Optometrist
    success_RE_opto_25  = sum(success_RE_opto_25,    na.rm = TRUE),
    success_RE_opto_26  = sum(success_RE_opto_26,    na.rm = TRUE),
    success_RE_opto_27  = sum(success_RE_opto_27,    na.rm = TRUE),
    success_RE_opto_28  = sum(success_RE_opto_28,    na.rm = TRUE),
    success_RE_opto_29  = sum(success_RE_opto_29,    na.rm = TRUE),
    success_RE_opto_30  = sum(success_RE_opto_30,    na.rm = TRUE),
    ## Extra successfully treated ~ Distance RE - Mobile Refractionist
    success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
    success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
    success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
    success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
    success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
    success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
    ## Extra successfully treated ~ Cataract - Surgeon
    success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
    success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
    success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
    success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
    success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
    success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
    # RE prevalence counts (counterfactual)
    RE_n_25     = sum(RE_n_25,     na.rm = TRUE),
    RE_n_26     = sum(RE_n_26,     na.rm = TRUE),
    RE_n_27     = sum(RE_n_27,     na.rm = TRUE),
    RE_n_28     = sum(RE_n_28,     na.rm = TRUE),
    RE_n_29     = sum(RE_n_29,     na.rm = TRUE),
    RE_n_30     = sum(RE_n_30,     na.rm = TRUE),
    # RE flow
    RE_flow_25  = sum(RE_flow_25,  na.rm = TRUE),
    RE_flow_26  = sum(RE_flow_26,  na.rm = TRUE),
    RE_flow_27  = sum(RE_flow_27,  na.rm = TRUE),
    RE_flow_28  = sum(RE_flow_28,  na.rm = TRUE),
    RE_flow_29  = sum(RE_flow_29,  na.rm = TRUE),
    RE_flow_30  = sum(RE_flow_30,  na.rm = TRUE),
    # Cataract prevalence counts (counterfactual)
    cat_n_25    = sum(cat_n_25,    na.rm = TRUE),
    cat_n_26    = sum(cat_n_26,    na.rm = TRUE),
    cat_n_27    = sum(cat_n_27,    na.rm = TRUE),
    cat_n_28    = sum(cat_n_28,    na.rm = TRUE),
    cat_n_29    = sum(cat_n_29,    na.rm = TRUE),
    cat_n_30    = sum(cat_n_30,    na.rm = TRUE),
    # Cataract flow
    cat_flow_25 = sum(cat_flow_25, na.rm = TRUE),
    cat_flow_26 = sum(cat_flow_26, na.rm = TRUE),
    cat_flow_27 = sum(cat_flow_27, na.rm = TRUE),
    cat_flow_28 = sum(cat_flow_28, na.rm = TRUE),
    cat_flow_29 = sum(cat_flow_29, na.rm = TRUE),
    cat_flow_30 = sum(cat_flow_30, na.rm = TRUE),
  ) %>%
  left_join(df_pop_avert, by = c("country_code", "sex")) %>%
  # Optometrists Productivity (unconstrained)
  mutate(
    # Distance RE
    ICP_RE_25  = RE_n_25,
    ICP_RE_26  = ICP_RE_25 + RE_flow_26 - 
                 success_RE_opto_26 - success_mobref_RE_26,
    ICP_RE_27  = ICP_RE_26 + RE_flow_27 - 
                 success_RE_opto_27 - success_mobref_RE_27,
    ICP_RE_28  = ICP_RE_27 + RE_flow_28 - 
                 success_RE_opto_28 - success_mobref_RE_28,
    ICP_RE_29  = ICP_RE_28 + RE_flow_29 - 
                 success_RE_opto_29 - success_mobref_RE_29,
    ICP_RE_30  = ICP_RE_29 + RE_flow_30 - 
                 success_RE_opto_30 - success_mobref_RE_30,
    # Cataract
    ICP_cat_25 = cat_n_25,
    ICP_cat_26 = ICP_cat_25 + cat_flow_26 - success_cat_surg_26,
    ICP_cat_27 = ICP_cat_26 + cat_flow_27 - success_cat_surg_27,
    ICP_cat_28 = ICP_cat_27 + cat_flow_28 - success_cat_surg_28,
    ICP_cat_29 = ICP_cat_28 + cat_flow_29 - success_cat_surg_29,
    ICP_cat_30 = ICP_cat_29 + cat_flow_30 - success_cat_surg_30,
    BL_prev_25 = RE_n_25 + cat_n_25,
    BL_prev_26 = RE_n_26 + cat_n_26,
    BL_prev_27 = RE_n_27 + cat_n_27,
    BL_prev_28 = RE_n_28 + cat_n_28,
    BL_prev_29 = RE_n_29 + cat_n_29,
    BL_prev_30 = RE_n_30 + cat_n_30,
    IC_prev_25 = ICP_RE_25 + ICP_cat_25,
    IC_prev_26 = ICP_RE_26 + ICP_cat_26,
    IC_prev_27 = ICP_RE_27 + ICP_cat_27,
    IC_prev_28 = ICP_RE_28 + ICP_cat_28,
    IC_prev_29 = ICP_RE_29 + ICP_cat_29,
    IC_prev_30 = ICP_RE_30 + ICP_cat_30
  ) 

# Select relevant age brackets and severity levels
df_mort_merge <- df_model_mort %>%
  filter(severity %in% c("mild", "moderate", "severe", "blindness") & 
           type %in% c("65 to 69", "70 to 74"))

# Merge mortality and VI data
df_allcause_prev <- df_mort_merge %>%
  filter(type %in% c("65 to 69", "70 to 74")) %>%
  left_join(country_IDs, by = "country_code") %>%
  left_join(df_allcause_mort_n, by = c("location_id", "sex", "type")) %>%
  dplyr::select(country_code, sex, type, severity, allcause_mort_n) %>%
  group_by(country_code, sex, type, severity) %>%
  summarise(allcause_mort_n = first(allcause_mort_n, na_rm = TRUE)) %>%
  left_join(df_UN_pop_wide, by = c("country_code", "sex", "type")) %>%
  left_join(
    df_mort_merge %>%
      dplyr::select(country_code, sex, type, severity,
             starts_with("BL_prev_"), starts_with("IC_prev_")),
    by = c("country_code", "sex", "type", "severity")) %>%
  left_join(df_mort_sev_share, by = c("country_code", "sex", "type", "severity")
  ) %>%
  mutate(BL_n_25 = BL_prev_25 * sev_share,
         BL_n_26 = BL_prev_26 * sev_share,
         BL_n_27 = BL_prev_27 * sev_share,
         BL_n_28 = BL_prev_28 * sev_share,
         BL_n_29 = BL_prev_29 * sev_share,
         BL_n_30 = BL_prev_30 * sev_share,
         IC_n_25 = IC_prev_25 * sev_share,
         IC_n_26 = IC_prev_26 * sev_share,
         IC_n_27 = IC_prev_27 * sev_share,
         IC_n_28 = IC_prev_28 * sev_share,
         IC_n_29 = IC_prev_29 * sev_share,
         IC_n_30 = IC_prev_30 * sev_share,
         BL_pr_25 = BL_n_25 / pop_25,
         BL_pr_26 = BL_n_26 / pop_26,
         BL_pr_27 = BL_n_27 / pop_27,
         BL_pr_28 = BL_n_28 / pop_28,
         BL_pr_29 = BL_n_29 / pop_29,
         BL_pr_30 = BL_n_30 / pop_30,
         IC_pr_25 = IC_n_25 / pop_25,
         IC_pr_26 = IC_n_26 / pop_26,
         IC_pr_27 = IC_n_27 / pop_27,
         IC_pr_28 = IC_n_28 / pop_28,
         IC_pr_29 = IC_n_29 / pop_29,
         IC_pr_30 = IC_n_30 / pop_30,
         # Crude reduction in prevalence for ages 65 to 74
         tot_reduc_26    = BL_n_26 - IC_n_26,
         tot_reduc_27    = BL_n_27 - IC_n_27,
         tot_reduc_28    = BL_n_28 - IC_n_28,
         tot_reduc_29    = BL_n_29 - IC_n_29,
         tot_reduc_30    = BL_n_30 - IC_n_30,
         tot_reduction   = tot_reduc_26 + tot_reduc_27 + tot_reduc_28 + 
           tot_reduc_29 + tot_reduc_30
  )

# Modify df for simultaneous equation functions
df_rr_input_long <- df_allcause_prev %>%
  dplyr::select(country_code, sex, type, severity, starts_with("BL_pr_"), 
         starts_with("IC_pr_")) %>%
  pivot_longer(cols = matches("^BL_pr_|^IC_pr_"),
               names_to = "prev_type",
               values_to = "prev_value") %>%
  mutate(
    year = parse_number(prev_type),
    scenario = ifelse(str_detect(prev_type, "BL"), "BL", "IC")
  ) %>%
  dplyr::select(country_code, sex, type, year, scenario, severity, prev_value) %>%
  pivot_wider(names_from   = severity, 
              values_from  = prev_value, 
              names_prefix = "w_")

# Pivot prevalence wide by severity
df_rr_input <- df_rr_input_long %>%
  filter(year == 25, scenario == "BL") %>%
  dplyr::select(country_code, sex, type, w_mild, w_moderate, w_severe)

# Extract observed risk ratios from params
obs_rr1 <- params$benefits$obs_rr1
obs_rr2 <- params$benefits$obs_rr2
obs_rr3 <- params$benefits$obs_rr3

# Create function to solve simultaneous equations (approximate / lower bound)
solve_rrs_bound <- function(w_mild, w_mod, w_sev,
                            obs_rr1 = 1.29, obs_rr2 = 1.43, obs_rr3 = 1.89) {
  w_no  <- 1 - (w_mild + w_mod + w_sev)
  RR_no <- 1  # fixed
  
  # Define the squared-error loss function
  loss_function <- function(RR) {
    RR_mild <- RR[1]
    RR_mod  <- RR[2]
    RR_sev  <- RR[3]
    
    eq1 <- obs_rr1 * RR_no -
      ((w_mild * RR_mild + w_mod * RR_mod + w_sev * RR_sev) /
         (w_mild + w_mod + w_sev))
    
    eq2 <- (
      obs_rr2 * (w_no * RR_no + w_mild * RR_mild) / (w_no + w_mild)
    ) -
      ((w_mod * RR_mod + w_sev * RR_sev) / (w_mod + w_sev))
    
    eq3 <- (
      obs_rr3 * (w_no * RR_no + w_mild * RR_mild) / (w_no + w_mild)
    ) - RR_sev
    
    return(sum(c(eq1, eq2, eq3)^2))  # Sum of squared residuals
  }
  
  # Set bounds: minimum RR = 1
  lower_bounds <- c(1, 1, 1)
  upper_bounds <- c(10, 10, 10)  # Set a reasonable upper bound
  
  result <- optim(
    par = c(1.2, 1.4, 1.9),  # initial values
    fn = loss_function,
    method = "L-BFGS-B",
    lower = lower_bounds,
    upper = upper_bounds
  )
  
  return(c(RR_no = 1, 
           RR_mild = result$par[1], 
           RR_mod = result$par[2], 
           RR_sev = result$par[3]))
}

# Apply estimated RRs to data
df_rr_estimates_bound <- df_rr_input %>%
  rowwise() %>%
  mutate(rrs = list(solve_rrs_bound(w_mild, w_moderate, w_severe,
                                     obs_rr1 = obs_rr1, obs_rr2 = obs_rr2, obs_rr3 = obs_rr3))) %>%
  mutate(
    RR_no   = rrs[1],
    RR_mild = rrs[2],
    RR_mod  = rrs[3],
    RR_sev  = rrs[4]
  ) %>%
  dplyr::select(-rrs) %>%
  ungroup()

# Create function to solve simultaneous equations (exact / no lower bound)
solve_rrs_exact <- function(w_mild, w_mod, w_sev,
                            obs_rr1 = 1.29,
                            obs_rr2 = 1.43,
                            obs_rr3 = 1.89) {
  w_no  <- 1 - (w_mild + w_mod + w_sev)
  RR_no <- 1  # Fixed
  
  equations <- function(RR) {
    RR_mild <- RR[1]
    RR_mod  <- RR[2]
    RR_sev  <- RR[3]
    
    # Equation (1)
    eq1 <- obs_rr1 * RR_no -
      (
        (w_mild * RR_mild + w_mod * RR_mod + w_sev * RR_sev) /
          (w_mild + w_mod + w_sev)
      )
    
    # Equation (2)
    eq2 <- (
      obs_rr2 * (w_no * RR_no + w_mild * RR_mild) / (w_no + w_mild)
    ) -
      (
        (w_mod * RR_mod + w_sev * RR_sev) / (w_mod + w_sev)
      )
    
    # Equation (3)
    eq3 <- (
      obs_rr3 * (w_no * RR_no + w_mild * RR_mild) / (w_no + w_mild)
    ) - RR_sev
    
    return(c(eq1, eq2, eq3))
  }
  
  init <- c(1.2, 1.4, 1.9)
  result <- nleqslv(init, equations)
  
  return(c(RR_no = 1, 
           RR_mild = result$x[1], 
           RR_mod = result$x[2], 
           RR_sev = result$x[3]))
}

# Apply estimated RRs to data
df_rr_estimates_exact <- df_rr_input %>%
  rowwise() %>%
  mutate(rrs = list(solve_rrs_exact(w_mild, w_moderate, w_severe,
                                    obs_rr1 = obs_rr1, obs_rr2 = obs_rr2, obs_rr3 = obs_rr3))) %>%
  mutate(
    RR_no   = rrs[1],
    RR_mild = rrs[2],
    RR_mod  = rrs[3],
    RR_sev  = rrs[4]
  ) %>%
  dplyr::select(-rrs) %>%
  ungroup()

# Project mortality
df_mort_averted <- df_allcause_mort_n %>%
  filter(type %in% c("65 to 69", "70 to 74")) %>%
  left_join(country_IDs,  by = "location_id") %>%
  left_join(df_pop_avert, by = c("country_code", "sex")) %>%
  mutate(         
    mort_26 = (pop_26 / pop_25) * allcause_mort_n,
    mort_27 = (pop_27 / pop_25) * allcause_mort_n,
    mort_28 = (pop_28 / pop_25) * allcause_mort_n,
    mort_29 = (pop_29 / pop_25) * allcause_mort_n,
    mort_30 = (pop_30 / pop_25) * allcause_mort_n) %>%
  dplyr::select(country_code, sex, type, starts_with("mort_")) %>%
  pivot_longer(
    cols = starts_with("mort_"),
    names_to = "year",
    names_prefix = "mort_",
    values_to = "projected_mort"
  ) %>%
  mutate(year = as.numeric(year))

df_paf_mort <- df_rr_input_long %>%
  # Keep only relevant severities
  filter(!is.na(w_mild) & !is.na(w_moderate) & !is.na(w_severe)) %>%
  # Merge with fixed RR values from baseline
  left_join(
    df_rr_estimates_bound %>% dplyr::select(country_code, sex, type, 
                                     RR_mild, RR_mod, RR_sev),
    by = c("country_code", "sex", "type")
  ) %>%
  left_join(country_IDs, by = "country_code") %>%
  # Pivot longer to calculate PAF by severity
  pivot_longer(
    cols = starts_with("w_"),
    names_to = "severity",
    names_prefix = "w_",
    values_to = "prevalence"
  ) %>%
  # Assign corresponding RR per severity
  mutate(RR_estimate = case_when(
    severity == "moderate"  ~ RR_mild,
    severity == "severe"    ~ RR_mod,
    severity == "blindness" ~ RR_sev,
    TRUE                    ~ NA_real_
  )) %>%
  # Merge in all-cause mortality
  left_join(
    df_allcause_mort_n %>% 
      filter(type %in% c("65 to 69", "70 to 74")) %>%
      dplyr::select(location_id, sex, type, allcause_mort_n),
    by = c("location_id", "sex", "type")
  ) %>%
  # Calculate PAF for each severity level
  mutate(
    PAF_part = prevalence * (RR_estimate - 1)
  ) %>%
  group_by(country_code, sex, type, year, scenario) %>%
  summarise(
    PAF      = sum(PAF_part, na.rm = TRUE) / (sum(PAF_part, na.rm = TRUE) + 1),
    att_mort = PAF * first(allcause_mort_n),
    .groups  = "drop"
  )

df_paf_yearly <- df_rr_input_long %>%
  left_join(df_rr_estimates_bound %>%
              dplyr::select(country_code, sex, type, RR_mild, RR_mod, RR_sev),
            by = c("country_code", "sex", "type")) %>%
  left_join(df_mort_averted, by = c("country_code", "sex", "type", "year")) %>%
  mutate(
    PAF_part = (w_mild * (RR_mild - 1)) +
      (w_moderate * (RR_mod - 1)) +
      (w_severe * (RR_sev - 1)),
    PAF      = PAF_part / (PAF_part + 1),
    att_mort = PAF * projected_mort
  ) %>%
  dplyr::select(country_code, sex, type, year, scenario, PAF, att_mort)

# Wide format PAF
df_averted_mort_PAF <- df_paf_yearly %>%
  dplyr::select(country_code, sex, type, year, scenario, att_mort) %>%
  pivot_wider(
    names_from = scenario,
    values_from = att_mort,
    names_prefix = "att_"
  ) %>%
  # Life years gained
  left_join(df_life_exp_60, by = c("country_code", "sex")) %>%
  mutate(midpoint     = case_when(
    type == "65 to 69" ~ 67,
    type == "70 to 74" ~ 72,
    TRUE ~ NA),
    years_gained = pmax(life_exp_tot - midpoint, 0),
    tot_years_BL = years_gained * att_BL,
    tot_years_IC = years_gained * att_IC,
    tot_dif      = tot_years_BL - tot_years_IC
  )

# RRs are based on 10 year mortality risk so must be adjusted
ann_adjust <- 10

# Country totals (mortality averted)
df_averted_mort <- df_averted_mort_PAF %>%
  mutate(att_mort_averted = att_BL - att_IC) %>%
  group_by(country_code, year) %>%
  summarise(att_mort_averted = sum(att_mort_averted, na.rm = TRUE)) %>%         # use tot_years_BL to check total VI elimination
  pivot_wider(names_from  = year,
              values_from = att_mort_averted,
              names_prefix = "mort_") %>%
  left_join(country_IDs, by = "country_code") %>%
  dplyr::select(country, mort_26:mort_30) %>%
  mutate(across(
    .cols = starts_with("mort_"),
    .fns  = ~ .x / ann_adjust))

# Country totals (life years gained)
df_averted_years <- df_averted_mort_PAF %>%
  group_by(country_code, year) %>%
  summarise(att_years = sum(tot_dif, na.rm = TRUE)) %>%                         # use tot_years_BL to check total VI elimination
  pivot_wider(names_from  = year,
              values_from = att_years,
              names_prefix = "years_") %>%
  left_join(country_IDs, by = "country_code") %>%
  dplyr::select(country, years_26:years_30) %>%
  mutate(across(
    .cols = starts_with("years_"),
    .fns  = ~ .x / ann_adjust)) # Divide by 10 to reflect annual risk

df_longevity_results <- df_averted_mort %>%
  left_join(df_averted_years, by = c("country", "country_code")) %>%
  mutate(total_mort  = mort_26  + mort_27  + mort_28  + mort_29  + mort_30,
         total_years = years_26 + years_27 + years_28 + years_29 + years_30)

# ============================ 7. Model Summary ================================

# ---------------------------- Country Summary ---------------------------------

# Aggregate by country
df_model_country <- df_model_full %>%
  # filter(type != "5 to 9" & type != "10 to 14") %>%
  # filter(type == "5 to 9" | type == "10 to 14") %>%
  group_by(country, country_code) %>%
  summarise(region              = first(region,               na_rm = TRUE),
            priority_1          = first(priority_1,           na_rm = TRUE),
            # Total population
            pop_25              = first(pop_25,               na_rm = TRUE),
            pop_26              = first(pop_26,               na_rm = TRUE),
            pop_27              = first(pop_27,               na_rm = TRUE),
            pop_28              = first(pop_28,               na_rm = TRUE),
            pop_29              = first(pop_29,               na_rm = TRUE),
            pop_30              = first(pop_30,               na_rm = TRUE),
            # Exam slack divided by extra vision exam / fitting (Flow)
            # Unconstrained
            tot_uncon_26        = first(tot_uncon_26,         na_rm = TRUE),
            tot_uncon_27        = first(tot_uncon_27,         na_rm = TRUE),
            tot_uncon_28        = first(tot_uncon_28,         na_rm = TRUE),
            tot_uncon_29        = first(tot_uncon_29,         na_rm = TRUE),
            tot_uncon_30        = first(tot_uncon_30,         na_rm = TRUE),
            # CHW (Extra Screeners)
            new_CHW_25          = first(new_CHW_25,           na_rm = TRUE),
            new_CHW_26          = first(new_CHW_26,           na_rm = TRUE),
            new_CHW_27          = first(new_CHW_27,           na_rm = TRUE),
            new_CHW_28          = first(new_CHW_28,           na_rm = TRUE),
            new_CHW_29          = first(new_CHW_29,           na_rm = TRUE),
            new_CHW_30          = first(new_CHW_30,           na_rm = TRUE),
            # Extra Screeners with Refractionist
            new_CHW_ref_25      = first(new_CHW_ref_25,       na_rm = TRUE),
            new_CHW_ref_26      = first(new_CHW_ref_26,       na_rm = TRUE),
            new_CHW_ref_27      = first(new_CHW_ref_27,       na_rm = TRUE),
            new_CHW_ref_28      = first(new_CHW_ref_28,       na_rm = TRUE),
            new_CHW_ref_29      = first(new_CHW_ref_29,       na_rm = TRUE),
            new_CHW_ref_30      = first(new_CHW_ref_30,       na_rm = TRUE),
            # Extra Screeners without Refractionist
            new_CHW_NR_25       = first(new_CHW_NR_25,        na_rm = TRUE),
            new_CHW_NR_26       = first(new_CHW_NR_26,        na_rm = TRUE),
            new_CHW_NR_27       = first(new_CHW_NR_27,        na_rm = TRUE),
            new_CHW_NR_28       = first(new_CHW_NR_28,        na_rm = TRUE),
            new_CHW_NR_29       = first(new_CHW_NR_29,        na_rm = TRUE),
            new_CHW_NR_30       = first(new_CHW_NR_30,        na_rm = TRUE),
            # Newly trained optometrists
            new_opto_26         = first(new_opto_26,          na_rm = TRUE),
            new_opto_27         = first(new_opto_27,          na_rm = TRUE),
            new_opto_28         = first(new_opto_28,          na_rm = TRUE),
            new_opto_29         = first(new_opto_29,          na_rm = TRUE),
            new_opto_30         = first(new_opto_30,          na_rm = TRUE),
            # Total optometrists including newly trained
            tot_opto_25         = first(tot_opto_25,          na_rm = TRUE),
            tot_opto_26         = first(tot_opto_26,          na_rm = TRUE),
            tot_opto_27         = first(tot_opto_27,          na_rm = TRUE),
            tot_opto_28         = first(tot_opto_28,          na_rm = TRUE),
            tot_opto_29         = first(tot_opto_29,          na_rm = TRUE),
            tot_opto_30         = first(tot_opto_30,          na_rm = TRUE),
            opto_ceiling        = first(opto_ceiling,         na_rm = TRUE),
            # Total Optometrist Effort Required to Serve Existing Customers
            tot_opto_effort_25  = first(tot_opto_effort_25,   na_rm = TRUE),
            tot_opto_effort_26  = first(tot_opto_effort_26,   na_rm = TRUE),
            tot_opto_effort_27  = first(tot_opto_effort_27,   na_rm = TRUE),
            tot_opto_effort_28  = first(tot_opto_effort_28,   na_rm = TRUE),
            tot_opto_effort_29  = first(tot_opto_effort_29,   na_rm = TRUE),
            tot_opto_effort_30  = first(tot_opto_effort_30,   na_rm = TRUE),
            # Per Optometrist Effort Required to Serve Existing Customers
            per_opto_effort_25  = first(per_opto_effort_25,   na_rm = TRUE),
            per_opto_effort_26  = first(per_opto_effort_26,   na_rm = TRUE),
            per_opto_effort_27  = first(per_opto_effort_27,   na_rm = TRUE),
            per_opto_effort_28  = first(per_opto_effort_28,   na_rm = TRUE),
            per_opto_effort_29  = first(per_opto_effort_29,   na_rm = TRUE),
            per_opto_effort_30  = first(per_opto_effort_30,   na_rm = TRUE),
            # Optometrist Effort Requirement (unconstrained)
            opto_effort_25      = first(opto_effort_25,       na_rm = TRUE),
            opto_effort_26      = first(opto_effort_26,       na_rm = TRUE),
            opto_effort_27      = first(opto_effort_27,       na_rm = TRUE),
            opto_effort_28      = first(opto_effort_28,       na_rm = TRUE),
            opto_effort_29      = first(opto_effort_29,       na_rm = TRUE),
            opto_effort_30      = first(opto_effort_30,       na_rm = TRUE),
            # Share of new vision exams doable with current workforce (max=100%)
            share_doable_26     = first(share_doable_26,      na_rm = TRUE),
            share_doable_27     = first(share_doable_27,      na_rm = TRUE),
            share_doable_28     = first(share_doable_28,      na_rm = TRUE),
            share_doable_29     = first(share_doable_29,      na_rm = TRUE),
            share_doable_30     = first(share_doable_30,      na_rm = TRUE),
            # CHW with refractionist exams (RE)
            CHW_diagnos_RE_26    = sum(mobref_RE_26diagnosed, na.rm = TRUE),
            CHW_diagnos_RE_27    = sum(mobref_RE_27diagnosed, na.rm = TRUE),
            CHW_diagnos_RE_28    = sum(mobref_RE_28diagnosed, na.rm = TRUE),
            CHW_diagnos_RE_29    = sum(mobref_RE_29diagnosed, na.rm = TRUE),
            CHW_diagnos_RE_30    = sum(mobref_RE_30diagnosed, na.rm = TRUE),
            # CHW with refractionist exams (cat)
            CHW_diagnose_cat_26  = sum(cat_ref_exams_26,       na.rm = TRUE),
            CHW_diagnose_cat_27  = sum(cat_ref_exams_27,       na.rm = TRUE),
            CHW_diagnose_cat_28  = sum(cat_ref_exams_28,       na.rm = TRUE),
            CHW_diagnose_cat_29  = sum(cat_ref_exams_29,       na.rm = TRUE),
            CHW_diagnose_cat_30  = sum(cat_ref_exams_30,       na.rm = TRUE),
            # CHW with refractionist exams (NVL for kids)
            CHW_diagnose_NVL_26  = sum(CHW_kids_exams_26,      na.rm = TRUE),
            CHW_diagnose_NVL_27  = sum(CHW_kids_exams_27,      na.rm = TRUE),
            CHW_diagnose_NVL_28  = sum(CHW_kids_exams_28,      na.rm = TRUE),
            CHW_diagnose_NVL_29  = sum(CHW_kids_exams_29,      na.rm = TRUE),
            CHW_diagnose_NVL_30  = sum(CHW_kids_exams_30,      na.rm = TRUE),
            # Facility based vision exams (RE)
            opto_RE_exam_26     = sum(opto_RE_oc_26,          na.rm = TRUE),
            opto_RE_exam_27     = sum(opto_RE_oc_27,          na.rm = TRUE),
            opto_RE_exam_28     = sum(opto_RE_oc_28,          na.rm = TRUE),
            opto_RE_exam_29     = sum(opto_RE_oc_29,          na.rm = TRUE),
            opto_RE_exam_30     = sum(opto_RE_oc_30,          na.rm = TRUE),
            # Facility based vision exams (Cataract)
            opto_cat_exam_26    = sum(opto_cat_oc_26,         na.rm = TRUE),            
            opto_cat_exam_27    = sum(opto_cat_oc_27,         na.rm = TRUE),
            opto_cat_exam_28    = sum(opto_cat_oc_28,         na.rm = TRUE),
            opto_cat_exam_29    = sum(opto_cat_oc_29,         na.rm = TRUE),
            opto_cat_exam_30    = sum(opto_cat_oc_30,         na.rm = TRUE),
            # Facility Provision of Ready Made Glasses
            opto_RM_glasses_26  = sum(opto_NVL_sc_26,         na.rm = TRUE),
            opto_RM_glasses_27  = sum(opto_NVL_sc_27,         na.rm = TRUE),
            opto_RM_glasses_28  = sum(opto_NVL_sc_28,         na.rm = TRUE),
            opto_RM_glasses_29  = sum(opto_NVL_sc_29,         na.rm = TRUE),
            opto_RM_glasses_30  = sum(opto_NVL_sc_30,         na.rm = TRUE),
            ## Extra treated ~ Distance RE - VC refractionist / Optometrist
            treat_RE_opto_25    = sum(RE_treat_sc_25,         na.rm = TRUE),
            treat_RE_opto_26    = sum(RE_treat_sc_26,         na.rm = TRUE),
            treat_RE_opto_27    = sum(RE_treat_sc_27,         na.rm = TRUE),
            treat_RE_opto_28    = sum(RE_treat_sc_28,         na.rm = TRUE),
            treat_RE_opto_29    = sum(RE_treat_sc_29,         na.rm = TRUE),
            treat_RE_opto_30    = sum(RE_treat_sc_30,         na.rm = TRUE),
            ## Extra treated ~ Distance RE - Mobile Refractionist
            treat_RE_mobref_25  = sum(mobref_RE_25,           na.rm = TRUE),
            treat_RE_mobref_26  = sum(mobref_RE_26,           na.rm = TRUE),
            treat_RE_mobref_27  = sum(mobref_RE_27,           na.rm = TRUE),
            treat_RE_mobref_28  = sum(mobref_RE_28,           na.rm = TRUE),
            treat_RE_mobref_29  = sum(mobref_RE_29,           na.rm = TRUE),
            treat_RE_mobref_30  = sum(mobref_RE_30,           na.rm = TRUE),
            ## Extra treated ~ Distance RE - CHW no refractionist
            treat_RE_NR_26      = sum(NR_RE_treat_26,         na.rm = TRUE),
            treat_RE_NR_27      = sum(NR_RE_treat_27,         na.rm = TRUE),
            treat_RE_NR_28      = sum(NR_RE_treat_28,         na.rm = TRUE),
            treat_RE_NR_29      = sum(NR_RE_treat_29,         na.rm = TRUE),
            treat_RE_NR_30      = sum(NR_RE_treat_30,         na.rm = TRUE),
            ## Extra treated ~ Near RE - CHW
            treat_NVL_CHW_25    = sum(CHW_NVL_sc_25,          na.rm = TRUE),
            treat_NVL_CHW_26    = sum(CHW_NVL_sc_26,          na.rm = TRUE),
            treat_NVL_CHW_27    = sum(CHW_NVL_sc_27,          na.rm = TRUE),
            treat_NVL_CHW_28    = sum(CHW_NVL_sc_28,          na.rm = TRUE),
            treat_NVL_CHW_29    = sum(CHW_NVL_sc_29,          na.rm = TRUE),
            treat_NVL_CHW_30    = sum(CHW_NVL_sc_30,          na.rm = TRUE),
            ## Extra treated ~ Near RE - Optometrist
            treat_NVL_opto_25   = sum(opto_NVL_sc_25,         na.rm = TRUE),
            treat_NVL_opto_26   = sum(opto_NVL_sc_26,         na.rm = TRUE),
            treat_NVL_opto_27   = sum(opto_NVL_sc_27,         na.rm = TRUE),
            treat_NVL_opto_28   = sum(opto_NVL_sc_28,         na.rm = TRUE),
            treat_NVL_opto_29   = sum(opto_NVL_sc_29,         na.rm = TRUE),
            treat_NVL_opto_30   = sum(opto_NVL_sc_30,         na.rm = TRUE),
            ## Extra treated ~ Cataract - Surgeon
            treat_cat_surg_25   = sum(ext_surg_soc_25,        na.rm = TRUE),
            treat_cat_surg_26   = sum(ext_surg_soc_26,        na.rm = TRUE),
            treat_cat_surg_27   = sum(ext_surg_soc_27,        na.rm = TRUE),
            treat_cat_surg_28   = sum(ext_surg_soc_28,        na.rm = TRUE),
            treat_cat_surg_29   = sum(ext_surg_soc_29,        na.rm = TRUE),
            treat_cat_surg_30   = sum(ext_surg_soc_30,        na.rm = TRUE),
            ## Extra successfully treated ~ Distance RE - VC refractionist
            success_RE_opto_25  = sum(success_RE_opto_25,     na.rm = TRUE),
            success_RE_opto_26  = sum(success_RE_opto_26,     na.rm = TRUE),
            success_RE_opto_27  = sum(success_RE_opto_27,     na.rm = TRUE),
            success_RE_opto_28  = sum(success_RE_opto_28,     na.rm = TRUE),
            success_RE_opto_29  = sum(success_RE_opto_29,     na.rm = TRUE),
            success_RE_opto_30  = sum(success_RE_opto_30,     na.rm = TRUE),
            ## Extra successfully treated ~ Distance RE - Mobile Refractionist
            success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
            success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
            success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
            success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
            success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
            success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
            ## Extra successfully treated ~ Near RE - CHW
            success_NVL_CHW_25   = sum(success_NVL_CHW_25,   na.rm = TRUE),
            success_NVL_CHW_26   = sum(success_NVL_CHW_26,   na.rm = TRUE),
            success_NVL_CHW_27   = sum(success_NVL_CHW_27,   na.rm = TRUE),
            success_NVL_CHW_28   = sum(success_NVL_CHW_28,   na.rm = TRUE),
            success_NVL_CHW_29   = sum(success_NVL_CHW_29,   na.rm = TRUE),
            success_NVL_CHW_30   = sum(success_NVL_CHW_30,   na.rm = TRUE),
            ## Extra successfully treated ~ Near RE - Optometrist
            success_NVL_opto_25  = sum(success_NVL_opto_25,  na.rm = TRUE),
            success_NVL_opto_26  = sum(success_NVL_opto_26,  na.rm = TRUE),
            success_NVL_opto_27  = sum(success_NVL_opto_27,  na.rm = TRUE),
            success_NVL_opto_28  = sum(success_NVL_opto_28,  na.rm = TRUE),
            success_NVL_opto_29  = sum(success_NVL_opto_29,  na.rm = TRUE),
            success_NVL_opto_30  = sum(success_NVL_opto_30,  na.rm = TRUE),
            ## Extra successfully treated ~ Cataract - Surgeon
            success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
            success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
            success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
            success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
            success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
            success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
            # Distance glasses dispensed
            tot_dispensed_25     = sum(tot_dispensed_25,     na.rm = TRUE),
            tot_dispensed_26     = sum(tot_dispensed_26,     na.rm = TRUE),
            tot_dispensed_27     = sum(tot_dispensed_27,     na.rm = TRUE),
            tot_dispensed_28     = sum(tot_dispensed_28,     na.rm = TRUE),
            tot_dispensed_29     = sum(tot_dispensed_29,     na.rm = TRUE),
            tot_dispensed_30     = sum(tot_dispensed_30,     na.rm = TRUE),
            # Readymade glasses dispensed
            tot_RM_dispensed_25  = sum(tot_RM_dispensed_25,  na.rm = TRUE),
            tot_RM_dispensed_26  = sum(tot_RM_dispensed_26,  na.rm = TRUE),
            tot_RM_dispensed_27  = sum(tot_RM_dispensed_27,  na.rm = TRUE),
            tot_RM_dispensed_28  = sum(tot_RM_dispensed_28,  na.rm = TRUE),
            tot_RM_dispensed_29  = sum(tot_RM_dispensed_29,  na.rm = TRUE),
            tot_RM_dispensed_30  = sum(tot_RM_dispensed_30,  na.rm = TRUE), 
            # RE prevalence counts (counterfactual)
            RE_n_25     = sum(RE_n_25,     na.rm = TRUE),
            RE_n_26     = sum(RE_n_26,     na.rm = TRUE),
            RE_n_27     = sum(RE_n_27,     na.rm = TRUE),
            RE_n_28     = sum(RE_n_28,     na.rm = TRUE),
            RE_n_29     = sum(RE_n_29,     na.rm = TRUE),
            RE_n_30     = sum(RE_n_30,     na.rm = TRUE),
            # RE flow
            RE_flow_25  = sum(RE_flow_25,  na.rm = TRUE),
            RE_flow_26  = sum(RE_flow_26,  na.rm = TRUE),
            RE_flow_27  = sum(RE_flow_27,  na.rm = TRUE),
            RE_flow_28  = sum(RE_flow_28,  na.rm = TRUE),
            RE_flow_29  = sum(RE_flow_29,  na.rm = TRUE),
            RE_flow_30  = sum(RE_flow_30,  na.rm = TRUE),
            # Near vision loss prevalence counts (counterfactual)
            NVL_n_25    = sum(NVL_n_25,    na.rm = TRUE),
            NVL_n_26    = sum(NVL_n_26,    na.rm = TRUE),
            NVL_n_27    = sum(NVL_n_27,    na.rm = TRUE),
            NVL_n_28    = sum(NVL_n_28,    na.rm = TRUE),
            NVL_n_29    = sum(NVL_n_29,    na.rm = TRUE),
            NVL_n_30    = sum(NVL_n_30,    na.rm = TRUE),
            # NVL flow
            NVL_flow_25 = sum(NVL_flow_25, na.rm = TRUE),
            NVL_flow_26 = sum(NVL_flow_26, na.rm = TRUE),
            NVL_flow_27 = sum(NVL_flow_27, na.rm = TRUE),
            NVL_flow_28 = sum(NVL_flow_28, na.rm = TRUE),
            NVL_flow_29 = sum(NVL_flow_29, na.rm = TRUE),
            NVL_flow_30 = sum(NVL_flow_30, na.rm = TRUE),
            # Cataract prevalence counts (counterfactual)
            cat_n_25    = sum(cat_n_25,    na.rm = TRUE),
            cat_n_26    = sum(cat_n_26,    na.rm = TRUE),
            cat_n_27    = sum(cat_n_27,    na.rm = TRUE),
            cat_n_28    = sum(cat_n_28,    na.rm = TRUE),
            cat_n_29    = sum(cat_n_29,    na.rm = TRUE),
            cat_n_30    = sum(cat_n_30,    na.rm = TRUE),
            # Cataract flow
            cat_flow_25 = sum(cat_flow_25, na.rm = TRUE),
            cat_flow_26 = sum(cat_flow_26, na.rm = TRUE),
            cat_flow_27 = sum(cat_flow_27, na.rm = TRUE),
            cat_flow_28 = sum(cat_flow_28, na.rm = TRUE),
            cat_flow_29 = sum(cat_flow_29, na.rm = TRUE),
            cat_flow_30 = sum(cat_flow_30, na.rm = TRUE)
  ) %>%
  # Optometrists Productivity (unconstrained)
  mutate(opto_prod_uncon_25 = opto_effort_25 / tot_opto_25,
         opto_prod_uncon_26 = opto_effort_26 / tot_opto_26,
         opto_prod_uncon_27 = opto_effort_27 / tot_opto_27,
         opto_prod_uncon_28 = opto_effort_28 / tot_opto_28,
         opto_prod_uncon_29 = opto_effort_29 / tot_opto_29,
         opto_prod_uncon_30 = opto_effort_30 / tot_opto_30,
         ceiling_hit_26     = ifelse(share_doable_26 < 1, 1, 0),
         ceiling_hit_27     = ifelse(share_doable_27 < 1, 1, 0),
         ceiling_hit_28     = ifelse(share_doable_28 < 1, 1, 0),
         ceiling_hit_29     = ifelse(share_doable_29 < 1, 1, 0),
         ceiling_hit_30     = ifelse(share_doable_30 < 1, 1, 0),
         # Total glasses dispensed (RE)
         tot_dispensed_RE    = tot_dispensed_25 + tot_dispensed_26 + 
           tot_dispensed_27 + tot_dispensed_28 + 
           tot_dispensed_29 + tot_dispensed_30,
         # Total glasses dispensed (NVL)
         tot_dispensed_NVL   = tot_RM_dispensed_25 + tot_RM_dispensed_26 + 
           tot_RM_dispensed_27 + tot_RM_dispensed_28 + 
           tot_RM_dispensed_29 + tot_RM_dispensed_30,
         # Total treated by strategy
         tot_treat_RE_opto   = treat_RE_opto_25 + treat_RE_opto_26 + 
           treat_RE_opto_27 + treat_RE_opto_28 + 
           treat_RE_opto_29 + treat_RE_opto_30,
         tot_treat_RE_mobref = treat_RE_mobref_25 + treat_RE_mobref_26 + 
           treat_RE_mobref_27 + treat_RE_mobref_28 + 
           treat_RE_mobref_29 + treat_RE_mobref_30,
         tot_treat_NVL_CHW   = treat_NVL_CHW_25 + treat_NVL_CHW_26 + 
           treat_NVL_CHW_27 + treat_NVL_CHW_28 + 
           treat_NVL_CHW_29 + treat_NVL_CHW_30,
         tot_treat_NVL_opto  = treat_NVL_opto_25 + treat_NVL_opto_26 + 
           treat_NVL_opto_27 + treat_NVL_opto_28 + 
           treat_NVL_opto_29 + treat_NVL_opto_30,
         tot_treat_cat       = treat_cat_surg_25 + treat_cat_surg_26 + 
           treat_cat_surg_27 + treat_cat_surg_28 + 
           treat_cat_surg_29 + treat_cat_surg_30,
         # Total treated by cause (Cataract total calculated above)
         tot_treat_RE        = tot_treat_RE_opto + tot_treat_RE_mobref,
         tot_treat_NVL       = tot_treat_NVL_CHW + tot_treat_NVL_opto,
         # Total CHW with refractionist exams
         CHW_ref_exams_26    = CHW_diagnos_RE_26 + CHW_diagnose_cat_26,
         CHW_ref_exams_27    = CHW_diagnos_RE_27 + CHW_diagnose_cat_27,
         CHW_ref_exams_28    = CHW_diagnos_RE_28 + CHW_diagnose_cat_28,
         CHW_ref_exams_29    = CHW_diagnos_RE_29 + CHW_diagnose_cat_29,
         CHW_ref_exams_30    = CHW_diagnos_RE_30 + CHW_diagnose_cat_30,
         # Total facility based vision exams
         facility_exams_26   = opto_RE_exam_26 + opto_cat_exam_26,
         facility_exams_27   = opto_RE_exam_27 + opto_cat_exam_27,
         facility_exams_28   = opto_RE_exam_28 + opto_cat_exam_28,
         facility_exams_29   = opto_RE_exam_29 + opto_cat_exam_29,
         facility_exams_30   = opto_RE_exam_30 + opto_cat_exam_30,
         # Total CHW treated (Adults) - Community Provision of Custom Made Glasses
         CHW_treat_RE_26     = treat_RE_mobref_26 + treat_RE_NR_26,   
         CHW_treat_RE_27     = treat_RE_mobref_27 + treat_RE_NR_27,
         CHW_treat_RE_28     = treat_RE_mobref_28 + treat_RE_NR_28,
         CHW_treat_RE_29     = treat_RE_mobref_29 + treat_RE_NR_29,
         CHW_treat_RE_30     = treat_RE_mobref_30 + treat_RE_NR_30,
         # Total CHW treated (Kids) - School Provision of Custom Made Glasses
         CHW_treat_kids_26   = treat_RE_mobref_26 + treat_RE_NR_26 + 
                               treat_NVL_CHW_26,
         CHW_treat_kids_27   = treat_RE_mobref_27 + treat_RE_NR_27 + 
                               treat_NVL_CHW_27,
         CHW_treat_kids_28   = treat_RE_mobref_28 + treat_RE_NR_28 + 
                               treat_NVL_CHW_28,
         CHW_treat_kids_29   = treat_RE_mobref_29 + treat_RE_NR_29 + 
                               treat_NVL_CHW_29,
         CHW_treat_kids_30   = treat_RE_mobref_30 + treat_RE_NR_30 + 
                               treat_NVL_CHW_30,
         ## Investment Case Prevalence (Stock)
         # Near RE
         ICP_NVL_25 = NVL_n_25,
         ICP_NVL_26 = ICP_NVL_25 + NVL_flow_26 - 
                      success_NVL_CHW_26 - success_NVL_opto_26,
         ICP_NVL_27 = ICP_NVL_26 + NVL_flow_27 - 
                      success_NVL_CHW_27 - success_NVL_opto_27,
         ICP_NVL_28 = ICP_NVL_27 + NVL_flow_28 - 
                      success_NVL_CHW_28 - success_NVL_opto_28,
         ICP_NVL_29 = ICP_NVL_28 + NVL_flow_29 - 
                      success_NVL_CHW_29 - success_NVL_opto_29,
         ICP_NVL_30 = ICP_NVL_29 + NVL_flow_30 - 
                      success_NVL_CHW_30 - success_NVL_opto_30,
         # Distance RE
         ICP_RE_25  = RE_n_25,
         ICP_RE_26  = ICP_RE_25 + RE_flow_26 - 
                      success_RE_opto_26 - success_mobref_RE_26,
         ICP_RE_27  = ICP_RE_26 + RE_flow_27 - 
                      success_RE_opto_27 - success_mobref_RE_27,
         ICP_RE_28  = ICP_RE_27 + RE_flow_28 - 
                      success_RE_opto_28 - success_mobref_RE_28,
         ICP_RE_29  = ICP_RE_28 + RE_flow_29 - 
                      success_RE_opto_29 - success_mobref_RE_29,
         ICP_RE_30  = ICP_RE_29 + RE_flow_30 - 
                      success_RE_opto_30 - success_mobref_RE_30,
         # Cataract
         ICP_cat_25 = cat_n_25,
         ICP_cat_26 = ICP_cat_25 + cat_flow_26 - success_cat_surg_26,
         ICP_cat_27 = ICP_cat_26 + cat_flow_27 - success_cat_surg_27,
         ICP_cat_28 = ICP_cat_27 + cat_flow_28 - success_cat_surg_28,
         ICP_cat_29 = ICP_cat_28 + cat_flow_29 - success_cat_surg_29,
         ICP_cat_30 = ICP_cat_29 + cat_flow_30 - success_cat_surg_30,
         # Total VI (IC)
         ICP_tot_vi_25 = ICP_NVL_25 + ICP_RE_25 + ICP_cat_25,
         ICP_tot_vi_26 = ICP_NVL_26 + ICP_RE_26 + ICP_cat_26,
         ICP_tot_vi_27 = ICP_NVL_27 + ICP_RE_27 + ICP_cat_27,
         ICP_tot_vi_28 = ICP_NVL_28 + ICP_RE_28 + ICP_cat_28,
         ICP_tot_vi_29 = ICP_NVL_29 + ICP_RE_29 + ICP_cat_29,
         ICP_tot_vi_30 = ICP_NVL_30 + ICP_RE_30 + ICP_cat_30,
         # Total VI (Counterfactual)
         CF_tot_VI_25  = NVL_n_25 + RE_n_25 + cat_n_25,
         CF_tot_VI_26  = NVL_n_26 + RE_n_26 + cat_n_26,
         CF_tot_VI_27  = NVL_n_27 + RE_n_27 + cat_n_27,
         CF_tot_VI_28  = NVL_n_28 + RE_n_28 + cat_n_28,
         CF_tot_VI_29  = NVL_n_29 + RE_n_29 + cat_n_29,
         CF_tot_VI_30  = NVL_n_30 + RE_n_30 + cat_n_30,
         # NVL counterfactual prevalence rate
         NVL_prev_CF_25 = NVL_n_25 / pop_25, 
         NVL_prev_CF_26 = NVL_n_26 / pop_26,
         NVL_prev_CF_27 = NVL_n_27 / pop_27,
         NVL_prev_CF_28 = NVL_n_28 / pop_28,
         NVL_prev_CF_29 = NVL_n_29 / pop_29,
         NVL_prev_CF_30 = NVL_n_30 / pop_30,
         # NVL IC prevalence rate
         NVL_prev_IC_25 = ICP_NVL_25 / pop_25, 
         NVL_prev_IC_26 = ICP_NVL_26 / pop_26, 
         NVL_prev_IC_27 = ICP_NVL_27 / pop_27, 
         NVL_prev_IC_28 = ICP_NVL_28 / pop_28, 
         NVL_prev_IC_29 = ICP_NVL_29 / pop_29, 
         NVL_prev_IC_30 = ICP_NVL_30 / pop_30, 
         # RE counterfactual prevalence rate
         RE_prev_CF_25  = RE_n_25 / pop_25,
         RE_prev_CF_26  = RE_n_26 / pop_26,
         RE_prev_CF_27  = RE_n_27 / pop_27,
         RE_prev_CF_28  = RE_n_28 / pop_28,
         RE_prev_CF_29  = RE_n_29 / pop_29,
         RE_prev_CF_30  = RE_n_30 / pop_30,
         # RE IC prevalence rate
         RE_prev_IC_25  = ICP_RE_25 / pop_25,
         RE_prev_IC_26  = ICP_RE_26 / pop_26,
         RE_prev_IC_27  = ICP_RE_27 / pop_27,
         RE_prev_IC_28  = ICP_RE_28 / pop_28,
         RE_prev_IC_29  = ICP_RE_29 / pop_29,
         RE_prev_IC_30  = ICP_RE_30 / pop_30,
         # Cataract counterfactual prevalence rate
         cat_prev_CF_25 = cat_n_25 / pop_25,
         cat_prev_CF_26 = cat_n_26 / pop_26,
         cat_prev_CF_27 = cat_n_27 / pop_27,
         cat_prev_CF_28 = cat_n_28 / pop_28,
         cat_prev_CF_29 = cat_n_29 / pop_29,
         cat_prev_CF_30 = cat_n_30 / pop_30,
         # Cataract IC prevalence rate
         cat_prev_IC_25  = ICP_cat_25 / pop_25,
         cat_prev_IC_26  = ICP_cat_26 / pop_26,
         cat_prev_IC_27  = ICP_cat_27 / pop_27,
         cat_prev_IC_28  = ICP_cat_28 / pop_28,
         cat_prev_IC_29  = ICP_cat_29 / pop_29,
         cat_prev_IC_30  = ICP_cat_30 / pop_30,
         # Total counterfactual prevalence rate
         VI_prev_CF_25   = CF_tot_VI_25 / pop_25,
         VI_prev_CF_26   = CF_tot_VI_26 / pop_26,
         VI_prev_CF_27   = CF_tot_VI_27 / pop_27,
         VI_prev_CF_28   = CF_tot_VI_28 / pop_28,
         VI_prev_CF_29   = CF_tot_VI_29 / pop_29,
         VI_prev_CF_30   = CF_tot_VI_30 / pop_30,
         # Total IC prevalence rate
         VI_prev_IC_25   = ICP_tot_vi_25 / pop_25,
         VI_prev_IC_26   = ICP_tot_vi_26 / pop_26,
         VI_prev_IC_27   = ICP_tot_vi_27 / pop_27,
         VI_prev_IC_28   = ICP_tot_vi_28 / pop_28,
         VI_prev_IC_29   = ICP_tot_vi_29 / pop_29,
         VI_prev_IC_30   = ICP_tot_vi_30 / pop_30,
  )

# -------------------------- Headline Results Check ----------------------------

# View overall model results
df_check_results <- df_model_country %>%
  group_by() %>%
  summarise(prod_25 = first(opto_prod_uncon_25, na_rm = TRUE),
            prod_26 = first(opto_prod_uncon_26, na_rm = TRUE),
            prod_27 = first(opto_prod_uncon_27, na_rm = TRUE),
            prod_28 = first(opto_prod_uncon_28, na_rm = TRUE),
            prod_29 = first(opto_prod_uncon_29, na_rm = TRUE),
            prod_30 = first(opto_prod_uncon_30, na_rm = TRUE),
            NVL_BL_25 = sum(NVL_n_25,   na.rm = TRUE),
            NVL_BL_26 = sum(NVL_n_26,   na.rm = TRUE),
            NVL_BL_27 = sum(NVL_n_27,   na.rm = TRUE),
            NVL_BL_28 = sum(NVL_n_28,   na.rm = TRUE),
            NVL_BL_29 = sum(NVL_n_29,   na.rm = TRUE),
            NVL_BL_30 = sum(NVL_n_30,   na.rm = TRUE),
            NVL_IC_25 = sum(ICP_NVL_25, na.rm = TRUE),
            NVL_IC_26 = sum(ICP_NVL_26, na.rm = TRUE),
            NVL_IC_27 = sum(ICP_NVL_27, na.rm = TRUE),
            NVL_IC_28 = sum(ICP_NVL_28, na.rm = TRUE),
            NVL_IC_29 = sum(ICP_NVL_29, na.rm = TRUE),
            NVL_IC_30 = sum(ICP_NVL_30, na.rm = TRUE),
            RE_BL_25  = sum(RE_n_25,    na.rm = TRUE),
            RE_BL_26  = sum(RE_n_26,    na.rm = TRUE),
            RE_BL_27  = sum(RE_n_27,    na.rm = TRUE),
            RE_BL_28  = sum(RE_n_28,    na.rm = TRUE),
            RE_BL_29  = sum(RE_n_29,    na.rm = TRUE),
            RE_BL_30  = sum(RE_n_30,    na.rm = TRUE),
            RE_IC_25  = sum(ICP_RE_25,  na.rm = TRUE),
            RE_IC_26  = sum(ICP_RE_26,  na.rm = TRUE),
            RE_IC_27  = sum(ICP_RE_27,  na.rm = TRUE),
            RE_IC_28  = sum(ICP_RE_28,  na.rm = TRUE),
            RE_IC_29  = sum(ICP_RE_29,  na.rm = TRUE),
            RE_IC_30  = sum(ICP_RE_30,  na.rm = TRUE),
            cat_BL_25 = sum(cat_n_25,   na.rm = TRUE),
            cat_BL_26 = sum(cat_n_26,   na.rm = TRUE),
            cat_BL_27 = sum(cat_n_27,   na.rm = TRUE),
            cat_BL_28 = sum(cat_n_28,   na.rm = TRUE),
            cat_BL_29 = sum(cat_n_29,   na.rm = TRUE),
            cat_BL_30 = sum(cat_n_30,   na.rm = TRUE),
            cat_IC_25 = sum(ICP_cat_25, na.rm = TRUE),
            cat_IC_26 = sum(ICP_cat_26, na.rm = TRUE),
            cat_IC_27 = sum(ICP_cat_27, na.rm = TRUE),
            cat_IC_28 = sum(ICP_cat_28, na.rm = TRUE),
            cat_IC_29 = sum(ICP_cat_29, na.rm = TRUE),
            cat_IC_30 = sum(ICP_cat_30, na.rm = TRUE),
            tot_IC_25 = sum(ICP_tot_vi_25, na.rm = TRUE),
            tot_IC_26 = sum(ICP_tot_vi_26, na.rm = TRUE),
            tot_IC_27 = sum(ICP_tot_vi_27, na.rm = TRUE),
            tot_IC_28 = sum(ICP_tot_vi_28, na.rm = TRUE),
            tot_IC_29 = sum(ICP_tot_vi_29, na.rm = TRUE),
            tot_IC_30 = sum(ICP_tot_vi_30, na.rm = TRUE),
            #country_code = first(country_code, na_rm = TRUE)
  ) %>%
  mutate(tot_BL_25  = NVL_BL_25 + RE_BL_25 + cat_BL_25,
         tot_BL_26  = NVL_BL_26 + RE_BL_26 + cat_BL_26,
         tot_BL_27  = NVL_BL_27 + RE_BL_27 + cat_BL_27,
         tot_BL_28  = NVL_BL_28 + RE_BL_28 + cat_BL_28,
         tot_BL_29  = NVL_BL_29 + RE_BL_29 + cat_BL_29,
         tot_BL_30  = NVL_BL_30 + RE_BL_30 + cat_BL_30,
         NVL_red_25 = (NVL_BL_25 - NVL_IC_25) / NVL_BL_25,
         NVL_red_26 = (NVL_BL_26 - NVL_IC_26) / NVL_BL_26,
         NVL_red_27 = (NVL_BL_27 - NVL_IC_27) / NVL_BL_27,
         NVL_red_28 = (NVL_BL_28 - NVL_IC_28) / NVL_BL_28,
         NVL_red_29 = (NVL_BL_29 - NVL_IC_29) / NVL_BL_29,
         NVL_red_30 = (NVL_BL_30 - NVL_IC_30) / NVL_BL_30,
         RE_red_25  = (RE_BL_25  - RE_IC_25)  / RE_BL_25,
         RE_red_26  = (RE_BL_26  - RE_IC_26)  / RE_BL_26,
         RE_red_27  = (RE_BL_27  - RE_IC_27)  / RE_BL_27,
         RE_red_28  = (RE_BL_28  - RE_IC_28)  / RE_BL_28,
         RE_red_29  = (RE_BL_29  - RE_IC_29)  / RE_BL_29,
         RE_red_30  = (RE_BL_30  - RE_IC_30)  / RE_BL_30,
         cat_red_25 = (cat_BL_25 - cat_IC_25) / cat_BL_25,
         cat_red_26 = (cat_BL_26 - cat_IC_26) / cat_BL_26,
         cat_red_27 = (cat_BL_27 - cat_IC_27) / cat_BL_27,
         cat_red_28 = (cat_BL_28 - cat_IC_28) / cat_BL_28,
         cat_red_29 = (cat_BL_29 - cat_IC_29) / cat_BL_29,
         cat_red_30 = (cat_BL_30 - cat_IC_30) / cat_BL_30,
         tot_red_25 = (tot_BL_25 - tot_IC_25) / tot_BL_25,
         tot_red_26 = (tot_BL_26 - tot_IC_26) / tot_BL_26,
         tot_red_27 = (tot_BL_27 - tot_IC_27) / tot_BL_27,
         tot_red_28 = (tot_BL_28 - tot_IC_28) / tot_BL_28,
         tot_red_29 = (tot_BL_29 - tot_IC_29) / tot_BL_29,
         tot_red_30 = (tot_BL_30 - tot_IC_30) / tot_BL_30,
         NVL_reduction = NVL_BL_30 - NVL_IC_30,
         RE_reduction  = RE_BL_30  - RE_IC_30,
         cat_reduction = cat_BL_30 - cat_IC_30,
         tot_reduction = tot_BL_30 - tot_IC_30
  ) %>%
  dplyr::select(NVL_BL_30, NVL_IC_30, RE_BL_30, RE_IC_30, cat_BL_30, cat_IC_30,
         tot_BL_30, tot_IC_30, NVL_red_30, RE_red_30, cat_red_30,
         tot_red_30:tot_reduction)

# --------------------------- Severity Summary ---------------------------------

# Create benefits data frame by severity
df_model_severity <- df_model_full %>%
  dplyr::select(-region) %>%
  left_join(df_classification, by = c("country", "country_code")) %>%
  pivot_longer(cols = c(share_mild, share_mod, share_sev, 
                        share_blind, share_nvl),
               names_to = "severity",
               names_prefix = "share_",
               values_to = "severity_share") %>%
  # Only keep relevant severity rows by cause_name
  filter(
    (cause_name == "Refractive disorders" & 
     severity %in% c("mild", "mod", "sev", "blind")) |
    (cause_name == "Cataract" & 
     severity %in% c("mild", "mod", "sev", "blind")) |
    (cause_name == "Near vision loss" & severity == "nvl")) %>%
  mutate(
    across(
      .cols = starts_with("success_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("RE_n_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("cat_n_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("RE_flow_"),
      .fns  = ~ .x * severity_share),
    across(
      .cols = starts_with("cat_flow_"),
      .fns  = ~ .x * severity_share),
    severity = case_when(
      severity == "mild"  ~ "mild",
      severity == "mod"   ~ "moderate",
      severity == "sev"   ~ "severe",
      severity == "blind" ~ "blindness",
      severity == "nvl"   ~ "near vision loss",
      TRUE ~ severity),
    total_success = rowSums(across(starts_with("success_")), na.rm = TRUE)
  )

# Summary by severity
df_country_severity <- df_model_severity %>%
  group_by(country, country_code, severity) %>%
  summarise(
    ## Extra successfully treated ~ Distance RE - VC refractionist / Optometrist
    success_RE_opto_25  = sum(success_RE_opto_25,    na.rm = TRUE),
    success_RE_opto_26  = sum(success_RE_opto_26,    na.rm = TRUE),
    success_RE_opto_27  = sum(success_RE_opto_27,    na.rm = TRUE),
    success_RE_opto_28  = sum(success_RE_opto_28,    na.rm = TRUE),
    success_RE_opto_29  = sum(success_RE_opto_29,    na.rm = TRUE),
    success_RE_opto_30  = sum(success_RE_opto_30,    na.rm = TRUE),
    ## Extra successfully treated ~ Distance RE - Mobile Refractionist
    success_mobref_RE_25 = sum(success_mobref_RE_25, na.rm = TRUE),
    success_mobref_RE_26 = sum(success_mobref_RE_26, na.rm = TRUE),
    success_mobref_RE_27 = sum(success_mobref_RE_27, na.rm = TRUE),
    success_mobref_RE_28 = sum(success_mobref_RE_28, na.rm = TRUE),
    success_mobref_RE_29 = sum(success_mobref_RE_29, na.rm = TRUE),
    success_mobref_RE_30 = sum(success_mobref_RE_30, na.rm = TRUE),
    ## Extra successfully treated ~ Near RE - CHW
    success_NVL_CHW_25   = sum(success_NVL_CHW_25,   na.rm = TRUE),
    success_NVL_CHW_26   = sum(success_NVL_CHW_26,   na.rm = TRUE),
    success_NVL_CHW_27   = sum(success_NVL_CHW_27,   na.rm = TRUE),
    success_NVL_CHW_28   = sum(success_NVL_CHW_28,   na.rm = TRUE),
    success_NVL_CHW_29   = sum(success_NVL_CHW_29,   na.rm = TRUE),
    success_NVL_CHW_30   = sum(success_NVL_CHW_30,   na.rm = TRUE),
    ## Extra successfully treated ~ Near RE - Optometrist
    success_NVL_opto_25  = sum(success_NVL_opto_25,  na.rm = TRUE),
    success_NVL_opto_26  = sum(success_NVL_opto_26,  na.rm = TRUE),
    success_NVL_opto_27  = sum(success_NVL_opto_27,  na.rm = TRUE),
    success_NVL_opto_28  = sum(success_NVL_opto_28,  na.rm = TRUE),
    success_NVL_opto_29  = sum(success_NVL_opto_29,  na.rm = TRUE),
    success_NVL_opto_30  = sum(success_NVL_opto_30,  na.rm = TRUE),
    ## Extra successfully treated ~ Cataract - Surgeon
    success_cat_surg_25  = sum(success_cat_surg_25,  na.rm = TRUE),
    success_cat_surg_26  = sum(success_cat_surg_26,  na.rm = TRUE),
    success_cat_surg_27  = sum(success_cat_surg_27,  na.rm = TRUE),
    success_cat_surg_28  = sum(success_cat_surg_28,  na.rm = TRUE),
    success_cat_surg_29  = sum(success_cat_surg_29,  na.rm = TRUE),
    success_cat_surg_30  = sum(success_cat_surg_30,  na.rm = TRUE),
    # RE prevalence counts (counterfactual)
    RE_n_25     = sum(RE_n_25,     na.rm = TRUE),
    RE_n_26     = sum(RE_n_26,     na.rm = TRUE),
    RE_n_27     = sum(RE_n_27,     na.rm = TRUE),
    RE_n_28     = sum(RE_n_28,     na.rm = TRUE),
    RE_n_29     = sum(RE_n_29,     na.rm = TRUE),
    RE_n_30     = sum(RE_n_30,     na.rm = TRUE),
    # RE flow
    RE_flow_25  = sum(RE_flow_25,  na.rm = TRUE),
    RE_flow_26  = sum(RE_flow_26,  na.rm = TRUE),
    RE_flow_27  = sum(RE_flow_27,  na.rm = TRUE),
    RE_flow_28  = sum(RE_flow_28,  na.rm = TRUE),
    RE_flow_29  = sum(RE_flow_29,  na.rm = TRUE),
    RE_flow_30  = sum(RE_flow_30,  na.rm = TRUE),
    # Near vision loss prevalence counts (counterfactual)
    NVL_n_25    = sum(NVL_n_25,    na.rm = TRUE),
    NVL_n_26    = sum(NVL_n_26,    na.rm = TRUE),
    NVL_n_27    = sum(NVL_n_27,    na.rm = TRUE),
    NVL_n_28    = sum(NVL_n_28,    na.rm = TRUE),
    NVL_n_29    = sum(NVL_n_29,    na.rm = TRUE),
    NVL_n_30    = sum(NVL_n_30,    na.rm = TRUE),
    # NVL flow
    NVL_flow_25 = sum(NVL_flow_25, na.rm = TRUE),
    NVL_flow_26 = sum(NVL_flow_26, na.rm = TRUE),
    NVL_flow_27 = sum(NVL_flow_27, na.rm = TRUE),
    NVL_flow_28 = sum(NVL_flow_28, na.rm = TRUE),
    NVL_flow_29 = sum(NVL_flow_29, na.rm = TRUE),
    NVL_flow_30 = sum(NVL_flow_30, na.rm = TRUE),
    # Cataract prevalence counts (counterfactual)
    cat_n_25    = sum(cat_n_25,    na.rm = TRUE),
    cat_n_26    = sum(cat_n_26,    na.rm = TRUE),
    cat_n_27    = sum(cat_n_27,    na.rm = TRUE),
    cat_n_28    = sum(cat_n_28,    na.rm = TRUE),
    cat_n_29    = sum(cat_n_29,    na.rm = TRUE),
    cat_n_30    = sum(cat_n_30,    na.rm = TRUE),
    # Cataract flow
    cat_flow_25 = sum(cat_flow_25, na.rm = TRUE),
    cat_flow_26 = sum(cat_flow_26, na.rm = TRUE),
    cat_flow_27 = sum(cat_flow_27, na.rm = TRUE),
    cat_flow_28 = sum(cat_flow_28, na.rm = TRUE),
    cat_flow_29 = sum(cat_flow_29, na.rm = TRUE),
    cat_flow_30 = sum(cat_flow_30, na.rm = TRUE)
  ) %>%
  mutate(## Investment Case Prevalence (Stock)
    # Near RE
    ICP_NVL_25 = NVL_n_25,
    ICP_NVL_26 = ICP_NVL_25 + NVL_flow_26 - 
                 success_NVL_CHW_26 - success_NVL_opto_26,
    ICP_NVL_27 = ICP_NVL_26 + NVL_flow_27 - 
                 success_NVL_CHW_27 - success_NVL_opto_27,
    ICP_NVL_28 = ICP_NVL_27 + NVL_flow_28 - 
                 success_NVL_CHW_28 - success_NVL_opto_28,
    ICP_NVL_29 = ICP_NVL_28 + NVL_flow_29 - 
                 success_NVL_CHW_29 - success_NVL_opto_29,
    ICP_NVL_30 = ICP_NVL_29 + NVL_flow_30 - 
                 success_NVL_CHW_30 - success_NVL_opto_30,
    # Distance RE
    ICP_RE_25  = RE_n_25,
    ICP_RE_26  = ICP_RE_25 + RE_flow_26 - 
                 success_RE_opto_26 - success_mobref_RE_26,
    ICP_RE_27  = ICP_RE_26 + RE_flow_27 - 
                 success_RE_opto_27 - success_mobref_RE_27,
    ICP_RE_28  = ICP_RE_27 + RE_flow_28 - 
                 success_RE_opto_28 - success_mobref_RE_28,
    ICP_RE_29  = ICP_RE_28 + RE_flow_29 - 
                 success_RE_opto_29 - success_mobref_RE_29,
    ICP_RE_30  = ICP_RE_29 + RE_flow_30 - 
                 success_RE_opto_30 - success_mobref_RE_30,
    # Cataract
    ICP_cat_25 = cat_n_25,
    ICP_cat_26 = ICP_cat_25 + cat_flow_26 - success_cat_surg_26,
    ICP_cat_27 = ICP_cat_26 + cat_flow_27 - success_cat_surg_27,
    ICP_cat_28 = ICP_cat_27 + cat_flow_28 - success_cat_surg_28,
    ICP_cat_29 = ICP_cat_28 + cat_flow_29 - success_cat_surg_29,
    ICP_cat_30 = ICP_cat_29 + cat_flow_30 - success_cat_surg_30,
    # Total VI (IC)
    ICP_tot_vi_25 = ICP_NVL_25 + ICP_RE_25 + ICP_cat_25,
    ICP_tot_vi_26 = ICP_NVL_26 + ICP_RE_26 + ICP_cat_26,
    ICP_tot_vi_27 = ICP_NVL_27 + ICP_RE_27 + ICP_cat_27,
    ICP_tot_vi_28 = ICP_NVL_28 + ICP_RE_28 + ICP_cat_28,
    ICP_tot_vi_29 = ICP_NVL_29 + ICP_RE_29 + ICP_cat_29,
    ICP_tot_vi_30 = ICP_NVL_30 + ICP_RE_30 + ICP_cat_30,
    # Total VI (Counterfactual)
    CF_tot_VI_25  = NVL_n_25 + RE_n_25 + cat_n_25,
    CF_tot_VI_26  = NVL_n_26 + RE_n_26 + cat_n_26,
    CF_tot_VI_27  = NVL_n_27 + RE_n_27 + cat_n_27,
    CF_tot_VI_28  = NVL_n_28 + RE_n_28 + cat_n_28,
    CF_tot_VI_29  = NVL_n_29 + RE_n_29 + cat_n_29,
    CF_tot_VI_30  = NVL_n_30 + RE_n_30 + cat_n_30
  )

# --------------------------- Depression Results -------------------------------
# Depression parameters (from params)
dep_prev <- params$benefits$dep_prev
dep_red  <- params$benefits$dep_red

# Depression benefits
df_depression <- df_country_severity %>%
  filter(
    severity == "moderate" | severity == "severe" | severity == "blindness") %>%
  group_by(country, country_code) %>%
  summarise(# Baseline
    CF_25 = sum(CF_tot_VI_25,  na.rm = TRUE),
    CF_26 = sum(CF_tot_VI_26,  na.rm = TRUE),
    CF_27 = sum(CF_tot_VI_27,  na.rm = TRUE),
    CF_28 = sum(CF_tot_VI_28,  na.rm = TRUE),
    CF_29 = sum(CF_tot_VI_29,  na.rm = TRUE),
    CF_30 = sum(CF_tot_VI_30,  na.rm = TRUE),
    # Investment case
    IC_25 = sum(ICP_tot_vi_25, na.rm = TRUE),
    IC_26 = sum(ICP_tot_vi_26, na.rm = TRUE),
    IC_27 = sum(ICP_tot_vi_27, na.rm = TRUE),
    IC_28 = sum(ICP_tot_vi_28, na.rm = TRUE),
    IC_29 = sum(ICP_tot_vi_29, na.rm = TRUE),
    IC_30 = sum(ICP_tot_vi_30, na.rm = TRUE),
  ) %>%
  mutate(VI_dep_25 = (CF_25 - IC_25) * dep_prev * dep_red,
         VI_dep_26 = (CF_26 - IC_26) * dep_prev * dep_red,
         VI_dep_27 = (CF_27 - IC_27) * dep_prev * dep_red,
         VI_dep_28 = (CF_28 - IC_28) * dep_prev * dep_red,
         VI_dep_29 = (CF_29 - IC_29) * dep_prev * dep_red,
         VI_dep_30 = (CF_30 - IC_30) * dep_prev * dep_red,
         # Eliminate all VI cases
         all_VI_25 = CF_25 * dep_prev * dep_red,
         all_VI_26 = CF_26 * dep_prev * dep_red,
         all_VI_27 = CF_27 * dep_prev * dep_red,
         all_VI_28 = CF_28 * dep_prev * dep_red,
         all_VI_29 = CF_29 * dep_prev * dep_red,
         all_VI_30 = CF_30 * dep_prev * dep_red,
  )

# ============================= 8. Cost Drivers ================================

# Country level surgical constraint data for cost drivers
df_soc_merge <- df_surg_constraint %>%
  dplyr::select(country, country_code, surg_soc_26:surg_soc_30, success_rate_QA, 
         surgeon_surg_26:surgeon_surg_30, prod_surg_26:prod_surg_30)

# Cost drivers
df_model_CD <- df_model_full %>%
  group_by(country, country_code) %>%
  left_join(df_soc_merge, by = c("country", "country_code")) %>%
  mutate(
    # Adults fitted for ready made glasses in community
    CHW_RM_adults_26 = case_when(
      cause_name == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_CHW_ref_26 * CHW_treated + 
        new_CHW_NR_26  * CHW_NR_treated, TRUE ~ NA),
    CHW_RM_adults_27 = case_when(
      cause_name == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_CHW_ref_27 * CHW_treated + 
        new_CHW_NR_27  * CHW_NR_treated, TRUE ~ NA),
    CHW_RM_adults_28 = case_when(
      cause_name == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_CHW_ref_28 * CHW_treated + 
        new_CHW_NR_28  * CHW_NR_treated, TRUE ~ NA),
    CHW_RM_adults_29 = case_when(
      cause_name == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_CHW_ref_29 * CHW_treated + 
        new_CHW_NR_29  * CHW_NR_treated, TRUE ~ NA),
    CHW_RM_adults_30 = case_when(
      cause_name == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_CHW_ref_30 * CHW_treated + 
        new_CHW_NR_30  * CHW_NR_treated, TRUE ~ NA),
    # Adults fitted for ready made glasses by optometrist (and facility exam)
    opto_RM_adults_26 = case_when(
      cause_name  == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_VCrefs_26 * VC_treated * share_doable_26, TRUE ~ NA),
    opto_RM_adults_27 = case_when(
      cause_name  == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_VCrefs_27 * VC_treated * share_doable_27, TRUE ~ NA),
    opto_RM_adults_28 = case_when(
      cause_name  == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_VCrefs_28 * VC_treated * share_doable_28, TRUE ~ NA),
    opto_RM_adults_29 = case_when(
      cause_name  == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_VCrefs_29 * VC_treated * share_doable_29, TRUE ~ NA),
    opto_RM_adults_30 = case_when(
      cause_name  == "Near vision loss" & !(type %in% c("5 to 9", "10 to 14"))
      ~ new_VCrefs_30 * VC_treated * share_doable_30, TRUE ~ NA),
    # Total ready made glasses dispensed to adults
    RM_adults_26  = CHW_RM_adults_26 + opto_RM_adults_26,
    RM_adults_27  = CHW_RM_adults_27 + opto_RM_adults_27,
    RM_adults_28  = CHW_RM_adults_28 + opto_RM_adults_28,
    RM_adults_29  = CHW_RM_adults_29 + opto_RM_adults_29,
    RM_adults_30  = CHW_RM_adults_30 + opto_RM_adults_30,
    # Adult community based exams (RE)
    adlt_RE_ref_26  = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ mobref_RE_26diagnosed, TRUE ~ NA),
    adlt_RE_ref_27  = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ mobref_RE_27diagnosed, TRUE ~ NA),
    adlt_RE_ref_28  = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ mobref_RE_28diagnosed, TRUE ~ NA),
    adlt_RE_ref_29  = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ mobref_RE_29diagnosed, TRUE ~ NA),
    adlt_RE_ref_30  = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ mobref_RE_30diagnosed, TRUE ~ NA),
    # Adult community based exams (cataract)
    adlt_cat_ref_26 = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ cat_ref_exams_26, TRUE ~ NA),
    adlt_cat_ref_27 = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ cat_ref_exams_27, TRUE ~ NA),
    adlt_cat_ref_28 = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ cat_ref_exams_28, TRUE ~ NA),
    adlt_cat_ref_29 = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ cat_ref_exams_29, TRUE ~ NA),
    adlt_cat_ref_30 = case_when(
      !(type %in% c("5 to 9", "10 to 14")) ~ cat_ref_exams_30, TRUE ~ NA),
    # School based exams (RE)
    kid_RE_ref_26  = case_when(
      type %in% c("5 to 9", "10 to 14") ~ mobref_RE_26diagnosed, TRUE ~ NA),
    kid_RE_ref_27  = case_when(
      type %in% c("5 to 9", "10 to 14") ~ mobref_RE_27diagnosed, TRUE ~ NA),
    kid_RE_ref_28  = case_when(
      type %in% c("5 to 9", "10 to 14") ~ mobref_RE_28diagnosed, TRUE ~ NA),
    kid_RE_ref_29  = case_when(
      type %in% c("5 to 9", "10 to 14") ~ mobref_RE_29diagnosed, TRUE ~ NA),
    kid_RE_ref_30  = case_when(
      type %in% c("5 to 9", "10 to 14") ~ mobref_RE_30diagnosed, TRUE ~ NA),
    # School based exams (cataract)
    kid_cat_ref_26 = case_when(
      type %in% c("5 to 9", "10 to 14") ~ cat_ref_exams_26, TRUE ~ NA),
    kid_cat_ref_27 = case_when(
      type %in% c("5 to 9", "10 to 14") ~ cat_ref_exams_27, TRUE ~ NA),
    kid_cat_ref_28 = case_when(
      type %in% c("5 to 9", "10 to 14") ~ cat_ref_exams_28, TRUE ~ NA),
    kid_cat_ref_29 = case_when(
      type %in% c("5 to 9", "10 to 14") ~ cat_ref_exams_29, TRUE ~ NA),
    kid_cat_ref_30 = case_when(
      type %in% c("5 to 9", "10 to 14") ~ cat_ref_exams_30, TRUE ~ NA),
  ) %>%
  group_by(country, country_code) %>%
  summarise(
    # Community vision screening (adults)
    adlt_scr_CHW_26  = first(screened_adlt_26, na_rm = TRUE),
    adlt_scr_CHW_27  = first(screened_adlt_27, na_rm = TRUE),
    adlt_scr_CHW_28  = first(screened_adlt_28, na_rm = TRUE),
    adlt_scr_CHW_29  = first(screened_adlt_29, na_rm = TRUE),
    adlt_scr_CHW_30  = first(screened_adlt_30, na_rm = TRUE),
    # School vision screening (kids)
    kids_scr_sch_26  = first(screened_kids_26, na_rm = TRUE),
    kids_scr_sch_27  = first(screened_kids_27, na_rm = TRUE),
    kids_scr_sch_28  = first(screened_kids_28, na_rm = TRUE),
    kids_scr_sch_29  = first(screened_kids_29, na_rm = TRUE),
    kids_scr_sch_30  = first(screened_kids_30, na_rm = TRUE),
    # Number of adults provided RM glasses in community
    comm_RM_adlt_26  = sum(CHW_RM_adults_26,   na.rm = TRUE),
    comm_RM_adlt_27  = sum(CHW_RM_adults_27,   na.rm = TRUE),
    comm_RM_adlt_28  = sum(CHW_RM_adults_28,   na.rm = TRUE),
    comm_RM_adlt_29  = sum(CHW_RM_adults_29,   na.rm = TRUE),
    comm_RM_adlt_30  = sum(CHW_RM_adults_30,   na.rm = TRUE),
    # Number of adults provided RM glasses in facility
    fac_RM_adlt_26   = sum(opto_RM_adults_26,  na.rm = TRUE),
    fac_RM_adlt_27   = sum(opto_RM_adults_27,  na.rm = TRUE),
    fac_RM_adlt_28   = sum(opto_RM_adults_28,  na.rm = TRUE),
    fac_RM_adlt_29   = sum(opto_RM_adults_29,  na.rm = TRUE),            
    fac_RM_adlt_30   = sum(opto_RM_adults_30,  na.rm = TRUE),
    # Number of distance glasses dispensed in facilities
    fac_RE_disp_26   = sum(RE_treat_sc_26,     na.rm = TRUE),
    fac_RE_disp_27   = sum(RE_treat_sc_27,     na.rm = TRUE),
    fac_RE_disp_28   = sum(RE_treat_sc_28,     na.rm = TRUE),
    fac_RE_disp_29   = sum(RE_treat_sc_29,     na.rm = TRUE),
    fac_RE_disp_30   = sum(RE_treat_sc_30,     na.rm = TRUE),
    # Number of distance glasses dispensed in the community (adults)
    com_a_RE_disp_26 = sum(adlt_mobref_RE_26,  na.rm = TRUE),
    com_a_RE_disp_27 = sum(adlt_mobref_RE_27,  na.rm = TRUE),
    com_a_RE_disp_28 = sum(adlt_mobref_RE_28,  na.rm = TRUE),
    com_a_RE_disp_29 = sum(adlt_mobref_RE_29,  na.rm = TRUE),
    com_a_RE_disp_30 = sum(adlt_mobref_RE_30,  na.rm = TRUE),
    # Number of distance glasses dispensed in the community (kids)
    com_k_RE_disp_26 = sum(kid_mobref_RE_26,   na.rm = TRUE),
    com_k_RE_disp_27 = sum(kid_mobref_RE_27,   na.rm = TRUE),
    com_k_RE_disp_28 = sum(kid_mobref_RE_28,   na.rm = TRUE),
    com_k_RE_disp_29 = sum(kid_mobref_RE_29,   na.rm = TRUE),
    com_k_RE_disp_30 = sum(kid_mobref_RE_30,   na.rm = TRUE),
    # Number of adults with near vision glasses								
    adlt_RM_disp_26 = sum(RM_adults_26,        na.rm = TRUE),
    adlt_RM_disp_27 = sum(RM_adults_27,        na.rm = TRUE),
    adlt_RM_disp_28 = sum(RM_adults_28,        na.rm = TRUE),
    adlt_RM_disp_29 = sum(RM_adults_29,        na.rm = TRUE),
    adlt_RM_disp_30 = sum(RM_adults_30,        na.rm = TRUE),
    # Total distance glasses dispensed
    tot_dispensed_26 = sum(tot_dispensed_26,   na.rm = TRUE),
    tot_dispensed_27 = sum(tot_dispensed_27,   na.rm = TRUE),
    tot_dispensed_28 = sum(tot_dispensed_28,   na.rm = TRUE),
    tot_dispensed_29 = sum(tot_dispensed_29,   na.rm = TRUE),
    tot_dispensed_30 = sum(tot_dispensed_30,   na.rm = TRUE),
    # Number of adults provided vision exam in the community (MIC) - RE				
    adlt_ref_RE_26   = sum(adlt_RE_ref_26,     na.rm = TRUE),
    adlt_ref_RE_27   = sum(adlt_RE_ref_27,     na.rm = TRUE),
    adlt_ref_RE_28   = sum(adlt_RE_ref_28,     na.rm = TRUE),
    adlt_ref_RE_29   = sum(adlt_RE_ref_29,     na.rm = TRUE),
    adlt_ref_RE_30   = sum(adlt_RE_ref_30,     na.rm = TRUE),
    # Number of adults provided vision exam in the community (MIC) - Cat
    adlt_ref_cat_26  = sum(adlt_cat_ref_26,    na.rm = TRUE),
    adlt_ref_cat_27  = sum(adlt_cat_ref_27,    na.rm = TRUE),
    adlt_ref_cat_28  = sum(adlt_cat_ref_28,    na.rm = TRUE),
    adlt_ref_cat_29  = sum(adlt_cat_ref_29,    na.rm = TRUE),
    adlt_ref_cat_30  = sum(adlt_cat_ref_30,    na.rm = TRUE),
    # Number of kids provided vision exam in the community (MIC) - RE				
    kid_ref_RE_26    = sum(kid_RE_ref_26,      na.rm = TRUE),
    kid_ref_RE_27    = sum(kid_RE_ref_27,      na.rm = TRUE),
    kid_ref_RE_28    = sum(kid_RE_ref_28,      na.rm = TRUE),
    kid_ref_RE_29    = sum(kid_RE_ref_29,      na.rm = TRUE),
    kid_ref_RE_30    = sum(kid_RE_ref_30,      na.rm = TRUE),
    # Number of kids provided vision exam in the community (MIC) - Cat
    kid_ref_cat_26   = sum(kid_cat_ref_26,     na.rm = TRUE),
    kid_ref_cat_27   = sum(kid_cat_ref_27,     na.rm = TRUE),
    kid_ref_cat_28   = sum(kid_cat_ref_28,     na.rm = TRUE),
    kid_ref_cat_29   = sum(kid_cat_ref_29,     na.rm = TRUE),
    kid_ref_cat_30   = sum(kid_cat_ref_30,     na.rm = TRUE),
    # Number of people provided vision exam at a facility (All) - NVL
    fac_NVL_exam_26  = sum(opto_RM_adults_26,  na.rm = TRUE),
    fac_NVL_exam_27  = sum(opto_RM_adults_27,  na.rm = TRUE),
    fac_NVL_exam_28  = sum(opto_RM_adults_28,  na.rm = TRUE),
    fac_NVL_exam_29  = sum(opto_RM_adults_29,  na.rm = TRUE),
    fac_NVL_exam_30  = sum(opto_RM_adults_30,  na.rm = TRUE),
    # Number of people provided vision exam at a facility (All) - RE
    fac_RE_exam_26   = sum(opto_RE_oc_26,      na.rm = TRUE),
    fac_RE_exam_27   = sum(opto_RE_oc_27,      na.rm = TRUE),
    fac_RE_exam_28   = sum(opto_RE_oc_28,      na.rm = TRUE),
    fac_RE_exam_29   = sum(opto_RE_oc_29,      na.rm = TRUE),
    fac_RE_exam_30   = sum(opto_RE_oc_30,      na.rm = TRUE),
    # Number of people provided vision exam at a facility (All) - Cat
    fac_cat_exam_26  = sum(opto_cat_oc_26,     na.rm = TRUE),            
    fac_cat_exam_27  = sum(opto_cat_oc_27,     na.rm = TRUE),
    fac_cat_exam_28  = sum(opto_cat_oc_28,     na.rm = TRUE),
    fac_cat_exam_29  = sum(opto_cat_oc_29,     na.rm = TRUE),
    fac_cat_exam_30  = sum(opto_cat_oc_30,     na.rm = TRUE),
    # Number of new surgeries	- Total
    new_surgeries_26  = sum(ext_surg_soc_26,   na.rm = TRUE),
    new_surgeries_27  = sum(ext_surg_soc_27,   na.rm = TRUE),
    new_surgeries_28  = sum(ext_surg_soc_28,   na.rm = TRUE),
    new_surgeries_29  = sum(ext_surg_soc_29,   na.rm = TRUE),
    new_surgeries_30  = sum(ext_surg_soc_30,   na.rm = TRUE),
    # Number of new surgeries with existing surgeons
    prod_surg_26     = first(prod_surg_26,     na_rm = TRUE),
    prod_surg_27     = first(prod_surg_27,     na_rm = TRUE),
    prod_surg_28     = first(prod_surg_28,     na_rm = TRUE),
    prod_surg_29     = first(prod_surg_29,     na_rm = TRUE),
    prod_surg_30     = first(prod_surg_30,     na_rm = TRUE),
    # Number of new surgeries with new surgeons
    surgeon_surg_26  = first(surgeon_surg_26,  na_rm = TRUE),
    surgeon_surg_27  = first(surgeon_surg_27,  na_rm = TRUE),
    surgeon_surg_28  = first(surgeon_surg_28,  na_rm = TRUE),
    surgeon_surg_29  = first(surgeon_surg_29,  na_rm = TRUE),
    surgeon_surg_30  = first(surgeon_surg_30,  na_rm = TRUE),
    # New surgeons
    new_ophth_26     = first(new_ophth_26,     na_rm = TRUE),
    new_ophth_27     = first(new_ophth_27,     na_rm = TRUE),
    new_ophth_28     = first(new_ophth_28,     na_rm = TRUE),
    new_ophth_29     = first(new_ophth_29,     na_rm = TRUE),
    new_ophth_30     = first(new_ophth_30,     na_rm = TRUE),
    # New CHWs
    new_CHW_26       = first(new_CHW_26,       na_rm = TRUE),
    new_CHW_27       = first(new_CHW_27,       na_rm = TRUE),
    new_CHW_28       = first(new_CHW_28,       na_rm = TRUE),
    new_CHW_29       = first(new_CHW_29,       na_rm = TRUE),
    new_CHW_30       = first(new_CHW_30,       na_rm = TRUE),
    # New mobile refractionists
    new_mobref_26   = first(new_mobrefs_26,    na_rm = TRUE),
    new_mobref_27   = first(new_mobrefs_27,    na_rm = TRUE),
    new_mobref_28   = first(new_mobrefs_28,    na_rm = TRUE),
    new_mobref_29   = first(new_mobrefs_29,    na_rm = TRUE),
    new_mobref_30   = first(new_mobrefs_30,    na_rm = TRUE),
    # New facility optometrists
    new_fac_opto_26  = first(new_VCrefs_26,    na_rm = TRUE),
    new_fac_opto_27  = first(new_VCrefs_27,    na_rm = TRUE),
    new_fac_opto_28  = first(new_VCrefs_28,    na_rm = TRUE),
    new_fac_opto_29  = first(new_VCrefs_29,    na_rm = TRUE),
    new_fac_opto_30  = first(new_VCrefs_30,    na_rm = TRUE),
    # Regional surgical success rate
    success_rate_QA  = first(success_rate_QA,  na_rm = TRUE)
  ) %>%
  left_join(df_classification, by = c("country", "country_code")) %>%
  left_join(df_second_disp,    by = c("country", "country_code")) %>%
  mutate(
    # Number of second exams provided (CM dispensed + RM dispensed)
    second_exam_29 = second_RM_29 + second_CM_29,
    second_exam_30 = second_RM_30 + second_CM_30,
    # Difference between post-op refraction success and regional success rates
    surg_success_diff = params$costing$postop_success_target - success_rate_QA,
    # Calculate number of cataract surgeries that will require glasses
    po_refrac_26 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_26 * surg_success_diff,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_refrac_27 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_27 * surg_success_diff,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_refrac_28 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_28 * surg_success_diff,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_refrac_29     = case_when(
      income_subgroup != "Low income" ~ new_surgeries_29 * surg_success_diff,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_refrac_30 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_30 * surg_success_diff,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    # Number of extra exams from post-op refraction
    po_exam_26 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_26,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_exam_27 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_27,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_exam_28 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_28,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_exam_29 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_29,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    po_exam_30 = case_when(
      income_subgroup != "Low income" ~ new_surgeries_30,
      income_subgroup == "Low income" ~ 0, TRUE ~ NA),
    # Number of adults provided vision exam in the community (MIC) - Total
    adlt_exam_mobref_26 = adlt_ref_RE_26 + adlt_ref_cat_26,
    adlt_exam_mobref_27 = adlt_ref_RE_27 + adlt_ref_cat_27,
    adlt_exam_mobref_28 = adlt_ref_RE_28 + adlt_ref_cat_28,
    adlt_exam_mobref_29 = adlt_ref_RE_29 + adlt_ref_cat_29,
    adlt_exam_mobref_30 = adlt_ref_RE_30 + adlt_ref_cat_30,
    # Number of kids provided vision exam in the community (MIC) - Total
    kid_exam_mobref_26  = kid_ref_RE_26 + kid_ref_cat_26,
    kid_exam_mobref_27  = kid_ref_RE_27 + kid_ref_cat_27,
    kid_exam_mobref_28  = kid_ref_RE_28 + kid_ref_cat_28,
    kid_exam_mobref_29  = kid_ref_RE_29 + kid_ref_cat_29,
    kid_exam_mobref_30  = kid_ref_RE_30 + kid_ref_cat_30,
    # Number of people provided vision exam at a facility (no post-op refraction)
    fac_npo_exam_26 = fac_NVL_exam_26 + fac_RE_exam_26 + fac_cat_exam_26,
    fac_npo_exam_27 = fac_NVL_exam_27 + fac_RE_exam_27 + fac_cat_exam_27,
    fac_npo_exam_28 = fac_NVL_exam_28 + fac_RE_exam_28 + fac_cat_exam_28,    
    fac_npo_exam_29 = fac_NVL_exam_29 + fac_RE_exam_29 + fac_cat_exam_29,
    fac_npo_exam_30 = fac_NVL_exam_30 + fac_RE_exam_30 + fac_cat_exam_30,
    # Number of people provided vision exam at a facility (All) - Total
    fac_tot_exam_26 = fac_NVL_exam_26 + fac_RE_exam_26 + fac_cat_exam_26 + 
                      po_exam_26,
    fac_tot_exam_27 = fac_NVL_exam_27 + fac_RE_exam_27 + fac_cat_exam_27 + 
                      po_exam_27,
    fac_tot_exam_28 = fac_NVL_exam_28 + fac_RE_exam_28 + fac_cat_exam_28 + 
                      po_exam_28,    
    fac_tot_exam_29 = fac_NVL_exam_29 + fac_RE_exam_29 + fac_cat_exam_29 + 
                      po_exam_29,
    fac_tot_exam_30 = fac_NVL_exam_30 + fac_RE_exam_30 + fac_cat_exam_30 + 
                      po_exam_30,
    # Number of distance glasses provided
    tot_dis_disp_26 = case_when(
      income_subgroup != "Low income" ~ tot_dispensed_26 + po_refrac_26,
      income_subgroup == "Low income" ~ tot_dispensed_26, TRUE ~ NA),
    tot_dis_disp_27 = case_when(
      income_subgroup != "Low income" ~ tot_dispensed_27 + po_refrac_27,
      income_subgroup == "Low income" ~ tot_dispensed_27, TRUE ~ NA),
    tot_dis_disp_28 = case_when(
      income_subgroup != "Low income" ~ tot_dispensed_28 + po_refrac_28,
      income_subgroup == "Low income" ~ tot_dispensed_28, TRUE ~ NA),
    tot_dis_disp_29 = case_when(
      income_subgroup != "Low income" ~ tot_dispensed_29 + po_refrac_29,
      income_subgroup == "Low income" ~ tot_dispensed_29, TRUE ~ NA),
    tot_dis_disp_30 = case_when(
      income_subgroup != "Low income" ~ tot_dispensed_30 + po_refrac_30,
      income_subgroup == "Low income" ~ tot_dispensed_30, TRUE ~ NA)
  )

# --------------------------- Benefits Summaries -------------------------------

df_emp_ben <- df_benefits_USD %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64") & year == 2030 & 
           severity %in% c("moderate", "severe", "blindness")) %>%
  dplyr::select(country, country_code, type, sex, severity, cause_name, npv_mult,
         emp_boost_USD, prod_boost_USD, benefit_group) %>%
  group_by(country, country_code, type, sex, severity, 
           cause_name, benefit_group) %>%
  summarise(npv_mult = first(npv_mult, na_rm = TRUE),
            emp_boost_USD = first(emp_boost_USD, na_rm = TRUE))

df_working_emp <- df_model_severity %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64")) %>%
  dplyr::select(country, country_code, type, sex, severity, cause_name, 
         cat_n_25:cat_n_30, RE_n_25:RE_n_30) %>%
  left_join(df_emp_ben, by = c("country", "country_code", "type", 
                               "sex", "severity", "cause_name")) %>%
  filter(severity %in% c("moderate", "severe", "blindness") &
           benefit_group == "success_mobref_RE") %>%
  mutate(
    emp_ben = case_when(severity %in% c("moderate", "severe", "blindness") ~
                          emp_boost_USD * npv_mult,
                        TRUE ~ NA_real_),
    emp_gain = emp_ben * (cat_n_30 + RE_n_30))

df_prod_ben <- df_benefits_USD %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64") & year == 2030 & 
           severity %in% c("mild", "near vision loss")) %>%
  dplyr::select(country, country_code, type, sex, severity, cause_name, npv_mult,
         prod_boost_USD, benefit_group) %>%
  group_by(country, country_code, type, sex, severity, 
           cause_name, benefit_group) %>%
  summarise(npv_mult       = first(npv_mult, na_rm = TRUE),
            prod_boost_USD = first(prod_boost_USD, na_rm = TRUE))


df_working_prod <- df_model_severity %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64")) %>%
  dplyr::select(country, country_code, type, sex, severity, 
         cause_name, cat_n_25:cat_n_30, 
         RE_n_25:RE_n_30, NVL_n_25:NVL_n_30) %>%
  left_join(df_prod_ben, by = c("country", "country_code", "type", 
                                "sex", "severity", "cause_name")) %>%
  filter(severity %in% c("mild", "near vision loss") &
           benefit_group == "success_mobref_RE") %>%
  mutate(
    prod_ben = case_when(severity %in% c("mild", "near vision loss") ~
                           prod_boost_USD * npv_mult,
                         TRUE ~ NA_real_),
    prod_gain = prod_ben * (NVL_n_30 + cat_n_30 + RE_n_30))

df_care_ben <- df_benefits_USD %>%
  filter(severity %in% c("moderate", "severe", "blindness") & year == 2030) %>%
  dplyr::select(country, country_code, type, sex, severity, cause_name, npv_mult_cg,
         care_msvi_boost_USD, care_blind_boost_USD, benefit_group)


df_all_care <- df_model_severity %>%
  filter(type %in% c("15 to 19", "20 to 24", "25 to 29", "30 to 34", 
                     "35 to 39", "40 to 44", "45 to 49", "50 to 54", 
                     "55 to 59", "60 to 64")) %>%
  dplyr::select(country, country_code, type, sex, severity, 
         cause_name, cat_n_25:cat_n_30, 
         RE_n_25:RE_n_30, NVL_n_25:NVL_n_30) %>%
  left_join(df_care_ben, by = c("country", "country_code", "type", 
                                "sex", "severity", "cause_name")) %>%
  filter(severity %in% c("moderate", "severe", "blindness") &
           benefit_group == "success_mobref_RE") %>%
  mutate(
    msvi_ben  = case_when(severity %in% c("moderate", "severe") ~
                            care_msvi_boost_USD * npv_mult_cg,
                          TRUE ~ NA_real_),
    blind_ben = case_when(severity == "blindness" ~ 
                            care_blind_boost_USD * npv_mult_cg,
                          TRUE ~ NA_real_), 
    msvi_gain  = msvi_ben  * (cat_n_30 + RE_n_30),
    blind_gain = blind_ben * (cat_n_30 + RE_n_30))

# ================================ 9. Costing ==================================

# PSA OPTIMIZATION: Conditional loading for costing data
if (!PSA_SKIP_LOADING) {
  # Unit cost data (USD) - load from file
  df_UC <- read_excel(dp("master_UC.xlsx")) %>%
    mutate(total_UC = total_UC_NO * (1 + params$costing$OH_costs))

  # Training cost data
  df_opto_training  <- read_excel(dp("opto_training_cost.xlsx"))
  df_ophth_edu_cost <- read_excel(dp("ophth_edu_cost.xlsx"))

  # Classification and country code data (reload for costing section)
  df_classification <- read_excel(dp("country_classifications.xlsx"))

  # GDP data (USD) - reload for costing
  df_GDPpc_USD <- read_excel(dp("GDPpc_USD_WDI.xlsx"))
} else {
  # PSA mode: Use pre-loaded raw data, apply OH_costs from params
  df_UC <- df_UC_raw %>%
    mutate(total_UC = total_UC_NO * (1 + params$costing$OH_costs))
}

# -------------------------------- Costing Prep --------------------------------

# Investment case countries
df_IC <- df_classification %>%
  filter(country_code != "CPV" & country_code != "PSE" & country_code != "AFG" &
           income_group == "LMIC") %>%
  dplyr::select(country_code)

# Melt GDPpc data (USD)
df_GDPpc_long_USD <- df_GDPpc_USD %>%
  pivot_longer(cols = starts_with("YR"), 
               names_to = "year", 
               values_to = "GDPpc_USD") %>%
  mutate(year = as.numeric(gsub("YR", "", year)))  

# Extract GDPpc data (PPP & USD)
df_GDPpc_23_USD <- df_GDPpc_long_USD %>%
  filter(year == 2023 & country_code %in% df_IC$country_code) %>%
  dplyr::select(country, country_code, year, GDPpc_USD)

# Merge GDPpc (USD) & growth rate data
df_GDPpc_projections <- df_GDPpc_23_USD %>%
  full_join(df_growth_long, by = c("country_code", "year")) %>%
  arrange(country_code, year)

# Apply growth rate
df_GDPpc_proj <- df_GDPpc_projections %>%
  group_by(country_code) %>%
  mutate(
    growth_multiplier = cumprod(ifelse(is.na(growth_rate), 1, growth_rate)),    # Cumulative growth factor
    GDPpc_USD         = GDPpc_USD[year == 2023] * growth_multiplier             # Apply multiplier
  ) %>%
  ungroup()

# Projected GDP per capita for 2025
df_GDPpc_25 <- df_GDPpc_proj %>%
  filter(year == 2025 & country_code %in% df_IC$country_code) %>%
  dplyr::select(country_code, GDPpc_USD)

# Pivot unit costs by service
df_wide_UC <- df_UC %>%
  dplyr::select(country, country_code, service, equip_cost_WA, medcons_costs_WA,
         transport_costs_median, NC_WF_costs_median, clin_WF_costs_imputed,
         overheads, total_UC) %>%
  pivot_wider(names_from  = service,
              values_from = c(equip_cost_WA, medcons_costs_WA,
                              transport_costs_median, NC_WF_costs_median,
                              clin_WF_costs_imputed, overheads, total_UC))

# -------------------- Apply PSA Sampled Unit Costs -------------------------- #

if (exists("PSA_USE_SAMPLED_UC") && PSA_USE_SAMPLED_UC && exists("df_wide_UC_sampled")) {
  # Replace total_UC columns with sampled values
  # Keep the component cost columns from original df_wide_UC
  # but replace all total_UC_* columns with sampled versions

  # Get the total_UC column names from the sampled data
  sampled_uc_cols <- names(df_wide_UC_sampled)[grepl("^total_UC_", names(df_wide_UC_sampled))]

  # Get non-total_UC columns from original df_wide_UC
  non_uc_cols <- names(df_wide_UC)[!grepl("^total_UC_", names(df_wide_UC))]

  # Merge: keep structure columns from original, replace total_UC from sampled
  df_wide_UC <- df_wide_UC %>%
    dplyr::select(all_of(non_uc_cols)) %>%
    left_join(
      df_wide_UC_sampled %>% dplyr::select(country, country_code, all_of(sampled_uc_cols)),
      by = c("country", "country_code")
    )
}

# ============================== # Parameters # ============================== #

# Inflate to 2025 USD (Q2)
# (FRED Gross Domestic Product: Implicit Price Deflator (GDPDEF))
USD_25_GDP    <- 128.059
USD_07_factor <- USD_25_GDP / 85.576
USD_12_factor <- USD_25_GDP / 92.525
USD_14_factor <- USD_25_GDP / 95.788
USD_17_factor <- USD_25_GDP / 99.390
USD_20_factor <- USD_25_GDP / 104.999
USD_23_factor <- USD_25_GDP / 121.251

# Overhead assumption (use params if available)
OH_costs <- if (exists("params") && !is.null(params$costing$OH_costs)) {
  params$costing$OH_costs
} else { 0.3 }

# Counselor cost (India) - from params
counsel_total_cost <- if (exists("params") && !is.null(params$costing$counsel_total_cost_IND)) {
  params$costing$counsel_total_cost_IND
} else { 2800 }  # (USD)

# Patient travel cost (India) - from params
pat_travel_cost <- if (exists("params") && !is.null(params$costing$pat_travel_cost_IND)) {
  params$costing$pat_travel_cost_IND
} else { 4.60 }  # (USD)

# CHW training cost (VisionSpring) - from params
CHW_cost <- if (exists("params") && !is.null(params$costing$CHW_cost_anchor)) {
  params$costing$CHW_cost_anchor
} else { 125 }  # (USD)

# INR to USD (2025) for surgeon cost
surg_cost_IND <- ((912800 / 74.1) * USD_20_factor) * 4

# Pull GDPpc in Bangladesh for CHW calculation
GDPpc_BD <- df_GDPpc_25 %>%
  filter(country_code == "BGD") %>%
  pull(GDPpc_USD)

# Pull GDPpc in India for counselor calculation
GDPpc_IND <- df_GDPpc_25 %>%
  filter(country_code == "IND") %>%
  pull(GDPpc_USD)

# Biometry WA for equipment and consumables 
biom_equip  <- 1.93 # (USD)
biom_consum <- 0.03 # (USD)

# Unit cost of training / mentoring for high volume surgery
df_train_hv_surg <- tribble( # Data from Judson et al. (2017))
  ~per_surg_14, ~unit, ~study_year, ~who_region,
  4.16,  "USD", "2014", "South-East Asia", 
  11.44, "USD", "2014", "Africa",
  13.89, "USD", "2014", "Americas",
  5.39,  "USD", "2014", "Overall",
  11.44, "USD", "2014", "Median"
) %>%
  mutate(per_surg_25 = per_surg_14 * USD_14_factor) %>%
  dplyr::select(who_region, per_surg_25)

# ----------------------- Community Screening Expansion ------------------------

# Filter for community-based unit cost data
df_screening_UC <- df_UC %>%
  filter(service == "community_screening" |
           service == "school_screening") %>%
  dplyr::select(country, country_code, service, total_UC) %>%
  pivot_wider(names_from = service, values_from = total_UC)

# ---------------------------- Workforce Training ------------------------------

# Training cost per worker (spread over the 4-year training period where applied)
df_train <- df_opto_training %>%
  mutate(# Inflate optometrist training cost to 2025
    total_per_opto_25 = total_per_ref  * USD_07_factor,
    total_per_refrac  = 5000,
    # Assuming twice the cost to train an ophthalmologist
    total_per_ophth_old   = total_per_opto_25 * 2)


# ------------------ Prepare cost driver & unit cost data ----------------------

# Prepare & merge cost drivers data
df_CD_full <- df_model_CD %>%
  dplyr::select(country, country_code, region, who_region, income_subgroup,
         adlt_scr_CHW_26:adlt_scr_CHW_30, kids_scr_sch_26:kids_scr_sch_30, 
         comm_RM_adlt_26:comm_RM_adlt_30, fac_RM_adlt_26:fac_RM_adlt_30, 
         adlt_RM_disp_26:adlt_RM_disp_30,
         adlt_exam_mobref_26:adlt_exam_mobref_30, po_exam_26:po_exam_30,
         fac_npo_exam_26:fac_npo_exam_30, po_refrac_26:po_refrac_30,
         kid_exam_mobref_26:kid_exam_mobref_30, fac_RE_disp_26:fac_RE_disp_30,
         com_k_RE_disp_26:com_k_RE_disp_30, com_a_RE_disp_26:com_a_RE_disp_30,
         second_exam_29:second_exam_30, second_RM_29:second_CM_30, 
         prod_surg_26:prod_surg_30, surgeon_surg_26:surgeon_surg_30,
         new_surgeries_26:new_surgeries_30, new_CHW_26:new_fac_opto_30,
         new_ophth_26:new_ophth_30) %>%
  left_join(df_GDPpc_25, by = "country_code") %>% 
  mutate(join_region = case_when(
    who_region %in% df_train_hv_surg$who_region ~ who_region,
    TRUE ~ "Median"),
    # Income subgroup classification
    inc_group    = case_when(income_subgroup == "Low income"          ~ 1, 
                             income_subgroup == "Lower middle income" ~ 2,
                             income_subgroup == "Upper middle income" ~ 3,
                             TRUE ~ NA),
    prim_prop    = case_when(inc_group == 1 ~ 0.05,
                             inc_group == 2 ~ 0.20,
                             inc_group == 3 ~ 0.40,
                             TRUE ~ NA),
    sectert_prop = 1 - prim_prop,
    telehealth   = case_when(inc_group == 1 ~ 1.0,
                             inc_group != 1 ~ 1.1),
    sur_com_prop = case_when(inc_group == 1 ~ 0.40,
                             inc_group == 2 ~ 0.20,
                             inc_group == 3 ~ 0.00,
                             TRUE ~ NA),
    sur_fac_prop = 1 - sur_com_prop,
    # Fit CHW cost proportionally using Bangladesh observation ($125)           # Reading Glasses for Improved Livelihoods (VisionSpring)
    chw_train_cost   = CHW_cost * (GDPpc_USD / GDPpc_BD),
    counsel_prod     = case_when(
                            inc_group == 1 ~ params$costing$counsel_prod_LIC,
                            inc_group != 1 ~ params$costing$counsel_prod_nonLIC,
                            TRUE           ~ NA),
    # Counseling cost using GDP and observation from India                      
    counsel_cost_IND = counsel_total_cost / counsel_prod,
    counsel_cost     = counsel_cost_IND * (GDPpc_USD / GDPpc_IND),
    # Patient travel unit cost using GDP and observation from India
    travel_UC    = pat_travel_cost * (GDPpc_USD / GDPpc_IND)
  ) %>%
  left_join(df_wide_UC,       by = c("country", "country_code"))    %>%
  left_join(df_train_hv_surg, by = c("join_region" = "who_region")) %>%
  left_join(df_train,         by = "who_region")                    %>%
  mutate(
    ## 1. Expand Community Screening ##
    # Community vision screening (adults)
    comm_adlt_scr_26  = adlt_scr_CHW_26 * total_UC_community_screening,
    comm_adlt_scr_27  = adlt_scr_CHW_27 * total_UC_community_screening,
    comm_adlt_scr_28  = adlt_scr_CHW_28 * total_UC_community_screening,
    comm_adlt_scr_29  = adlt_scr_CHW_29 * total_UC_community_screening,
    comm_adlt_scr_30  = adlt_scr_CHW_30 * total_UC_community_screening,
    # School vision screening (kids)
    school_scr_26     = kids_scr_sch_26 * total_UC_school_screening,
    school_scr_27     = kids_scr_sch_27 * total_UC_school_screening,
    school_scr_28     = kids_scr_sch_28 * total_UC_school_screening,
    school_scr_29     = kids_scr_sch_29 * total_UC_school_screening,
    school_scr_30     = kids_scr_sch_30 * total_UC_school_screening,
    # Intervention 1 total cost
    int_1 = 
      comm_adlt_scr_26 + comm_adlt_scr_27 + comm_adlt_scr_28 + 
      comm_adlt_scr_29 + comm_adlt_scr_30 + school_scr_26 +
      school_scr_27 + school_scr_28 + school_scr_29 + school_scr_30,
    
    ## 2. Have screeners dispense near vision glasses ##
    # Number of near vision glasses provided in community (adults)
    comm_RM_cost_26   = comm_RM_adlt_26 * total_UC_community_RM_glasses,
    comm_RM_cost_27   = comm_RM_adlt_27 * total_UC_community_RM_glasses,
    comm_RM_cost_28   = comm_RM_adlt_28 * total_UC_community_RM_glasses,
    comm_RM_cost_29   = comm_RM_adlt_29 * total_UC_community_RM_glasses,
    comm_RM_cost_30   = comm_RM_adlt_30 * total_UC_community_RM_glasses,
    
    # Intervention 2 total cost
    int_2 = 
      comm_RM_cost_26 + comm_RM_cost_27 + comm_RM_cost_28 +
      comm_RM_cost_29 + comm_RM_cost_30,
    
    ## 3. Expand refraction and optometrist capacity and productivity ##
    # Number of adults provided with a vision exam in community (MICs)
    comm_exam_adlt_26 = adlt_exam_mobref_26 * total_UC_community_exam,
    comm_exam_adlt_27 = adlt_exam_mobref_27 * total_UC_community_exam,
    comm_exam_adlt_28 = adlt_exam_mobref_28 * total_UC_community_exam,
    comm_exam_adlt_29 = adlt_exam_mobref_29 * total_UC_community_exam,
    comm_exam_adlt_30 = adlt_exam_mobref_30 * total_UC_community_exam,
    # Number of people provided with a vision exam in a facility 
    fac_exam_26   = (fac_npo_exam_26 * prim_prop    * total_UC_prim_fac_exam) +
                    (fac_npo_exam_26 * sectert_prop * total_UC_sectert_exam) * 
                     telehealth,
    fac_exam_27   = (fac_npo_exam_27 * prim_prop    * total_UC_prim_fac_exam) +
                    (fac_npo_exam_27 * sectert_prop * total_UC_sectert_exam) * 
                     telehealth,
    fac_exam_28   = (fac_npo_exam_28 * prim_prop    * total_UC_prim_fac_exam) +
                    (fac_npo_exam_28 * sectert_prop * total_UC_sectert_exam) * 
                     telehealth,
    fac_exam_29   = (fac_npo_exam_29 * prim_prop    * total_UC_prim_fac_exam) +
                    (fac_npo_exam_29 * sectert_prop * total_UC_sectert_exam) * 
                     telehealth,
    fac_exam_30   = (fac_npo_exam_30 * prim_prop    * total_UC_prim_fac_exam) +
                    (fac_npo_exam_30 * sectert_prop * total_UC_sectert_exam) * 
                     telehealth,
    # Number of school kids provided with a vision exam in community (mobref)
    school_exams_26   = kid_exam_mobref_26 * total_UC_school_exam,
    school_exams_27   = kid_exam_mobref_27 * total_UC_school_exam,
    school_exams_28   = kid_exam_mobref_28 * total_UC_school_exam,
    school_exams_29   = kid_exam_mobref_29 * total_UC_school_exam,
    school_exams_30   = kid_exam_mobref_30 * total_UC_school_exam,
    # Number of near vision glasses provided in facilities (all)
    fac_RM_glasses_26 = 
      (fac_RM_adlt_26 * prim_prop    * total_UC_prim_fac_RM_glasses) + 
      (fac_RM_adlt_26 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    fac_RM_glasses_27 = 
      (fac_RM_adlt_27 * prim_prop    * total_UC_prim_fac_RM_glasses) + 
      (fac_RM_adlt_27 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    fac_RM_glasses_28 = 
      (fac_RM_adlt_28 * prim_prop    * total_UC_prim_fac_RM_glasses) + 
      (fac_RM_adlt_28 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    fac_RM_glasses_29 = 
      (fac_RM_adlt_29 * prim_prop    * total_UC_prim_fac_RM_glasses) + 
      (fac_RM_adlt_29 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    fac_RM_glasses_30 = 
      (fac_RM_adlt_30 * prim_prop    * total_UC_prim_fac_RM_glasses) + 
      (fac_RM_adlt_30 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    # Number of distance glasses provided in facilities (all)
    fac_CM_glasses_26 = 
      (fac_RE_disp_26 * prim_prop    * total_UC_prim_fac_CM_glasses) + 
      (fac_RE_disp_26 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    fac_CM_glasses_27 = 
      (fac_RE_disp_27 * prim_prop    * total_UC_prim_fac_CM_glasses) + 
      (fac_RE_disp_27 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    fac_CM_glasses_28 = 
      (fac_RE_disp_28 * prim_prop    * total_UC_prim_fac_CM_glasses) + 
      (fac_RE_disp_28 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    fac_CM_glasses_29 = 
      (fac_RE_disp_29 * prim_prop    * total_UC_prim_fac_CM_glasses) + 
      (fac_RE_disp_29 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    fac_CM_glasses_30 = 
      (fac_RE_disp_30 * prim_prop    * total_UC_prim_fac_CM_glasses) + 
      (fac_RE_disp_30 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    # Number of distance glasses provided in community 
    com_a_CM_disp_26  = com_a_RE_disp_26 * total_UC_community_CM_glasses,
    com_a_CM_disp_27  = com_a_RE_disp_27 * total_UC_community_CM_glasses,
    com_a_CM_disp_28  = com_a_RE_disp_28 * total_UC_community_CM_glasses,
    com_a_CM_disp_29  = com_a_RE_disp_29 * total_UC_community_CM_glasses,
    com_a_CM_disp_30  = com_a_RE_disp_30 * total_UC_community_CM_glasses,
    # Number of distance glasses provided in schools
    com_k_CM_disp_26  = com_k_RE_disp_26 * total_UC_school_CM_glasses,
    com_k_CM_disp_27  = com_k_RE_disp_27 * total_UC_school_CM_glasses,
    com_k_CM_disp_28  = com_k_RE_disp_28 * total_UC_school_CM_glasses,
    com_k_CM_disp_29  = com_k_RE_disp_29 * total_UC_school_CM_glasses,
    com_k_CM_disp_30  = com_k_RE_disp_30 * total_UC_school_CM_glasses,
    # Number of people provided a second exam
    sec_exam_29 = 
      (second_exam_29 * prim_prop * total_UC_prim_fac_exam) + 
      (second_exam_29 * sectert_prop * total_UC_sectert_exam),
    sec_exam_30 = 
      (second_exam_30 * prim_prop * total_UC_prim_fac_exam) + 
      (second_exam_30 * sectert_prop * total_UC_sectert_exam),
    # Number of people provided second pair of custom glasses
    sec_CM_disp_29 = 
      (second_CM_29 * prim_prop * total_UC_prim_fac_CM_glasses) + 
      (second_CM_29 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    sec_CM_disp_30 = 
      (second_CM_30 * prim_prop * total_UC_prim_fac_CM_glasses) + 
      (second_CM_30 * sectert_prop * total_UC_sectert_fac_CM_glasses),
    # Number of people provided second pair of ready-made glasses
    sec_RM_disp_29 = 
      (second_RM_29 * prim_prop * total_UC_prim_fac_RM_glasses) + 
      (second_RM_29 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    sec_RM_disp_30 = 
      (second_RM_30 * prim_prop * total_UC_prim_fac_RM_glasses) + 
      (second_RM_30 * sectert_prop * total_UC_sectert_fac_RM_glasses),
    # Total cost of second pair of glasses
    second_glasses = sec_CM_disp_29 + sec_CM_disp_30 + 
      sec_RM_disp_29 + sec_RM_disp_30 +
      sec_exam_29    + sec_exam_30,
    
    # Intervention 3 total cost
    int_3 = 
      second_glasses    + com_k_CM_disp_26  + com_k_CM_disp_27  + 
      com_k_CM_disp_28  + com_k_CM_disp_29  + com_k_CM_disp_30  + 
      com_a_CM_disp_26  + com_a_CM_disp_27  + com_a_CM_disp_28  + 
      com_a_CM_disp_29  + com_a_CM_disp_30  + fac_CM_glasses_26 +
      fac_CM_glasses_27 + fac_CM_glasses_28 + fac_CM_glasses_29 + 
      fac_CM_glasses_30 + fac_RM_glasses_26 + fac_RM_glasses_27 + 
      fac_RM_glasses_28 + fac_RM_glasses_29 + fac_RM_glasses_30 + 
      school_exams_26   + school_exams_27   + school_exams_28   + 
      school_exams_29   + school_exams_30   + fac_exam_26       + 
      fac_exam_27       + fac_exam_28       + fac_exam_29       + 
      fac_exam_30       + comm_exam_adlt_26 + comm_exam_adlt_27 + 
      comm_exam_adlt_28 + comm_exam_adlt_29 + comm_exam_adlt_30,
    
    ## 4. Expand surgeon capacity ##
    # Number of new surgeries with existing surgeons 
    # (Total unit cost + mentorship cost)
    prod_capacity_26 = (prod_surg_26 * sur_com_prop *
                       (total_UC_community_cat_surg + per_surg_25)) +
                       (prod_surg_26 * sur_fac_prop * 
                       (total_UC_sectert_fac_cat_surg + per_surg_25)),
    prod_capacity_27 = (prod_surg_27 * sur_com_prop *
                       (total_UC_community_cat_surg + per_surg_25)) +
                       (prod_surg_27 * sur_fac_prop * 
                       (total_UC_sectert_fac_cat_surg + per_surg_25)),
    prod_capacity_28 = (prod_surg_28 * sur_com_prop *
                       (total_UC_community_cat_surg + per_surg_25)) +
                       (prod_surg_28 * sur_fac_prop * 
                       (total_UC_sectert_fac_cat_surg + per_surg_25)),
    prod_capacity_29 = (prod_surg_29 * sur_com_prop *
                       (total_UC_community_cat_surg + per_surg_25)) +
                       (prod_surg_29 * sur_fac_prop * 
                       (total_UC_sectert_fac_cat_surg + per_surg_25)),
    prod_capacity_30 = (prod_surg_30 * sur_com_prop *
                       (total_UC_community_cat_surg + per_surg_25)) +
                       (prod_surg_30 * sur_fac_prop * 
                       (total_UC_sectert_fac_cat_surg + per_surg_25)),
    
    # Number of new surgeries with new surgeons
    new_surg_cost_26 = 
      (surgeon_surg_26 * sur_com_prop * total_UC_community_cat_surg) +
      (surgeon_surg_26 * sur_fac_prop * total_UC_sectert_fac_cat_surg),
    new_surg_cost_27 = 
      (surgeon_surg_27 * sur_com_prop * total_UC_community_cat_surg) +
      (surgeon_surg_27 * sur_fac_prop * total_UC_sectert_fac_cat_surg),
    new_surg_cost_28 = 
      (surgeon_surg_28 * sur_com_prop * total_UC_community_cat_surg) +
      (surgeon_surg_28 * sur_fac_prop * total_UC_sectert_fac_cat_surg),
    new_surg_cost_29 = 
      (surgeon_surg_29 * sur_com_prop * total_UC_community_cat_surg) +
      (surgeon_surg_29 * sur_fac_prop * total_UC_sectert_fac_cat_surg),
    new_surg_cost_30 = 
      (surgeon_surg_30 * sur_com_prop * total_UC_community_cat_surg) +
      (surgeon_surg_30 * sur_fac_prop * total_UC_sectert_fac_cat_surg),
    
    # Intervention 4 total cost
    int_4 = 
      prod_capacity_26 + prod_capacity_27 + prod_capacity_28 + 
      prod_capacity_29 + prod_capacity_30 + new_surg_cost_26 + 
      new_surg_cost_27 + new_surg_cost_28 + new_surg_cost_29 + new_surg_cost_30,
    
    ## 5. Address patient barriers ##
    # Number of new surgeries (transport cost for patients + counselling cost)
    barrier_cost_26 = (new_surgeries_26 * sur_com_prop * 
                      (travel_UC + counsel_cost)) +
                      (new_surgeries_26 * sur_fac_prop * 
                      (travel_UC + counsel_cost)),
    barrier_cost_27 = (new_surgeries_27 * sur_com_prop * 
                      (travel_UC + counsel_cost)) +
                      (new_surgeries_27 * sur_fac_prop * 
                      (travel_UC + counsel_cost)),
    barrier_cost_28 = (new_surgeries_28 * sur_com_prop * 
                      (travel_UC + counsel_cost)) +
                      (new_surgeries_28 * sur_fac_prop * 
                      (travel_UC + counsel_cost)),
    barrier_cost_29 = (new_surgeries_29 * sur_com_prop * 
                      (travel_UC + counsel_cost)) +
                      (new_surgeries_29 * sur_fac_prop * 
                      (travel_UC + counsel_cost)),
    barrier_cost_30 = (new_surgeries_30 * sur_com_prop * 
                      (travel_UC + counsel_cost)) +
                      (new_surgeries_30 * sur_fac_prop * 
                      (travel_UC + counsel_cost)),
    
    # Intervention 5 total cost
    int_5 = 
      barrier_cost_26 + barrier_cost_27 + barrier_cost_28 + 
      barrier_cost_29 + barrier_cost_30,
    
    ## 6. Improve cataract surgical quality ##
    # Number of new surgeries (biometry cost + post-op refraction)
    # Biometry component 
    biom_cost       = biom_equip + biom_consum + nurse_10min,
    qual_biom_26    = (new_surgeries_26 * sur_com_prop * biom_cost) +
                      (new_surgeries_26 * sur_fac_prop * biom_cost),
    qual_biom_27    = (new_surgeries_27 * sur_com_prop * biom_cost) +
                      (new_surgeries_27 * sur_fac_prop * biom_cost),
    qual_biom_28    = (new_surgeries_28 * sur_com_prop * biom_cost) +
                      (new_surgeries_28 * sur_fac_prop * biom_cost),
    qual_biom_29    = (new_surgeries_29 * sur_com_prop * biom_cost) +
                      (new_surgeries_29 * sur_fac_prop * biom_cost),
    qual_biom_30    = (new_surgeries_30 * sur_com_prop * biom_cost) +
                      (new_surgeries_30 * sur_fac_prop * biom_cost),
    # Post-op refraction component
    qual_po_26      = (po_exam_26   * total_UC_sectert_exam) + 
                      (po_refrac_26 * total_UC_sectert_fac_CM_glasses),
    qual_po_27      = (po_exam_27   * total_UC_sectert_exam) + 
                      (po_refrac_27 * total_UC_sectert_fac_CM_glasses),
    qual_po_28      = (po_exam_28   * total_UC_sectert_exam) + 
                      (po_refrac_28 * total_UC_sectert_fac_CM_glasses),
    qual_po_29      = (po_exam_29   * total_UC_sectert_exam) + 
                      (po_refrac_29 * total_UC_sectert_fac_CM_glasses),
    qual_po_30      = (po_exam_30   * total_UC_sectert_exam) + 
                      (po_refrac_30 * total_UC_sectert_fac_CM_glasses),
    # Combined total 
    qual_tot_26     = qual_biom_26 + qual_po_26,
    qual_tot_27     = qual_biom_27 + qual_po_27,
    qual_tot_28     = qual_biom_28 + qual_po_28,
    qual_tot_29     = qual_biom_29 + qual_po_29,
    qual_tot_30     = qual_biom_30 + qual_po_30,
    
    # Intervention 6 total cost
    int_6 = 
      qual_tot_26 + qual_tot_27 + qual_tot_28 + qual_tot_29 + qual_tot_30,
    
    ## 7. Workforce Training ##
    # CHW training cost
    chw_train_cost_26 = new_CHW_26 * chw_train_cost,
    chw_train_cost_27 = new_CHW_27 * chw_train_cost,
    chw_train_cost_28 = new_CHW_28 * chw_train_cost,
    chw_train_cost_29 = new_CHW_29 * chw_train_cost,
    chw_train_cost_30 = new_CHW_30 * chw_train_cost,
    # Split facility refractionists and optometrists
    new_fac_ref_26    = new_fac_opto_26,
    new_fac_ref_27    = new_fac_opto_27,
    new_fac_ref_28    = new_fac_opto_28,
    new_fac_ref_29    = new_fac_opto_29 * 0.5,
    new_fac_ref_30    = new_fac_opto_30 * 0.5,
    new_VC_optom_26   = 0,
    new_VC_optom_27   = 0,
    new_VC_optom_28   = 0,
    new_VC_optom_29   = new_fac_opto_29 * 0.5,
    new_VC_optom_30   = new_fac_opto_30 * 0.5,
    
    # Cost of a refractionist (VC or mobile)
    refrac_IND      = 5000, # (USD)
    refrac_cost     = refrac_IND * (GDPpc_USD / GDPpc_IND),
    
    # CHW annual training cost
    CHW_cost_26    = new_CHW_26 * chw_train_cost,
    CHW_cost_27    = new_CHW_26 * chw_train_cost,
    CHW_cost_28    = new_CHW_26 * chw_train_cost,
    CHW_cost_29    = new_CHW_26 * chw_train_cost,
    CHW_cost_30    = new_CHW_26 * chw_train_cost,
    
    # Mobile refractionist annual training cost 
    mobref_cost_26 = new_mobref_27 * refrac_cost / 2,
    mobref_cost_27 = new_mobref_27 * refrac_cost,
    mobref_cost_28 = new_mobref_27 * refrac_cost,
    mobref_cost_29 = new_mobref_27 * refrac_cost,
    mobref_cost_30 = new_mobref_27 * refrac_cost / 2,
    
    # Vision center refractionist
    refrac_cost_26 = new_mobref_27 * refrac_cost / 2,
    refrac_cost_27 = new_mobref_27 * refrac_cost,
    refrac_cost_28 = (new_mobref_27 * refrac_cost / 2) + 
                     (new_mobref_27 * refrac_cost / 4),
    refrac_cost_29 = new_mobref_27 * refrac_cost / 2,
    refrac_cost_30 = (new_mobref_27 * refrac_cost / 4),
    
    # Vision center optometrists
    ann_opto_cost  = new_mobref_27 * 0.5 * total_per_opto_25 / 4,
    VCopto_cost_26 = ann_opto_cost,
    VCopto_cost_27 = ann_opto_cost * 2,
    VCopto_cost_28 = ann_opto_cost * 2,
    VCopto_cost_29 = ann_opto_cost * 2,
    VCopto_cost_30 = ann_opto_cost,
    
    # Combined optometrist and refractionist (VC and mobile) cost by year
    opref_cost_26  = mobref_cost_26 + refrac_cost_26 + VCopto_cost_26,
    opref_cost_27  = mobref_cost_27 + refrac_cost_27 + VCopto_cost_27,
    opref_cost_28  = mobref_cost_28 + refrac_cost_28 + VCopto_cost_28,
    opref_cost_29  = mobref_cost_29 + refrac_cost_29 + VCopto_cost_29,
    opref_cost_30  = mobref_cost_30 + refrac_cost_30 + VCopto_cost_30,
    
    # Ophthalmologists / Surgeons
    ann_ophth_cost = new_ophth_29 * total_per_ophth / 4,
    ophth_cost_26  = ann_ophth_cost,
    ophth_cost_27  = ann_ophth_cost * 2,
    ophth_cost_28  = ann_ophth_cost * 2,
    ophth_cost_29  = ann_ophth_cost * 2,
    ophth_cost_30  = ann_ophth_cost,
    
    # Training total costs
    chw_tot    = CHW_cost_26 + CHW_cost_27 + CHW_cost_28 + 
                 CHW_cost_29 + CHW_cost_30,
    mobref_tot = mobref_cost_26 + mobref_cost_27 + mobref_cost_28 + 
                 mobref_cost_29 + mobref_cost_30,
    refrac_tot = refrac_cost_26 + refrac_cost_27 + refrac_cost_28 + 
                 refrac_cost_29 + refrac_cost_30,
    VCopto_tot = VCopto_cost_26 + VCopto_cost_27 + VCopto_cost_28 + 
                 VCopto_cost_29 + VCopto_cost_30,
    ophth_tot  = ophth_cost_26 + ophth_cost_27 + ophth_cost_28 + 
                 ophth_cost_29 + ophth_cost_30,
    op_ref_tot = mobref_tot + refrac_tot + VCopto_tot,
    
    # Intervention 7 total cost
    int_7 = 
      chw_tot + mobref_tot + refrac_tot + VCopto_tot + ophth_tot,
    
    # Total cost
    total_cost_26 = 
      comm_adlt_scr_26  + school_scr_26     + comm_RM_cost_26   +
      comm_exam_adlt_26 + fac_exam_26       + school_exams_26   + 
      fac_RM_glasses_26 + fac_CM_glasses_26 + com_a_CM_disp_26  +
      com_k_CM_disp_26  + new_surg_cost_26  + prod_capacity_26  +
      barrier_cost_26   + qual_tot_26,
    total_cost_27 = 
      comm_adlt_scr_27  + school_scr_27     + comm_RM_cost_27   +
      comm_exam_adlt_27 + fac_exam_27       + school_exams_27   + 
      fac_RM_glasses_27 + fac_CM_glasses_27 + com_a_CM_disp_27  +
      com_k_CM_disp_27  + new_surg_cost_27  + prod_capacity_27  + 
      barrier_cost_27   + qual_tot_27,
    total_cost_28 = 
      comm_adlt_scr_28  + school_scr_28     + comm_RM_cost_28   +
      comm_exam_adlt_28 + fac_exam_28       + school_exams_28   + 
      fac_RM_glasses_28 + fac_CM_glasses_28 + com_a_CM_disp_28  +
      com_k_CM_disp_28  + new_surg_cost_28  + prod_capacity_28  +
      barrier_cost_28   + qual_tot_28,
    total_cost_29 = 
      comm_adlt_scr_29  + school_scr_29     + comm_RM_cost_29   +
      comm_exam_adlt_29 + fac_exam_29       + school_exams_29   + 
      fac_RM_glasses_29 + fac_CM_glasses_29 + com_a_CM_disp_29  +
      com_k_CM_disp_29  + new_surg_cost_29  + prod_capacity_29  + 
      barrier_cost_29   + qual_tot_29,
    total_cost_30 = 
      comm_adlt_scr_30  + school_scr_30     + comm_RM_cost_30   +
      comm_exam_adlt_30 + fac_exam_30       + school_exams_30   + 
      fac_RM_glasses_30 + fac_CM_glasses_30 + com_a_CM_disp_30  +
      com_k_CM_disp_30  + new_surg_cost_30  + prod_capacity_30 +
      barrier_cost_30   + qual_tot_30,
    
    total_cost = 
      int_1 + int_2 + int_3 + int_4 + int_5 + int_6 + int_7,
    
    # Training dispersed
    int_1_fin = int_1 + chw_tot,
    int_3_fin = int_3 + mobref_tot + refrac_tot + VCopto_tot,
    int_4_fin = int_4 + ophth_tot,

    total_cost_fin  = int_1_fin + int_2 + int_3_fin + int_4_fin + int_5 + int_6,

# ==================== INTERVENTION COSTS BY YEAR (with training) ==============

    # Intervention 1: CHW-led screening (community + school + CHW training)
    int_1_26 = comm_adlt_scr_26 + school_scr_26 + CHW_cost_26,
    int_1_27 = comm_adlt_scr_27 + school_scr_27 + CHW_cost_27,
    int_1_28 = comm_adlt_scr_28 + school_scr_28 + CHW_cost_28,
    int_1_29 = comm_adlt_scr_29 + school_scr_29 + CHW_cost_29,
    int_1_30 = comm_adlt_scr_30 + school_scr_30 + CHW_cost_30,

    # Intervention 2: Near vision glasses dispensing
    int_2_26 = comm_RM_cost_26,
    int_2_27 = comm_RM_cost_27,
    int_2_28 = comm_RM_cost_28,
    int_2_29 = comm_RM_cost_29,
    int_2_30 = comm_RM_cost_30,

    # Intervention 3: Refraction/optometrist capacity (exams + glasses + training)
    int_3_26 = com_k_CM_disp_26 + com_a_CM_disp_26 + fac_CM_glasses_26 + fac_RM_glasses_26 +
               school_exams_26 + fac_exam_26 + comm_exam_adlt_26 + opref_cost_26,
    int_3_27 = com_k_CM_disp_27 + com_a_CM_disp_27 + fac_CM_glasses_27 + fac_RM_glasses_27 +
               school_exams_27 + fac_exam_27 + comm_exam_adlt_27 + opref_cost_27,
    int_3_28 = com_k_CM_disp_28 + com_a_CM_disp_28 + fac_CM_glasses_28 + fac_RM_glasses_28 +
               school_exams_28 + fac_exam_28 + comm_exam_adlt_28 + opref_cost_28,
    int_3_29 = com_k_CM_disp_29 + com_a_CM_disp_29 + fac_CM_glasses_29 + fac_RM_glasses_29 +
               school_exams_29 + fac_exam_29 + comm_exam_adlt_29 + opref_cost_29 +
               sec_CM_disp_29 + sec_RM_disp_29 + sec_exam_29,
    int_3_30 = com_k_CM_disp_30 + com_a_CM_disp_30 + fac_CM_glasses_30 + fac_RM_glasses_30 +
               school_exams_30 + fac_exam_30 + comm_exam_adlt_30 + opref_cost_30 +
               sec_CM_disp_30 + sec_RM_disp_30 + sec_exam_30,

    # Intervention 4: Surgical capacity (prod + new surgeries + ophth training)
    int_4_26 = prod_capacity_26 + new_surg_cost_26 + ophth_cost_26,
    int_4_27 = prod_capacity_27 + new_surg_cost_27 + ophth_cost_27,
    int_4_28 = prod_capacity_28 + new_surg_cost_28 + ophth_cost_28,
    int_4_29 = prod_capacity_29 + new_surg_cost_29 + ophth_cost_29,
    int_4_30 = prod_capacity_30 + new_surg_cost_30 + ophth_cost_30,

    # Intervention 5: Patient barriers (transport + counseling)
    int_5_26 = barrier_cost_26,
    int_5_27 = barrier_cost_27,
    int_5_28 = barrier_cost_28,
    int_5_29 = barrier_cost_29,
    int_5_30 = barrier_cost_30,

    # Intervention 6: Quality (biometry + post-op refraction)
    int_6_26 = qual_tot_26,
    int_6_27 = qual_tot_27,
    int_6_28 = qual_tot_28,
    int_6_29 = qual_tot_29,
    int_6_30 = qual_tot_30
  )

int_costs <- df_CD_full %>%
  dplyr::select(country, country_code, 
                int_1_26:int_1_30,
                intervention_1 = int_1_fin,
                int_2_26:int_2_30,
                intervention_2 = int_2, 
                int_3_26:int_3_30,
                intervention_3 = int_3_fin, 
                int_4_26:int_4_30,
                intervention_4 = int_4_fin,
                int_5_26:int_5_30,
                intervention_5 = int_5, 
                int_6_26:int_6_30,
                intervention_6 = int_6, 
                total_cost     = total_cost_fin)

# ============================ Results Summary =================================

# Results Summary
full_BCA_results <- int_costs %>%
  left_join(df_curr_prod_annual %>% select(-c(emp_gain_25, prod_gain_25, 
                                              care_gain_25)), 
            by = "country_code") %>%
  left_join(df_model_school %>% select(country_code, total_1yr_26:EYOS_gain), 
            by = "country_code") %>%
  mutate(total_benefit = emp_gain + prod_gain + care_gain + edu_gain) %>%
  left_join(df_road_PAF_results %>% select(country_code, att_26:att_tot, 
                                           att_inj_26:att_inj_tot), 
            by = "country_code") %>%
  left_join(df_longevity_results, by = "country_code") %>%
  left_join(df_depression %>% select(country_code, VI_dep_26:VI_dep_30),
            by = "country_code") %>%
  select(-c(country.x, country.y, country.x.x, country.y.y)) %>%
  left_join(df_classification, by = "country_code") %>%
  mutate(BCR = total_benefit / total_cost)

# Current productivity benefits by age
df_age_curr_prod <- df_benefits_USD %>%
  group_by(type, year, country_code) %>%
  summarise(
    emp_gain         = sum(emp_gain_USD,        na.rm = TRUE),
    prod_gain        = sum(prod_gain_USD,       na.rm = TRUE),
    care_msvi_gain   = sum(care_msvi_gain_USD,  na.rm = TRUE),
    care_blind_gain  = sum(care_blind_gain_USD, na.rm = TRUE),
  ) %>%
  mutate(care_gain = care_msvi_gain + care_blind_gain)

# Learning benefits by Age
prop_5_9 <- df_full_edu %>%
  filter(age < 10) %>%
  group_by(country_code) %>%
  summarise(edu_ben = sum(URE_cost, na.rm = TRUE)) %>%
  left_join(df_cost, by = "country_code") %>%
  mutate(prop_5_9 = edu_ben / total_cost_1yr) %>%
  select(country_code, prop_5_9)

edu_by_age <- full_BCA_results %>%
  left_join(prop_5_9, by = "country_code") %>%
  mutate(
    # 5-9 year olds
    total_5_9_26  = total_1yr_26 * prop_5_9,
    total_5_9_27  = total_1yr_27 * prop_5_9,
    total_5_9_28  = total_1yr_28 * prop_5_9,
    total_5_9_29  = total_1yr_29 * prop_5_9,
    total_5_9_30  = total_1yr_30 * prop_5_9,
    # 10-14 year olds (remainder)
    total_10_14_26 = total_1yr_26 - total_5_9_26,
    total_10_14_27 = total_1yr_27 - total_5_9_27,
    total_10_14_28 = total_1yr_28 - total_5_9_28,
    total_10_14_29 = total_1yr_29 - total_5_9_29,
    total_10_14_30 = total_1yr_30 - total_5_9_30
  ) %>%
  select(country_code, starts_with("total_5_9"), starts_with("total_10_14")) %>%
  pivot_longer(
    cols = starts_with("total_"),
    names_to = c("type", "year"),
    names_pattern = "total_(5_9|10_14)_(\\d+)",
    values_to = "edu_gain"
  ) %>%
  mutate(
    type = case_when(
      type == "5_9"   ~ "5 to 9",
      type == "10_14" ~ "10 to 14"
    ),
    year = as.numeric(paste0("20", year))
  )

# All benefits by country and 5 year age bands
age_benefits_country <- df_age_curr_prod %>%
  left_join(edu_by_age, by = c("country_code", "type", "year")) %>%
  mutate(edu_gain = ifelse(is.na(edu_gain), 0, edu_gain)) %>%
  select(-care_msvi_gain, -care_blind_gain) %>%
  filter(year != 2025) %>%
  pivot_wider(
    names_from = year,
    values_from = c(emp_gain, prod_gain, care_gain, edu_gain),
    names_sep = "_"
  ) %>%
  rename_with(~ str_replace(.x, "_20(\\d{2})$", "_\\1"),
              matches("_20\\d{2}$")) %>%
  left_join(df_classification, by = "country_code")

# All benefits by age band (Global)
age_benefits_global <- age_benefits_country %>%
  group_by(type) %>%
  summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))

# =========================== 10. Write Results ================================
# Writes deterministic point-estimate outputs to results/

if (!PSA_SKIP_LOADING) {

  # Write to ../results when it exists, otherwise to ./results
  results_dir <- if (dir.exists("../results")) {
    "../results"
  } else {
    if (!dir.exists("results")) dir.create("results", recursive = TRUE)
    "results"
  }

  yrs2  <- c("26", "27", "28", "29", "30")

  # ---- Table 1, Panel A: monetised economic benefits -------------------------
  edu_total <- sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
                   df_model_school$total_1yr_28, df_model_school$total_1yr_29,
                   df_model_school$total_1yr_30, na.rm = TRUE)
  emp_total  <- sum(df_country_curr_prod$emp_gain,  na.rm = TRUE)
  prod_total <- sum(df_country_curr_prod$prod_gain, na.rm = TRUE)
  care_total <- sum(df_country_curr_prod$care_gain, na.rm = TRUE)
  ben_total  <- emp_total + prod_total + care_total + edu_total

  table1A <- tibble::tibble(
    Category     = c("Employment", "Occupational productivity",
                     "Caregiving", "Learning", "Total"),
    Estimate_USD = c(emp_total, prod_total, care_total, edu_total, ben_total)
  )

  # ---- Table 1, Panel B: intervention costs ----------------------------------
  cost_total <- sum(df_CD_full$total_cost_fin, na.rm = TRUE)
  table1B <- tibble::tibble(
    Intervention = c("1: Expansion of community screening",
                     "2: On-the-spot provision of near-vision spectacles",
                     "3: Expansion of refraction and eye examination capacity",
                     "4: Increased cataract surgical capacity",
                     "5: Removal of barriers to uptake",
                     "6: Improvements in cataract surgical quality",
                     "Total"),
    Estimate_USD = c(sum(df_CD_full$int_1_fin, na.rm = TRUE),
                     sum(df_CD_full$int_2,     na.rm = TRUE),
                     sum(df_CD_full$int_3_fin, na.rm = TRUE),
                     sum(df_CD_full$int_4_fin, na.rm = TRUE),
                     sum(df_CD_full$int_5,     na.rm = TRUE),
                     sum(df_CD_full$int_6,     na.rm = TRUE),
                     cost_total)
  )

  # ---- Table 1, Panel C: social impacts --------------------------------------
  table1C <- tibble::tibble(
    Outcome  = c("Equivalent years of schooling attained",
                 "Transport deaths averted",
                 "Transport injuries averted",
                 "Cumulative cases of depression averted by 2030",
                 "Deaths averted for 65-74 year olds",
                 "Years of life gained for 65-74 year olds"),
    Estimate = c(sum(df_model_school$EYOS_gain,             na.rm = TRUE),
                 sum(df_road_PAF_results$att_tot,           na.rm = TRUE),
                 sum(df_road_PAF_results$att_inj_tot,       na.rm = TRUE),
                 sum(df_depression$VI_dep_30,               na.rm = TRUE),
                 sum(df_longevity_results$total_mort,       na.rm = TRUE),
                 sum(df_longevity_results$total_years,      na.rm = TRUE))
  )

  # ---- VI cases averted by cause (2030 vs baseline-2030) ---------------------
  vi_averted <- tibble::tibble(
    Cause                = c("Near vision loss (presbyopia)",
                             "Distance refractive error",
                             "Cataract", "Total"),
    Baseline_2030        = c(sum(df_model_country$NVL_n_30, na.rm = TRUE),
                             sum(df_model_country$RE_n_30,  na.rm = TRUE),
                             sum(df_model_country$cat_n_30, na.rm = TRUE),
                             NA_real_),
    With_Investment_2030 = c(sum(df_model_country$ICP_NVL_30, na.rm = TRUE),
                             sum(df_model_country$ICP_RE_30,  na.rm = TRUE),
                             sum(df_model_country$ICP_cat_30, na.rm = TRUE),
                             NA_real_)
  )
  vi_averted$Baseline_2030[4]        <- sum(vi_averted$Baseline_2030[1:3])
  vi_averted$With_Investment_2030[4] <- sum(vi_averted$With_Investment_2030[1:3])
  vi_averted <- vi_averted %>%
    dplyr::mutate(Averted_2030  = Baseline_2030 - With_Investment_2030,
                  Pct_Reduction = 100 * Averted_2030 / Baseline_2030)

  # ---- Headline summary ------------------------------------------------------
  headline <- tibble::tibble(
    Metric = c("Total cost (USD)", "Total monetised benefits (USD)",
               "Benefit-cost ratio (BCR)",
               "VI cases averted in 2030", "VI reduction in 2030 (%)",
               "Countries with BCR > 15 (%)",
               "Countries with BCR > 5 (%)",
               "Countries with BCR > 1 (%)",
               "Countries modelled (n)"),
    Value  = c(cost_total, ben_total, ben_total / cost_total,
               vi_averted$Averted_2030[4], vi_averted$Pct_Reduction[4],
               100 * mean(full_BCA_results$BCR > 15, na.rm = TRUE),
               100 * mean(full_BCA_results$BCR > 5,  na.rm = TRUE),
               100 * mean(full_BCA_results$BCR > 1,  na.rm = TRUE),
               dplyr::n_distinct(full_BCA_results$country_code))
  )

  # ---- Annual global time series --------------------------------------------
  col_sum <- function(df, col) if (col %in% names(df)) sum(df[[col]], na.rm = TRUE) else NA_real_
  yr_long <- function(prefix, df, n2) col_sum(df, paste0(prefix, n2))

  annual_ts <- tibble::tibble(
    Year                     = 2026:2030,
    Cost_USD                 = sapply(yrs2, function(n2)
      sum(col_sum(df_CD_full, paste0("int_1_", n2)),
          col_sum(df_CD_full, paste0("int_2_", n2)),
          col_sum(df_CD_full, paste0("int_3_", n2)),
          col_sum(df_CD_full, paste0("int_4_", n2)),
          col_sum(df_CD_full, paste0("int_5_", n2)),
          col_sum(df_CD_full, paste0("int_6_", n2)), na.rm = TRUE)),
    Employment_USD           = sapply(2026:2030, function(y)
      sum(df_country_curr_prod$emp_gain[df_country_curr_prod$year == y],  na.rm = TRUE)),
    Productivity_USD         = sapply(2026:2030, function(y)
      sum(df_country_curr_prod$prod_gain[df_country_curr_prod$year == y], na.rm = TRUE)),
    Caregiving_USD           = sapply(2026:2030, function(y)
      sum(df_country_curr_prod$care_gain[df_country_curr_prod$year == y], na.rm = TRUE)),
    Learning_USD             = sapply(yrs2, yr_long, prefix = "total_1yr_",  df = df_model_school),
    EYOS                     = sapply(yrs2, yr_long, prefix = "total_EYOS_", df = df_model_school),
    Depression_averted       = sapply(yrs2, yr_long, prefix = "VI_dep_",     df = df_depression),
    Traffic_deaths_averted   = sapply(yrs2, yr_long, prefix = "att_",        df = df_road_PAF_results),
    Traffic_injuries_averted = sapply(yrs2, yr_long, prefix = "att_inj_",    df = df_road_PAF_results),
    Longevity_deaths_averted = sapply(yrs2, yr_long, prefix = "mort_",       df = df_longevity_results),
    Longevity_years_gained   = sapply(yrs2, yr_long, prefix = "years_",      df = df_longevity_results)
  )

  # ---- Country-level outputs -------------------------------------------------
  country_bcr <- full_BCA_results %>%
    dplyr::select(country_code,
                  dplyr::any_of(c("country", "region", "income_group",
                                  "income_subgroup")),
                  total_cost, total_benefit, BCR)

  vi_prevalence_country <- df_model_country %>%
    dplyr::select(country_code,
                  dplyr::starts_with("NVL_n_"),  dplyr::starts_with("ICP_NVL_"),
                  dplyr::starts_with("RE_n_"),   dplyr::starts_with("ICP_RE_"),
                  dplyr::starts_with("cat_n_"),  dplyr::starts_with("ICP_cat_"))

  # ---- Write workbook --------------------------------------------------------
  out_path <- file.path(results_dir, "IC_Model_results.xlsx")
  writexl::write_xlsx(
    list(
      Headline_Summary              = headline,
      Table1A_Economic_Benefits     = table1A,
      Table1B_Costs_by_Intervention = table1B,
      Table1C_Social_Impacts        = table1C,
      VI_Cases_Averted_by_Cause     = vi_averted,
      Annual_Time_Series            = annual_ts,
      Country_BCR                   = country_bcr,
      Country_Costs                 = int_costs,
      VI_Prevalence_Country         = vi_prevalence_country,
      Benefits_by_Age_Global        = age_benefits_global,
      Benefits_by_Age_Country       = age_benefits_country
    ),
    path = out_path
  )
}

# ============================================================================ #