# =============================================================================
# PSA (Full Model Re-Runs)
# =============================================================================
# The manuscript run of this script (10,000 iterations, seed 12345, several
# hours) is bundled in the data folder as
# data/PSA_Results_Comprehensive_10k.xlsx (+ _10k_Summary.xlsx); the published
# uncertainty intervals and Figure S5 can be verified against it without
# re-running. run_CO.R runs a short demonstration PSA by default

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(stringr)
library(ggplot2)
library(readxl)
library(writexl)
library(parallel)
library(doParallel)
library(foreach)

# Use up to 10 cores, leaving one free
n_cores_available <- detectCores()
n_cores <- min(10, n_cores_available - 1)

# =============================================================================
#                    SECTION 1: PRE-LOAD ALL STATIC DATA
# =============================================================================

# Input data directory: the data/ folder next to code/ (the working
# directory), or the working directory itself (flat layout).
if (!exists("DATA_DIR")) {
  DATA_DIR <- if (dir.exists("../data")) normalizePath("../data") else getwd()
}
dp <- function(f) file.path(DATA_DIR, f)

# Create a list to hold all static data
static_data <- list()

# -------------------- Prevalence Data --------------------

static_data$df_env1     <- read_excel(dp("env_EA_OC_ME_AF.xlsx"))
static_data$df_env2     <- read_excel(dp("env_EU_HI_LAC_SA.xlsx"))
static_data$df_cause1   <- read_excel(dp("cause_EA_OC_ME_AF.xlsx"))
static_data$df_cause2   <- read_excel(dp("cause_EU_HI_LAC_SA.xlsx"))
static_data$df_causereg <- read_excel(dp("cause_region.xlsx"))

# -------------------- Classification Data --------------------
static_data$df_classification <- read_excel(dp("country_classifications.xlsx"))
static_data$country_IDs       <- read_excel(dp("country_codes.xlsx"))

# -------------------- GNI Data --------------------
static_data$df_GNIpc_PPP <- read_excel(dp("WDI_GNIpc_countries_PPPcurrent.xlsx"))
static_data$df_GNIpc_USD <- read_excel(dp("WDI_GNIpc_countries_AtlasCurrentUSD.xlsx"))
static_data$df_GNI_23    <- read_excel(dp("GNI_23_WDI.xlsx"))
static_data$df_proj_GNI  <- read_excel(dp("growth_proj_SSP.xlsx"))

# -------------------- GDP Data --------------------
static_data$df_GDPpc_PPP <- read_excel(dp("GDPpc_PPP_WDI.xlsx"))
static_data$df_GDPpc_USD <- read_excel(dp("GDPpc_USD_WDI.xlsx"))
static_data$df_GDPpc_LCU <- read_excel(dp("GDPpc_LCU_WDI.xlsx"))
static_data$df_GDP_PPP   <- read_excel(dp("GDP_PPP_WDI.xlsx"))
static_data$df_GDP_USD   <- read_excel(dp("GDP_USD_WDI.xlsx"))
static_data$df_GDP_LCU   <- read_excel(dp("GDP_LCU_WDI.xlsx"))

# -------------------- Employment Data --------------------
static_data$df_EPR <- read_excel(dp("EPR_15plus_ILO_10yr.xlsx"))

# -------------------- Population Data --------------------
static_data$df_pop_perc    <- read_excel(dp("population_percentages_WDI.xlsx"))
static_data$df_pop_1yr     <- read_excel(dp("population_1yr_UN.xlsx"))
static_data$df_life_exp    <- read_excel(dp("life_expectancy_UN.xlsx"))
static_data$df_pop_30_wide <- read_excel(dp("UN_pop_30.xlsx"))
static_data$df_pop_29_wide <- read_excel(dp("UN_pop_29.xlsx"))
static_data$df_pop_28_wide <- read_excel(dp("UN_pop_28.xlsx"))
static_data$df_pop_27_wide <- read_excel(dp("UN_pop_27.xlsx"))
static_data$df_pop_26_wide <- read_excel(dp("UN_pop_26.xlsx"))
static_data$df_pop_25_wide <- read_excel(dp("UN_pop_25.xlsx"))

# -------------------- GBD Mortality Data --------------------
static_data$df_allcause_mort_n    <- read_excel(dp("allcause_mort_n.xlsx"))
static_data$df_allcause_mort_rate <- read_excel(dp("allcause_mort_rate.xlsx"))

# -------------------- Visual Impairment Data --------------------
static_data$df_VI_20_n        <- read_excel(dp("VI_prev_2020_n.xlsx"))
static_data$df_VI_20_rate     <- read_excel(dp("VI_prev_2020_rate.xlsx"))
static_data$df_VI_20_tot_n    <- read_excel(dp("VI_totprev_20_n.xlsx"))
static_data$df_VI_20_tot_rate <- read_excel(dp("VI_totprev_20_rate.xlsx"))
static_data$df_VI_comb_prev_n <- read_excel(dp("VI_comb_prev_20_n.xlsx"))
static_data$df_VI_comb_tot_n  <- read_excel(dp("VI_comb_totprev_20_n.xlsx"))

# -------------------- Traffic/Road Data --------------------
static_data$df_road_mort_n         <- read_excel(dp("road_mort_n_all.xlsx"))
static_data$df_road_mort_rate      <- read_excel(dp("road_mort_rate.xlsx"))
static_data$df_road_incidence_n    <- read_excel(dp("road_incidence_n.xlsx"))
static_data$df_road_incidence_rate <- read_excel(dp("road_incidence_rate.xlsx"))
static_data$df_traffic_mort        <- read_excel(dp("traffic_mortality_per100K_WHO.xls"))
static_data$df_driver_prev_SR      <- read_excel(dp("SR_VI_prev_extraction.xlsx"))
static_data$df_GBD_prev_male_SR    <- read_excel(dp("VI_prev_rate_m_SR.xlsx"))
static_data$df_21_driverprev       <- read_excel(dp("driverprev_IND_IRN_NGR.xlsx"))
static_data$df_avg_driverprev      <- read_excel(dp("avg_driverprev.xlsx"))
static_data$df_road_mort_cause     <- read_excel(dp("road_cause.xlsx"))
static_data$df_road_occ_risk       <- read_excel(dp("road_occ_risk.xlsx"))
static_data$df_inj_ratio           <- read_excel(dp("inj_ratio.xlsx"))

# -------------------- Education Data --------------------
static_data$df_enr          <- read_csv(dp("enroll_rates.csv"), show_col_types = FALSE)
static_data$df_educ         <- read_csv(dp("edu_return.csv"), show_col_types = FALSE)
static_data$df_edu_return_sd <- read_excel(dp("edu_return_sd.xlsx"))  # For PSA variation
static_data$df_prim_sec_inc <- read_excel(dp("disc_prim_sec_rates.xlsx"))
static_data$df_envsev_5_19  <- read_excel(dp("env_edu_5_19.xlsx"))
static_data$df_envsev_0_4   <- read_excel(dp("env_edu_0_4.xlsx"))

# -------------------- eCSC/eREC Data --------------------
static_data$df_eREC_full      <- read_excel(dp("eREC_table_updated.xlsx"))
static_data$eCSC_region_QG    <- read_xlsx(dp("eCSC_quality_gap_26.xlsx"))

# -------------------- Vision Atlas Data --------------------
static_data$df_ophth <- read_excel(dp("32_Ophthalmologists.xlsx"))
static_data$df_opto  <- read_excel(dp("33_Optometrists.xlsx"))
static_data$df_CSR   <- read_excel(dp("47_surgical_rate.xlsx"))

# -------------------- Life Expectancy Data --------------------
static_data$df_life_exp_60 <- read_xlsx(dp("life_exp_60.xlsx"))

# -------------------- Costing Data --------------------
static_data$df_UC_raw         <- read_excel(dp("master_UC.xlsx"))
static_data$df_opto_training  <- read_excel(dp("opto_training_cost.xlsx"))
static_data$df_ophth_edu_cost <- read_excel(dp("ophth_edu_cost.xlsx"))

# -------------------- WHO-CHOICE Data for Unit Cost PSA --------------------
static_data$df_WHOC_nobed    <- read_csv(dp("WHOC_health_centre_nobed.csv"), show_col_types = FALSE)
static_data$df_WHOC_withbed  <- read_csv(dp("WHOC_health_centre_withbed.csv"), show_col_types = FALSE)
static_data$df_WHOC_tertiary <- read_csv(dp("WHOC_tertiary.csv"), show_col_types = FALSE)

# =============================================================================
#                    SECTION 2: PARAMETER SAMPLING FUNCTIONS
# =============================================================================

# Calculate EYOS from ITT
calculate_EYOS <- function(ITT, compliance_rate = 0.50, RE_compliers = 1.66,
                           RE_non_compliers = 1.40, BAU_learning_gain = 0.44) {
  ATT_compliers <- ITT / compliance_rate
  ATT_non_compliers <- ATT_compliers * (RE_non_compliers / RE_compliers)
  share_compliers <- compliance_rate
  share_non_compliers <- 1 - compliance_rate
  ATT <- share_compliers * ATT_compliers + share_non_compliers * ATT_non_compliers
  EYOS <- ATT / BAU_learning_gain
  return(EYOS)
}

# Draw country-specific education returns from lognormal distributions
draw_country_edu_returns <- function(df_edu_return_sd, seed_offset) {
  set.seed(seed_offset)

 df_edu_return_sd %>%
    mutate(
      # Calculate lognormal parameters from mean and SD
      cv = edu_sd / edu_return,
      sdlog = sqrt(log(1 + cv^2)),
      meanlog = log(edu_return) - 0.5 * sdlog^2,
      # Draw from lognormal distribution (one draw per country)
      edu_return_psa = rlnorm(n(), meanlog = meanlog, sdlog = sdlog)
    ) %>%
    dplyr::select(country, country_code, edu_return = edu_return_psa)
}

# Generate correlated unit cost draws for all countries
draw_correlated_unit_costs <- function(df_UC_raw, df_WHOC_nobed, df_WHOC_withbed,
                                        df_WHOC_tertiary, OH_costs, seed, rho = 0.8) {
  set.seed(seed)

  # Define service to WHO-CHOICE facility mapping
  service_to_facility <- tibble::tribble(
    ~service,                  ~facility_type,
    "community_screening",     "nobed",
    "community_exam",          "nobed",
    "community_RM_glasses",    "nobed",
    "community_CM_glasses",    "nobed",
    "community_cat_surg",      "nobed",
    "school_screening",        "nobed",
    "school_exam",             "nobed",
    "school_CM_glasses",       "nobed",
    "prim_fac_exam",           "withbed",
    "prim_fac_RM_glasses",     "withbed",
    "prim_fac_CM_glasses",     "withbed",
    "sectert_exam",            "tertiary",
    "sectert_fac_RM_glasses",  "tertiary",
    "sectert_fac_CM_glasses",  "tertiary",
    "sectert_fac_cat_surg",    "tertiary"
  )

  # Calculate CV for each WHO-CHOICE facility type by country
  # CV = sd / mean
  cv_nobed <- df_WHOC_nobed %>%
    mutate(cv_nobed = sd / mean) %>%
    dplyr::select(country, cv_nobed)

  cv_withbed <- df_WHOC_withbed %>%
    mutate(cv_withbed = sd / mean) %>%
    dplyr::select(country, cv_withbed)

  cv_tertiary <- df_WHOC_tertiary %>%
    mutate(cv_tertiary = sd / mean) %>%
    dplyr::select(country, cv_tertiary)

  # Apply overhead to base unit costs
  df_UC <- df_UC_raw %>%
    mutate(total_UC = total_UC_NO * (1 + OH_costs))

  # Get unique countries
  countries <- unique(df_UC$country)
  n_services <- 15

  # Create correlation matrix (all pairwise correlations = rho)
  cor_matrix <- matrix(rho, nrow = n_services, ncol = n_services)
  diag(cor_matrix) <- 1

  # Cholesky decomposition for generating correlated normals
  L <- chol(cor_matrix)

  # Process each country
  sampled_costs_list <- lapply(countries, function(cntry) {

    # Get base costs for this country
    country_costs <- df_UC %>%
      filter(country == cntry) %>%
      left_join(service_to_facility, by = "service")

    if (nrow(country_costs) == 0) return(NULL)

    # Get CVs for this country from WHO-CHOICE
    # Use country name matching (with fallback to regional average)
    cv_nb <- cv_nobed %>% filter(country == cntry) %>% pull(cv_nobed)
    cv_wb <- cv_withbed %>% filter(country == cntry) %>% pull(cv_withbed)
    cv_te <- cv_tertiary %>% filter(country == cntry) %>% pull(cv_tertiary)

    # Fallback to global average if country not found
    if (length(cv_nb) == 0 || is.na(cv_nb)) cv_nb <- mean(df_WHOC_nobed$sd / df_WHOC_nobed$mean, na.rm = TRUE)
    if (length(cv_wb) == 0 || is.na(cv_wb)) cv_wb <- mean(df_WHOC_withbed$sd / df_WHOC_withbed$mean, na.rm = TRUE)
    if (length(cv_te) == 0 || is.na(cv_te)) cv_te <- mean(df_WHOC_tertiary$sd / df_WHOC_tertiary$mean, na.rm = TRUE)

    # Assign CV to each service based on facility type
    country_costs <- country_costs %>%
      mutate(
        cv = case_when(
          facility_type == "nobed" ~ cv_nb,
          facility_type == "withbed" ~ cv_wb,
          facility_type == "tertiary" ~ cv_te,
          TRUE ~ 0.5  # Default fallback
        )
      )
    country_costs <- country_costs %>%
      mutate(
        sdlog = sqrt(log(1 + cv^2)),
        meanlog = log(total_UC) - 0.5 * sdlog^2
      )

    # Generate correlated standard normals
    n_actual <- nrow(country_costs)

    # Handle case where country might have fewer than 15 services
    if (n_actual < n_services) {
      L_subset <- chol(cor_matrix[1:n_actual, 1:n_actual])
      z_indep <- rnorm(n_actual)
      z_corr <- as.vector(t(L_subset) %*% z_indep)
    } else {
      z_indep <- rnorm(n_services)
      z_corr <- as.vector(t(L) %*% z_indep)
    }

    # Transform to correlated lognormal: X = exp(meanlog + sdlog * z)
    country_costs <- country_costs %>%
      mutate(
        z_corr = z_corr[1:n()],
        sampled_UC = exp(meanlog + sdlog * z_corr)
      )

    # Return sampled costs
    country_costs %>%
      dplyr::select(country, country_code, service, sampled_UC)
  })

  # Combine all countries
  df_sampled <- bind_rows(sampled_costs_list)

  # Pivot to wide format (matching df_wide_UC structure)
  df_wide_UC_sampled <- df_sampled %>%
    pivot_wider(
      id_cols = c(country, country_code),
      names_from = service,
      values_from = sampled_UC,
      names_prefix = "total_UC_"
    )

  return(df_wide_UC_sampled)
}

generate_psa_draws <- function(n = 1000, seed = 12345) {

  set.seed(seed)

  # ========================== UNIT COST SAMPLING ==============================

  unit_cost_seed <- sample.int(1e6, n)

  # ========================== COSTING PARAMETERS =============================

  OH_costs           <- runif(n, min = 0.1,  max = 0.5)
  CHW_cost_anchor    <- runif(n, min = 100,  max = 150)
  counsel_total_cost <- runif(n, min = 2300, max = 3300)
  pat_travel_cost    <- runif(n, min = 3.1,  max = 6.1)
  disc_mult          <- runif(n, min = 0.5,  max = 2.0)
  working_days       <- runif(n, min = 220,  max = 260)

  # ========================== BENEFIT PARAMETERS =============================

  # Employment increase: uniform [0.195, 0.435]
  emp_inc <- runif(n, min = 0.195, max = 0.435)

  # Productivity increase: beta(5.525, 49.725) - mean ~0.1
  prod_inc <- rbeta(n, shape1 = 5.525, shape2 = 49.725)

  # MSVI caregiver increase: uniform [0.025, 0.075]
  msviCG_inc <- runif(n, min = 0.025, max = 0.075)

  # Blind caregiver increase: twice the MSVI draw
  blindCG_inc <- 2 * msviCG_inc

  # Learning impact ITT: normal(0.106, 0.030)
  LL_impact_ITT <- rnorm(n, mean = 0.106, sd = 0.030)
  LL_impact_ITT <- pmax(LL_impact_ITT, 0.01)  # Ensure positive

  # Education return: Country-specific variation handled separately
  edu_return_seed_offset <- sample.int(1e6, n)

  # Depression prevalence: beta(35.9, 107.8) - mean ~0.25
  dep_prev <- rbeta(n, shape1 = 35.9, shape2 = 107.8)

  # Depression reduction: beta(5.2, 20.8) - mean ~0.2
  dep_red <- rbeta(n, shape1 = 5.2, shape2 = 20.8)

  # RR for drivers with VI: lognormal(log(1.46), 0.101)
  RR_drivers <- rlnorm(n, meanlog = log(1.46), sdlog = 0.101)

  # Commercial driver prevalence: beta(0.82, 5.40) - mean ~0.13
  comm_driv_prev <- rbeta(n, shape1 = 0.82, shape2 = 5.40)

  # Fall mortality RRs: lognormal distributions
  obs_rr1 <- rlnorm(n, meanlog = log(1.29), sdlog = 0.04)  # Mild
  obs_rr2 <- rlnorm(n, meanlog = log(1.43), sdlog = 0.08)  # Moderate
  obs_rr3 <- rlnorm(n, meanlog = log(1.89), sdlog = 0.14)  # Severe

  # GUARD RAIL 1: Ensure obs_rr1 < obs_rr2 < obs_rr3 (severity ordering)
  # Sort each triplet to enforce mild < moderate < severe
  for (i in 1:n) {
    sorted_rr <- sort(c(obs_rr1[i], obs_rr2[i], obs_rr3[i]))
    obs_rr1[i] <- sorted_rr[1]
    obs_rr2[i] <- sorted_rr[2]
    obs_rr3[i] <- sorted_rr[3]
  }

  # ========================== DELIVERY PARAMETERS ============================

  CHW_cap            <- runif(n, min = 5000,  max = 6000)
  glasses_replace    <- runif(n, min = 2,     max = 4)
  P1_ceiling         <- runif(n, min = 3500,  max = 4500)
  P2_ceiling         <- runif(n, min = 4300,  max = 5300)
  opto_increase_rate <- runif(n, min = 0.075, max = 0.125)
  ophth_growth       <- 0.5 * opto_increase_rate  # Half the optometrist draw
  chw_per_pop40      <- runif(n, min = 7500,  max = 12500)

  # GUARD RAIL 2: Ensure P1_ceiling < P2_ceiling (priority ordering)
  # If P2 <= P1, set P2 to P1 + 100 (minimum gap)
  P2_ceiling <- pmax(P2_ceiling, P1_ceiling + 100)

  # ==================== PLATFORM PARAMETERS: CHW_ref =========================

  # Referral success parameters
  ref_success_CHW_ref_P1_Cat <- runif(n, min = 0.40, max = 0.80)
  ref_success_CHW_ref_child_P1_RE <- runif(n, min = 0.15, max = 0.45)
  ref_success_CHW_ref_adult_P1_RE <- runif(n, min = 0.60, max = 1.00)
  ref_success_CHW_ref_child_P1_NVL <- runif(n, min = 0.15, max = 0.45)

  # Uptake parameters - CHW_ref
  uptake_CHW_ref_child_RE_NVL <- runif(n, min = 0.25, max = 0.55)
  uptake_CHW_ref_child_P1_Cat <- runif(n, min = 0.15, max = 0.45)
  uptake_CHW_ref_child_P2_Cat <- runif(n, min = 0.35, max = 0.65)
  uptake_CHW_ref_adult_P1_RE <- runif(n, min = 0.20, max = 0.40)
  uptake_CHW_ref_adult_P2_RE <- runif(n, min = 0.50, max = 0.80)
  uptake_CHW_ref_adult_P1_NVL <- runif(n, min = 0.15, max = 0.35)
  uptake_CHW_ref_adult_P2_NVL <- runif(n, min = 0.50, max = 0.80)
  uptake_CHW_ref_adult_P1_Cat <- runif(n, min = 0.15, max = 0.45)
  uptake_CHW_ref_adult_P2_Cat <- runif(n, min = 0.35, max = 0.65)

  # Quality factors - CHW_ref
  quality_factor_CHW_ref_RE_NVL <- rbeta(n, shape1 = 81, shape2 = 9)
  quality_factor_CHW_ref_Cat <- runif(n, min = 0.70, max = 0.90)

  # ==================== PLATFORM PARAMETERS: CHW_NR ==========================

  # Referral success - CHW_NR
  ref_success_CHW_NR_child <- runif(n, min = 0.15, max = 0.45)
  ref_success_CHW_NR_adult_RE_Cat <- runif(n, min = 0.15, max = 0.45)
  # ref_success_CHW_NR_adult_NVL = 1.0 (fixed)

  # Uptake - CHW_NR
  uptake_CHW_NR_child_RE_NVL <- runif(n, min = 0.25, max = 0.55)
  uptake_CHW_NR_child_Cat <- runif(n, min = 0.40, max = 0.80)
  uptake_CHW_NR_adult_RE <- runif(n, min = 0.60, max = 1.00)
  uptake_CHW_NR_adult_P1_NVL <- runif(n, min = 0.15, max = 0.35)
  uptake_CHW_NR_adult_P2_NVL <- runif(n, min = 0.50, max = 0.80)
  uptake_CHW_NR_adult_Cat <- runif(n, min = 0.40, max = 0.80)

  # Quality factors - CHW_NR (same as CHW_ref)
  quality_factor_CHW_NR_RE_NVL <- rbeta(n, shape1 = 81, shape2 = 9)
  quality_factor_CHW_NR_Cat <- runif(n, min = 0.70, max = 0.90)

  # ==================== PLATFORM PARAMETERS: VC ==============================

  # Uptake - VC
  uptake_VC_child_RE_NVL <- runif(n, min = 0.25, max = 0.55)
  uptake_VC_child_Cat <- runif(n, min = 0.35, max = 0.65)
  uptake_VC_adult_RE_NVL <- runif(n, min = 0.50, max = 0.80)
  uptake_VC_adult_Cat <- runif(n, min = 0.35, max = 0.65)

  # Quality factors - VC (same distributions)
  quality_factor_VC_RE_NVL <- rbeta(n, shape1 = 81, shape2 = 9)
  quality_factor_VC_Cat <- runif(n, min = 0.70, max = 0.90)

  # GUARD RAIL 3: Ensure all quality factors are bounded [0, 1]
  # Beta distributions are naturally bounded, but add explicit clipping for safety
  quality_factor_CHW_ref_RE_NVL <- pmin(pmax(quality_factor_CHW_ref_RE_NVL, 0), 1)
  quality_factor_CHW_ref_Cat    <- pmin(pmax(quality_factor_CHW_ref_Cat, 0), 1)
  quality_factor_CHW_NR_RE_NVL  <- pmin(pmax(quality_factor_CHW_NR_RE_NVL, 0), 1)
  quality_factor_CHW_NR_Cat     <- pmin(pmax(quality_factor_CHW_NR_Cat, 0), 1)
  quality_factor_VC_RE_NVL      <- pmin(pmax(quality_factor_VC_RE_NVL, 0), 1)
  quality_factor_VC_Cat         <- pmin(pmax(quality_factor_VC_Cat, 0), 1)

  # ========================== COMBINE INTO DATAFRAME =========================

  draws <- data.frame(
    iteration = 1:n,

    # Unit cost seed for correlated lognormal sampling
    unit_cost_seed = unit_cost_seed,

    # Costing parameters
    OH_costs           = OH_costs,
    CHW_cost_anchor    = CHW_cost_anchor,
    counsel_total_cost = counsel_total_cost,
    pat_travel_cost    = pat_travel_cost,
    disc_mult          = disc_mult,
    working_days       = working_days,

    # Benefit parameters
    emp_inc                = emp_inc,
    prod_inc               = prod_inc,
    msviCG_inc             = msviCG_inc,
    blindCG_inc            = blindCG_inc,
    LL_impact_ITT          = LL_impact_ITT,
    edu_return_seed_offset = edu_return_seed_offset,                            # For country-specific edu_return
    dep_prev               = dep_prev,
    dep_red                = dep_red,
    RR_drivers             = RR_drivers,
    comm_driv_prev         = comm_driv_prev,
    obs_rr1                = obs_rr1,
    obs_rr2                = obs_rr2,
    obs_rr3                = obs_rr3,

    # Delivery parameters
    CHW_cap            = CHW_cap,
    glasses_replace    = glasses_replace,
    P1_ceiling         = P1_ceiling,
    P2_ceiling         = P2_ceiling,
    opto_increase_rate = opto_increase_rate,
    ophth_growth       = ophth_growth,
    chw_per_pop40      = chw_per_pop40,

    # CHW_ref platform parameters
    ref_success_CHW_ref_P1_Cat       = ref_success_CHW_ref_P1_Cat,
    ref_success_CHW_ref_child_P1_RE  = ref_success_CHW_ref_child_P1_RE,
    ref_success_CHW_ref_adult_P1_RE  = ref_success_CHW_ref_adult_P1_RE,
    ref_success_CHW_ref_child_P1_NVL = ref_success_CHW_ref_child_P1_NVL,
    uptake_CHW_ref_child_RE_NVL      = uptake_CHW_ref_child_RE_NVL,
    uptake_CHW_ref_child_P1_Cat      = uptake_CHW_ref_child_P1_Cat,
    uptake_CHW_ref_child_P2_Cat      = uptake_CHW_ref_child_P2_Cat,
    uptake_CHW_ref_adult_P1_RE       = uptake_CHW_ref_adult_P1_RE,
    uptake_CHW_ref_adult_P2_RE       = uptake_CHW_ref_adult_P2_RE,
    uptake_CHW_ref_adult_P1_NVL      = uptake_CHW_ref_adult_P1_NVL,
    uptake_CHW_ref_adult_P2_NVL      = uptake_CHW_ref_adult_P2_NVL,
    uptake_CHW_ref_adult_P1_Cat      = uptake_CHW_ref_adult_P1_Cat,
    uptake_CHW_ref_adult_P2_Cat      = uptake_CHW_ref_adult_P2_Cat,
    quality_factor_CHW_ref_RE_NVL    = quality_factor_CHW_ref_RE_NVL,
    quality_factor_CHW_ref_Cat       = quality_factor_CHW_ref_Cat,

    # CHW_NR platform parameters
    ref_success_CHW_NR_child        = ref_success_CHW_NR_child,
    ref_success_CHW_NR_adult_RE_Cat = ref_success_CHW_NR_adult_RE_Cat,
    uptake_CHW_NR_child_RE_NVL      = uptake_CHW_NR_child_RE_NVL,
    uptake_CHW_NR_child_Cat         = uptake_CHW_NR_child_Cat,
    uptake_CHW_NR_adult_RE          = uptake_CHW_NR_adult_RE,
    uptake_CHW_NR_adult_P1_NVL      = uptake_CHW_NR_adult_P1_NVL,
    uptake_CHW_NR_adult_P2_NVL      = uptake_CHW_NR_adult_P2_NVL,
    uptake_CHW_NR_adult_Cat         = uptake_CHW_NR_adult_Cat,
    quality_factor_CHW_NR_RE_NVL    = quality_factor_CHW_NR_RE_NVL,
    quality_factor_CHW_NR_Cat       = quality_factor_CHW_NR_Cat,

    # VC platform parameters
    uptake_VC_child_RE_NVL   = uptake_VC_child_RE_NVL,
    uptake_VC_child_Cat      = uptake_VC_child_Cat,
    uptake_VC_adult_RE_NVL   = uptake_VC_adult_RE_NVL,
    uptake_VC_adult_Cat      = uptake_VC_adult_Cat,
    quality_factor_VC_RE_NVL = quality_factor_VC_RE_NVL,
    quality_factor_VC_Cat    = quality_factor_VC_Cat
  )

  # ========================== VALIDATE GUARD RAILS ============================

  # Check 1: obs_rr1 < obs_rr2 < obs_rr3
  rr_violations <- sum(draws$obs_rr1 >= draws$obs_rr2 | draws$obs_rr2 >= draws$obs_rr3)
  if (rr_violations > 0) {
    warning(sprintf("  WARNING: %d iterations violate obs_rr ordering!", rr_violations))
  }

  # Check 2: P1_ceiling < P2_ceiling
  ceiling_violations <- sum(draws$P1_ceiling >= draws$P2_ceiling)
  if (ceiling_violations > 0) {
    warning(sprintf("  WARNING: %d iterations violate P1 < P2 ceiling!", ceiling_violations))
  }

  # Check 3: All quality factors in [0, 1]
  qf_cols <- c("quality_factor_CHW_ref_RE_NVL", "quality_factor_CHW_ref_Cat",
               "quality_factor_CHW_NR_RE_NVL", "quality_factor_CHW_NR_Cat",
               "quality_factor_VC_RE_NVL", "quality_factor_VC_Cat")
  qf_violations <- 0
  for (col in qf_cols) {
    qf_violations <- qf_violations + sum(draws[[col]] < 0 | draws[[col]] > 1)
  }
  if (qf_violations > 0) {
    warning(sprintf("  WARNING: %d quality factor values outside [0,1]!", qf_violations))
  }

  return(draws)
}


# =============================================================================
#                    SECTION 3: PARAMS OBJECT CREATION
# =============================================================================

# Create comprehensive params object for PSA iteration
create_psa_params <- function(draw) {

  # ========================== PLATFORM: CHW_ref ==============================

  params_platform_CHW_ref <- tidyr::crossing(
    type_2         = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
    condition      = c("Refractive disorders", "Near vision loss", "Cataract"),
    priority_group = c("priority_1", "priority_2")
  ) %>%
    mutate(
      rel_yield = 1.0,

      # Referral success - varied by draw
      ref_success = dplyr::case_when(
        # Priority 2: all fixed at 1.0
        priority_group == "priority_2" ~ 1.0,

        # Priority 1 Cataract (all ages)
        priority_group == "priority_1" & condition == "Cataract" ~ draw$ref_success_CHW_ref_P1_Cat,

        # Priority 1 RE - children
        type_2 == "5 to 14" & priority_group == "priority_1" &
          condition == "Refractive disorders" ~ draw$ref_success_CHW_ref_child_P1_RE,

        # Priority 1 RE - adults
        type_2 != "5 to 14" & priority_group == "priority_1" &
          condition == "Refractive disorders" ~ draw$ref_success_CHW_ref_adult_P1_RE,

        # Priority 1 NVL - children
        type_2 == "5 to 14" & priority_group == "priority_1" &
          condition == "Near vision loss" ~ draw$ref_success_CHW_ref_child_P1_NVL,

        # Priority 1 NVL - adults (fixed at 1.0)
        type_2 != "5 to 14" & priority_group == "priority_1" &
          condition == "Near vision loss" ~ 1.0,

        TRUE ~ NA_real_
      ),

      # Uptake - varied by draw
      uptake = dplyr::case_when(
        # Children RE/NVL (both priorities)
        type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$uptake_CHW_ref_child_RE_NVL,

        # Children Cataract P1
        type_2 == "5 to 14" & priority_group == "priority_1" & condition == "Cataract" ~
          draw$uptake_CHW_ref_child_P1_Cat,

        # Children Cataract P2
        type_2 == "5 to 14" & priority_group == "priority_2" & condition == "Cataract" ~
          draw$uptake_CHW_ref_child_P2_Cat,

        # Adults RE P1
        type_2 != "5 to 14" & priority_group == "priority_1" &
          condition == "Refractive disorders" ~ draw$uptake_CHW_ref_adult_P1_RE,

        # Adults RE P2
        type_2 != "5 to 14" & priority_group == "priority_2" &
          condition == "Refractive disorders" ~ draw$uptake_CHW_ref_adult_P2_RE,

        # Adults NVL P1
        type_2 != "5 to 14" & priority_group == "priority_1" &
          condition == "Near vision loss" ~ draw$uptake_CHW_ref_adult_P1_NVL,

        # Adults NVL P2
        type_2 != "5 to 14" & priority_group == "priority_2" &
          condition == "Near vision loss" ~ draw$uptake_CHW_ref_adult_P2_NVL,

        # Adults Cataract P1
        type_2 != "5 to 14" & priority_group == "priority_1" &
          condition == "Cataract" ~ draw$uptake_CHW_ref_adult_P1_Cat,

        # Adults Cataract P2
        type_2 != "5 to 14" & priority_group == "priority_2" &
          condition == "Cataract" ~ draw$uptake_CHW_ref_adult_P2_Cat,

        TRUE ~ NA_real_
      ),

      # Quality factor - varied by draw
      quality_factor = dplyr::case_when(
        condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$quality_factor_CHW_ref_RE_NVL,
        condition == "Cataract" ~ draw$quality_factor_CHW_ref_Cat,
        TRUE ~ NA_real_
      )
    )

  # ========================== PLATFORM: CHW_NR ===============================

  params_platform_CHW_NR <- tidyr::crossing(
    type_2    = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
    condition = c("Refractive disorders", "Near vision loss", "Cataract")
  ) %>%
    mutate(
      rel_yield = 1.0,

      # Referral success
      ref_success = dplyr::case_when(
        # Children (all conditions)
        type_2 == "5 to 14" ~ draw$ref_success_CHW_NR_child,

        # Adults NVL (fixed at 1.0)
        type_2 != "5 to 14" & condition == "Near vision loss" ~ 1.0,

        # Adults RE/Cataract
        type_2 != "5 to 14" & condition != "Near vision loss" ~
          draw$ref_success_CHW_NR_adult_RE_Cat,

        TRUE ~ NA_real_
      ),

      # Uptake
      uptake = dplyr::case_when(
        # Children RE/NVL
        type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$uptake_CHW_NR_child_RE_NVL,

        # Children Cataract
        type_2 == "5 to 14" & condition == "Cataract" ~ draw$uptake_CHW_NR_child_Cat,

        # Adults RE
        type_2 != "5 to 14" & condition == "Refractive disorders" ~ draw$uptake_CHW_NR_adult_RE,

        # Adults Cataract
        type_2 != "5 to 14" & condition == "Cataract" ~ draw$uptake_CHW_NR_adult_Cat,

        # Adults NVL: priority-specific, NOT held in this table. The two draws
        # are passed to the model through params$CHW_NR_NVL_uptake (below),
        # which the model applies at join time; kept NA here deliberately.
        type_2 != "5 to 14" & condition == "Near vision loss" ~ NA_real_,

        TRUE ~ NA_real_
      ),

      # Quality factor
      quality_factor = dplyr::case_when(
        condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$quality_factor_CHW_NR_RE_NVL,
        condition == "Cataract" ~ draw$quality_factor_CHW_NR_Cat,
        TRUE ~ NA_real_
      )
    )

  # ========================== PLATFORM: VC ===================================

  params_platform_VC <- tidyr::crossing(
    type_2    = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
    condition = c("Refractive disorders", "Near vision loss", "Cataract")
  ) %>%
    mutate(
      rel_yield   = 1.0,
      ref_success = 1.0,  # All fixed at 1.0 for VC

      # Uptake
      uptake = dplyr::case_when(
        # Children RE/NVL
        type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$uptake_VC_child_RE_NVL,

        # Children Cataract
        type_2 == "5 to 14" & condition == "Cataract" ~ draw$uptake_VC_child_Cat,

        # Adults RE/NVL
        type_2 != "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$uptake_VC_adult_RE_NVL,

        # Adults Cataract
        type_2 != "5 to 14" & condition == "Cataract" ~ draw$uptake_VC_adult_Cat,

        TRUE ~ NA_real_
      ),

      # Quality factor
      quality_factor = dplyr::case_when(
        condition %in% c("Refractive disorders", "Near vision loss") ~
          draw$quality_factor_VC_RE_NVL,
        condition == "Cataract" ~ draw$quality_factor_VC_Cat,
        TRUE ~ NA_real_
      )
    )

  # ========================== CREATE PARAMS OBJECT ===========================

  params <- list(
    global = list(
      base_year = 2025,
      end_year  = 2030
    ),

    switches = list(
      apply_telehealth_uplift   = TRUE,
      include_postop_refraction = TRUE
    ),

    costing = list(
      # Inflation factors
      USD_25_GDP = 128.059,
      USD_07_GDP = 85.576,
      USD_12_GDP = 92.525,
      USD_14_GDP = 95.788,
      USD_17_GDP = 99.390,
      USD_20_GDP = 104.999,
      USD_23_GDP = 121.251,

      # Varied costing parameters
      OH_costs     = draw$OH_costs,

      # Additional costing anchors
      counsel_total_cost_IND = draw$counsel_total_cost,
      counsel_prod_LIC       = 4000,
      counsel_prod_nonLIC    = 4800,
      pat_travel_cost_IND    = draw$pat_travel_cost,
      CHW_cost_anchor        = draw$CHW_cost_anchor,

      # Surgical quality
      biom_equip            = 1.93,
      biom_consum           = 0.03,
      postop_success_target = 0.80
    ),

    delivery = list(
      CHW_cap                     = draw$CHW_cap,
      glasses_replace             = draw$glasses_replace,
      working_days                = draw$working_days,
      P1_ceiling                  = draw$P1_ceiling,
      P2_ceiling                  = draw$P2_ceiling,
      opto_prop                   = 4,
      opto_split                  = 0.5,
      ophth_growth                = draw$ophth_growth,
      ppd_min                     = 0,
      ppd_max                     = 20,
      opto_increase_rate          = draw$opto_increase_rate,
      opto_increase_split_refract = 0.50,
      chw_per_pop40               = draw$chw_per_pop40,
      chw_ramp_years              = 5
    ),

    benefits = list(
      disc_mult   = draw$disc_mult,
      emp_inc     = draw$emp_inc,
      prod_inc    = draw$prod_inc,
      msviCG_inc  = draw$msviCG_inc,
      blindCG_inc = draw$blindCG_inc,
      RE_glasses  = 3.000,
      NVL_glasses = 3.000,
      dep_prev    = draw$dep_prev,
      dep_red     = draw$dep_red,

      # Learning parameters
      LL_impact_ITT        = draw$LL_impact_ITT,
      LL_compliance_rate   = 0.50,
      LL_RE_compliers      = 1.66,
      LL_RE_non_compliers  = 1.40,
      LL_BAU_learning_gain = 0.44,

      # Education return: seed offset for country-specific draws
      # Actual edu_return values are drawn in run_single_iteration
      edu_return_seed_offset = draw$edu_return_seed_offset,

      # Traffic/longevity parameters
      RR_drivers     = draw$RR_drivers,
      comm_driv_prev = draw$comm_driv_prev,
      obs_rr1        = draw$obs_rr1,
      obs_rr2        = draw$obs_rr2,
      obs_rr3        = draw$obs_rr3
    ),

    # Unit cost sampling seed (for correlated lognormal draws)
    unit_cost_seed = draw$unit_cost_seed,

    time_shares = list(
      type2_base = tibble::tibble(
        type_2   = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
        screen_time_CHW_total = c(0.30, 0.20, 0.25, 0.25),
        footfall_VC_total     = c(0.05, 0.10, 0.70, 0.15)
      ),
      type2 = tibble::tibble(
        type_2 = c("5 to 14", "15 to 39", "40 to 64", "65 plus"),
        t2_time_CHW    = c(0.30, 0.20, 0.25, 0.25),
        t2_footfall_VC = c(0.05, 0.10, 0.70, 0.15)
      ),
      type3 = tibble::tibble(
        type_3 = c("School children", "All else", "40 plus"),
        t3_time_CHW    = c(0.30, 0.20, 0.50),
        t3_footfall_VC = c(0.05, 0.10, 0.85)
      )
    ),

    platform = list(
      CHW_ref = params_platform_CHW_ref,
      VC      = params_platform_VC,
      CHW_NR  = params_platform_CHW_NR
    ),

    # Adult NVL uptake, CHW without refractionist: the single authoritative
    # source read by the model at join time (P1 = low-income; P2 = other)
    CHW_NR_NVL_uptake = list(
      adult_P1 = draw$uptake_CHW_NR_adult_P1_NVL,
      adult_P2 = draw$uptake_CHW_NR_adult_P2_NVL
    )
  )

  # Add derived inflation factors
  params$costing$USD_07_factor <- params$costing$USD_25_GDP / params$costing$USD_07_GDP
  params$costing$USD_12_factor <- params$costing$USD_25_GDP / params$costing$USD_12_GDP
  params$costing$USD_14_factor <- params$costing$USD_25_GDP / params$costing$USD_14_GDP
  params$costing$USD_17_factor <- params$costing$USD_25_GDP / params$costing$USD_17_GDP
  params$costing$USD_20_factor <- params$costing$USD_25_GDP / params$costing$USD_20_GDP
  params$costing$USD_23_factor <- params$costing$USD_25_GDP / params$costing$USD_23_GDP

  # Add derived EYOS
  params$benefits$LL_impact_EYOS <- calculate_EYOS(
    ITT               = params$benefits$LL_impact_ITT,
    compliance_rate   = params$benefits$LL_compliance_rate,
    RE_compliers      = params$benefits$LL_RE_compliers,
    RE_non_compliers  = params$benefits$LL_RE_non_compliers,
    BAU_learning_gain = params$benefits$LL_BAU_learning_gain
  )

  return(params)
}

# =============================================================================
#                    SECTION 4: TRUE FULL RE-RUN FUNCTION
# =============================================================================

# Run a single PSA iteration with full model re-run
run_single_iteration <- function(draw, iteration = 1, static_data) {

  # Create fresh environment for this iteration
  iter_env <- new.env(parent = globalenv())

  # Inject pre-loaded static data into the environment
  for (name in names(static_data)) {
    assign(name, static_data[[name]], envir = iter_env)
  }

  # Create params object with all varied values
  iter_env$params <- create_psa_params(draw)
  iter_env$calculate_EYOS <- calculate_EYOS

  # Draw country-specific education returns from lognormal distributions
  iter_env$df_educ <- draw_country_edu_returns(
    static_data$df_edu_return_sd,
    draw$edu_return_seed_offset
  )

  # Draw correlated unit costs using WHO-CHOICE CV for each country
  iter_env$df_wide_UC_sampled <- draw_correlated_unit_costs(
    df_UC_raw        = static_data$df_UC_raw,
    df_WHOC_nobed    = static_data$df_WHOC_nobed,
    df_WHOC_withbed  = static_data$df_WHOC_withbed,
    df_WHOC_tertiary = static_data$df_WHOC_tertiary,
    OH_costs         = draw$OH_costs,
    seed             = draw$unit_cost_seed,
    rho              = 0.8
  )

  # Flag to tell the model to skip file loading and use sampled unit costs
  iter_env$PSA_SKIP_DATA_LOADING <- TRUE
  iter_env$PSA_USE_SAMPLED_UC <- TRUE

  # Source the model in the iteration environment
  suppressMessages(suppressWarnings({
    source("IC_Model_final_CO.R", local = iter_env)
  }))

  # Extract results - COMPREHENSIVE YEAR-BY-YEAR
  results <- list(
    iteration = iteration,

    # ==================== COSTS ====================
    # Total and by intervention (totals)
    total_cost = sum(iter_env$df_CD_full$total_cost_fin, na.rm = TRUE),
    int_1 = sum(iter_env$df_CD_full$int_1_fin,           na.rm = TRUE),
    int_2 = sum(iter_env$df_CD_full$int_2,               na.rm = TRUE),
    int_3 = sum(iter_env$df_CD_full$int_3_fin,           na.rm = TRUE),
    int_4 = sum(iter_env$df_CD_full$int_4_fin,           na.rm = TRUE),
    int_5 = sum(iter_env$df_CD_full$int_5,               na.rm = TRUE),
    int_6 = sum(iter_env$df_CD_full$int_6,               na.rm = TRUE),

    # ==================== INTERVENTION COSTS BY YEAR (2026-2030) ====================
    # Intervention 1: CHW-led screening
    int_1_26 = sum(iter_env$df_CD_full$int_1_26, na.rm = TRUE),
    int_1_27 = sum(iter_env$df_CD_full$int_1_27, na.rm = TRUE),
    int_1_28 = sum(iter_env$df_CD_full$int_1_28, na.rm = TRUE),
    int_1_29 = sum(iter_env$df_CD_full$int_1_29, na.rm = TRUE),
    int_1_30 = sum(iter_env$df_CD_full$int_1_30, na.rm = TRUE),
    # Intervention 2: Near vision glasses
    int_2_26 = sum(iter_env$df_CD_full$int_2_26, na.rm = TRUE),
    int_2_27 = sum(iter_env$df_CD_full$int_2_27, na.rm = TRUE),
    int_2_28 = sum(iter_env$df_CD_full$int_2_28, na.rm = TRUE),
    int_2_29 = sum(iter_env$df_CD_full$int_2_29, na.rm = TRUE),
    int_2_30 = sum(iter_env$df_CD_full$int_2_30, na.rm = TRUE),
    # Intervention 3: Refraction/optometrist
    int_3_26 = sum(iter_env$df_CD_full$int_3_26, na.rm = TRUE),
    int_3_27 = sum(iter_env$df_CD_full$int_3_27, na.rm = TRUE),
    int_3_28 = sum(iter_env$df_CD_full$int_3_28, na.rm = TRUE),
    int_3_29 = sum(iter_env$df_CD_full$int_3_29, na.rm = TRUE),
    int_3_30 = sum(iter_env$df_CD_full$int_3_30, na.rm = TRUE),
    # Intervention 4: Surgical capacity
    int_4_26 = sum(iter_env$df_CD_full$int_4_26, na.rm = TRUE),
    int_4_27 = sum(iter_env$df_CD_full$int_4_27, na.rm = TRUE),
    int_4_28 = sum(iter_env$df_CD_full$int_4_28, na.rm = TRUE),
    int_4_29 = sum(iter_env$df_CD_full$int_4_29, na.rm = TRUE),
    int_4_30 = sum(iter_env$df_CD_full$int_4_30, na.rm = TRUE),
    # Intervention 5: Patient barriers
    int_5_26 = sum(iter_env$df_CD_full$int_5_26, na.rm = TRUE),
    int_5_27 = sum(iter_env$df_CD_full$int_5_27, na.rm = TRUE),
    int_5_28 = sum(iter_env$df_CD_full$int_5_28, na.rm = TRUE),
    int_5_29 = sum(iter_env$df_CD_full$int_5_29, na.rm = TRUE),
    int_5_30 = sum(iter_env$df_CD_full$int_5_30, na.rm = TRUE),
    # Intervention 6: Quality
    int_6_26 = sum(iter_env$df_CD_full$int_6_26, na.rm = TRUE),
    int_6_27 = sum(iter_env$df_CD_full$int_6_27, na.rm = TRUE),
    int_6_28 = sum(iter_env$df_CD_full$int_6_28, na.rm = TRUE),
    int_6_29 = sum(iter_env$df_CD_full$int_6_29, na.rm = TRUE),
    int_6_30 = sum(iter_env$df_CD_full$int_6_30, na.rm = TRUE),

    # ==================== MONETIZED BENEFITS BY YEAR (2026-2030) ====================
    # Employment benefits by year
    emp_26 = sum(iter_env$df_country_curr_prod$emp_gain[iter_env$df_country_curr_prod$year == 2026], na.rm = TRUE),
    emp_27 = sum(iter_env$df_country_curr_prod$emp_gain[iter_env$df_country_curr_prod$year == 2027], na.rm = TRUE),
    emp_28 = sum(iter_env$df_country_curr_prod$emp_gain[iter_env$df_country_curr_prod$year == 2028], na.rm = TRUE),
    emp_29 = sum(iter_env$df_country_curr_prod$emp_gain[iter_env$df_country_curr_prod$year == 2029], na.rm = TRUE),
    emp_30 = sum(iter_env$df_country_curr_prod$emp_gain[iter_env$df_country_curr_prod$year == 2030], na.rm = TRUE),
    # Productivity benefits by year
    prod_26 = sum(iter_env$df_country_curr_prod$prod_gain[iter_env$df_country_curr_prod$year == 2026], na.rm = TRUE),
    prod_27 = sum(iter_env$df_country_curr_prod$prod_gain[iter_env$df_country_curr_prod$year == 2027], na.rm = TRUE),
    prod_28 = sum(iter_env$df_country_curr_prod$prod_gain[iter_env$df_country_curr_prod$year == 2028], na.rm = TRUE),
    prod_29 = sum(iter_env$df_country_curr_prod$prod_gain[iter_env$df_country_curr_prod$year == 2029], na.rm = TRUE),
    prod_30 = sum(iter_env$df_country_curr_prod$prod_gain[iter_env$df_country_curr_prod$year == 2030], na.rm = TRUE),
    # Caregiver benefits by year
    care_26 = sum(iter_env$df_country_curr_prod$care_gain[iter_env$df_country_curr_prod$year == 2026], na.rm = TRUE),
    care_27 = sum(iter_env$df_country_curr_prod$care_gain[iter_env$df_country_curr_prod$year == 2027], na.rm = TRUE),
    care_28 = sum(iter_env$df_country_curr_prod$care_gain[iter_env$df_country_curr_prod$year == 2028], na.rm = TRUE),
    care_29 = sum(iter_env$df_country_curr_prod$care_gain[iter_env$df_country_curr_prod$year == 2029], na.rm = TRUE),
    care_30 = sum(iter_env$df_country_curr_prod$care_gain[iter_env$df_country_curr_prod$year == 2030], na.rm = TRUE),
    # Education benefits by year
    edu_26 = sum(iter_env$df_model_school$total_1yr_26, na.rm = TRUE),
    edu_27 = sum(iter_env$df_model_school$total_1yr_27, na.rm = TRUE),
    edu_28 = sum(iter_env$df_model_school$total_1yr_28, na.rm = TRUE),
    edu_29 = sum(iter_env$df_model_school$total_1yr_29, na.rm = TRUE),
    edu_30 = sum(iter_env$df_model_school$total_1yr_30, na.rm = TRUE),

    # ==================== EYOS BY YEAR (2026-2030) ====================
    EYOS_26 = sum(iter_env$df_model_school$total_EYOS_26, na.rm = TRUE),
    EYOS_27 = sum(iter_env$df_model_school$total_EYOS_27, na.rm = TRUE),
    EYOS_28 = sum(iter_env$df_model_school$total_EYOS_28, na.rm = TRUE),
    EYOS_29 = sum(iter_env$df_model_school$total_EYOS_29, na.rm = TRUE),
    EYOS_30 = sum(iter_env$df_model_school$total_EYOS_30, na.rm = TRUE),

    # ==================== DEPRESSION BY YEAR (2026-2030) ====================
    depression_26 = sum(iter_env$df_depression$VI_dep_26, na.rm = TRUE),
    depression_27 = sum(iter_env$df_depression$VI_dep_27, na.rm = TRUE),
    depression_28 = sum(iter_env$df_depression$VI_dep_28, na.rm = TRUE),
    depression_29 = sum(iter_env$df_depression$VI_dep_29, na.rm = TRUE),
    depression_30 = sum(iter_env$df_depression$VI_dep_30, na.rm = TRUE),

    # ==================== LONGEVITY BY YEAR (2026-2030) ====================
    longevity_deaths_26 = sum(iter_env$df_longevity_results$mort_26, na.rm = TRUE),
    longevity_deaths_27 = sum(iter_env$df_longevity_results$mort_27, na.rm = TRUE),
    longevity_deaths_28 = sum(iter_env$df_longevity_results$mort_28, na.rm = TRUE),
    longevity_deaths_29 = sum(iter_env$df_longevity_results$mort_29, na.rm = TRUE),
    longevity_deaths_30 = sum(iter_env$df_longevity_results$mort_30, na.rm = TRUE),
    longevity_years_26 = sum(iter_env$df_longevity_results$years_26, na.rm = TRUE),
    longevity_years_27 = sum(iter_env$df_longevity_results$years_27, na.rm = TRUE),
    longevity_years_28 = sum(iter_env$df_longevity_results$years_28, na.rm = TRUE),
    longevity_years_29 = sum(iter_env$df_longevity_results$years_29, na.rm = TRUE),
    longevity_years_30 = sum(iter_env$df_longevity_results$years_30, na.rm = TRUE),

    # ==================== TRAFFIC BY YEAR (2026-2030) ====================
    traffic_deaths_26 = sum(iter_env$df_road_PAF_results$att_26, na.rm = TRUE),
    traffic_deaths_27 = sum(iter_env$df_road_PAF_results$att_27, na.rm = TRUE),
    traffic_deaths_28 = sum(iter_env$df_road_PAF_results$att_28, na.rm = TRUE),
    traffic_deaths_29 = sum(iter_env$df_road_PAF_results$att_29, na.rm = TRUE),
    traffic_deaths_30 = sum(iter_env$df_road_PAF_results$att_30, na.rm = TRUE),
    traffic_injuries_26 = sum(iter_env$df_road_PAF_results$att_inj_26, na.rm = TRUE),
    traffic_injuries_27 = sum(iter_env$df_road_PAF_results$att_inj_27, na.rm = TRUE),
    traffic_injuries_28 = sum(iter_env$df_road_PAF_results$att_inj_28, na.rm = TRUE),
    traffic_injuries_29 = sum(iter_env$df_road_PAF_results$att_inj_29, na.rm = TRUE),
    traffic_injuries_30 = sum(iter_env$df_road_PAF_results$att_inj_30, na.rm = TRUE),

    # ==================== PREVALENCE BY YEAR: NVL (2025-2030) ====================
    NVL_BL_25 = sum(iter_env$df_model_country$NVL_n_25,   na.rm = TRUE),
    NVL_BL_26 = sum(iter_env$df_model_country$NVL_n_26,   na.rm = TRUE),
    NVL_BL_27 = sum(iter_env$df_model_country$NVL_n_27,   na.rm = TRUE),
    NVL_BL_28 = sum(iter_env$df_model_country$NVL_n_28,   na.rm = TRUE),
    NVL_BL_29 = sum(iter_env$df_model_country$NVL_n_29,   na.rm = TRUE),
    NVL_BL_30 = sum(iter_env$df_model_country$NVL_n_30,   na.rm = TRUE),
    NVL_IC_25 = sum(iter_env$df_model_country$ICP_NVL_25, na.rm = TRUE),
    NVL_IC_26 = sum(iter_env$df_model_country$ICP_NVL_26, na.rm = TRUE),
    NVL_IC_27 = sum(iter_env$df_model_country$ICP_NVL_27, na.rm = TRUE),
    NVL_IC_28 = sum(iter_env$df_model_country$ICP_NVL_28, na.rm = TRUE),
    NVL_IC_29 = sum(iter_env$df_model_country$ICP_NVL_29, na.rm = TRUE),
    NVL_IC_30 = sum(iter_env$df_model_country$ICP_NVL_30, na.rm = TRUE),

    # ==================== PREVALENCE BY YEAR: RE (2025-2030) ====================
    RE_BL_25 = sum(iter_env$df_model_country$RE_n_25,   na.rm = TRUE),
    RE_BL_26 = sum(iter_env$df_model_country$RE_n_26,   na.rm = TRUE),
    RE_BL_27 = sum(iter_env$df_model_country$RE_n_27,   na.rm = TRUE),
    RE_BL_28 = sum(iter_env$df_model_country$RE_n_28,   na.rm = TRUE),
    RE_BL_29 = sum(iter_env$df_model_country$RE_n_29,   na.rm = TRUE),
    RE_BL_30 = sum(iter_env$df_model_country$RE_n_30,   na.rm = TRUE),
    RE_IC_25 = sum(iter_env$df_model_country$ICP_RE_25, na.rm = TRUE),
    RE_IC_26 = sum(iter_env$df_model_country$ICP_RE_26, na.rm = TRUE),
    RE_IC_27 = sum(iter_env$df_model_country$ICP_RE_27, na.rm = TRUE),
    RE_IC_28 = sum(iter_env$df_model_country$ICP_RE_28, na.rm = TRUE),
    RE_IC_29 = sum(iter_env$df_model_country$ICP_RE_29, na.rm = TRUE),
    RE_IC_30 = sum(iter_env$df_model_country$ICP_RE_30, na.rm = TRUE),

    # ==================== PREVALENCE BY YEAR: CATARACT (2025-2030) ====================
    cat_BL_25 = sum(iter_env$df_model_country$cat_n_25,   na.rm = TRUE),
    cat_BL_26 = sum(iter_env$df_model_country$cat_n_26,   na.rm = TRUE),
    cat_BL_27 = sum(iter_env$df_model_country$cat_n_27,   na.rm = TRUE),
    cat_BL_28 = sum(iter_env$df_model_country$cat_n_28,   na.rm = TRUE),
    cat_BL_29 = sum(iter_env$df_model_country$cat_n_29,   na.rm = TRUE),
    cat_BL_30 = sum(iter_env$df_model_country$cat_n_30,   na.rm = TRUE),
    cat_IC_25 = sum(iter_env$df_model_country$ICP_cat_25, na.rm = TRUE),
    cat_IC_26 = sum(iter_env$df_model_country$ICP_cat_26, na.rm = TRUE),
    cat_IC_27 = sum(iter_env$df_model_country$ICP_cat_27, na.rm = TRUE),
    cat_IC_28 = sum(iter_env$df_model_country$ICP_cat_28, na.rm = TRUE),
    cat_IC_29 = sum(iter_env$df_model_country$ICP_cat_29, na.rm = TRUE),
    cat_IC_30 = sum(iter_env$df_model_country$ICP_cat_30, na.rm = TRUE)
  )

  # ==================== CALCULATED TOTALS ====================
  # Total monetized benefits by type
  results$emp_benefits  <- results$emp_26  + results$emp_27  + results$emp_28  +
                           results$emp_29  + results$emp_30
  results$prod_benefits <- results$prod_26 + results$prod_27 + results$prod_28 +
                           results$prod_29 + results$prod_30
  results$care_benefits <- results$care_26 + results$care_27 + results$care_28 +
                           results$care_29 + results$care_30
  results$edu_benefits  <- results$edu_26  + results$edu_27  + results$edu_28  +
                           results$edu_29  + results$edu_30

  # Total EYOS
  results$EYOS_total <- results$EYOS_26 + results$EYOS_27 + results$EYOS_28 +
                        results$EYOS_29 + results$EYOS_30

  # Total depression
  results$depression_total <- results$depression_26 + results$depression_27 +
                              results$depression_28 + results$depression_29 +
                              results$depression_30

  # Total longevity
  results$longevity_deaths_total <- results$longevity_deaths_26 + results$longevity_deaths_27 +
                                    results$longevity_deaths_28 + results$longevity_deaths_29 +
                                    results$longevity_deaths_30
  results$longevity_years_total  <- results$longevity_years_26 + results$longevity_years_27 +
                                    results$longevity_years_28 + results$longevity_years_29 +
                                    results$longevity_years_30

  # Total traffic
  results$traffic_deaths_total   <- results$traffic_deaths_26 + results$traffic_deaths_27 +
                                    results$traffic_deaths_28 + results$traffic_deaths_29 +
                                    results$traffic_deaths_30
  results$traffic_injuries_total <- results$traffic_injuries_26 + results$traffic_injuries_27 +
                                    results$traffic_injuries_28 + results$traffic_injuries_29 +
                                    results$traffic_injuries_30

  # Total VI by year (baseline and IC)
  for (yr in c("25", "26", "27", "28", "29", "30")) {
    results[[paste0("tot_BL_", yr)]] <- results[[paste0("NVL_BL_", yr)]] +
                                        results[[paste0("RE_BL_", yr)]] +
                                        results[[paste0("cat_BL_", yr)]]
    results[[paste0("tot_IC_", yr)]] <- results[[paste0("NVL_IC_", yr)]] +
                                        results[[paste0("RE_IC_", yr)]] +
                                        results[[paste0("cat_IC_", yr)]]
  }

  # Calculate totals
  results$total_benefits <- results$emp_benefits + results$prod_benefits +
    results$care_benefits + results$edu_benefits
  results$BCR <- results$total_benefits / results$total_cost

  # Aliases: these variable names point to the totals
  results$EYOS <- results$EYOS_total
  results$depression_averted <- results$depression_total
  results$longevity_deaths_averted <- results$longevity_deaths_total
  results$longevity_years_gained <- results$longevity_years_total
  results$traffic_deaths_averted <- results$traffic_deaths_total
  results$traffic_injuries_averted <- results$traffic_injuries_total

  # Store key sampled parameters for diagnostics
  results$OH_costs <- draw$OH_costs
  results$emp_inc <- draw$emp_inc
  results$prod_inc <- draw$prod_inc
  results$disc_mult <- draw$disc_mult
  results$quality_factor_RE_NVL <- draw$quality_factor_CHW_ref_RE_NVL
  results$quality_factor_Cat <- draw$quality_factor_CHW_ref_Cat

  # Store unit cost seed for reproducibility tracking
  results$unit_cost_seed <- draw$unit_cost_seed

  # Clean up
  rm(iter_env)
  gc(verbose = FALSE)

  return(results)
}

# =============================================================================
#                    SECTION 5: PARALLEL PSA EXECUTION (WITH CHECKPOINTS)
# =============================================================================

# Run a single batch of PSA iterations
run_psa_batch <- function(draws, batch_indices, n_cores) {

  # Set up parallel cluster
  cl <- makeCluster(n_cores)
  registerDoParallel(cl)

  # Capture the parent process's working directory so workers can find
  # IC_Model_final_CO.R (sourced by run_single_iteration via a relative path)
  psa_wd <- getwd()
  clusterExport(cl, "psa_wd", envir = environment())

  # Load libraries on workers and align their working directory with the parent
  clusterEvalQ(cl, {
    library(dplyr)
    library(tidyr)
    library(readr)
    library(purrr)
    library(tibble)
    library(stringr)
    library(ggplot2)
    library(readxl)
    setwd(psa_wd)
  })

  # Export functions and data to workers
  clusterExport(cl, c("calculate_EYOS", "create_psa_params", "run_single_iteration",
                      "draw_country_edu_returns", "draw_correlated_unit_costs",
                      "static_data"),
                envir = environment())

  # Run batch

  batch_results <- foreach(i = batch_indices,
                           .packages = c("dplyr", "tidyr", "readr", "purrr", "tibble", "stringr", "ggplot2", "readxl"),
                           .errorhandling = "pass") %dopar% {
    tryCatch({
      run_single_iteration(draws[i, ], i, static_data)
    }, error = function(e) {
      list(iteration = i, error = TRUE, message = e$message)
    })
  }

  stopCluster(cl)

  return(batch_results)
}

# Calculate and create summary statistics from results
create_summary <- function(results_df) {

  # Helper function to compute summary stats for a variable
  compute_stats <- function(x) {
    x <- x[!is.na(x)]
    c(mean = mean(x), median = median(x), sd = sd(x),
      CI_lower = quantile(x, 0.025), CI_upper = quantile(x, 0.975))
  }

  # Filter valid results
  df <- results_df %>% filter(!is.na(total_cost))

  # ==================== HEADLINE SUMMARY ====================
  headline_summary <- tibble(
    Metric = c("Total Cost ($B)", "Total Benefits ($B)", "BCR",
               "Employment Benefits ($B)", "Productivity Benefits ($B)",
               "Caregiver Benefits ($B)", "Education Benefits ($B)"),
    Mean = c(mean(df$total_cost)/1e9, mean(df$total_benefits)/1e9, mean(df$BCR),
             mean(df$emp_benefits)/1e9, mean(df$prod_benefits)/1e9,
             mean(df$care_benefits)/1e9, mean(df$edu_benefits)/1e9),
    Median = c(median(df$total_cost)/1e9, median(df$total_benefits)/1e9, median(df$BCR),
               median(df$emp_benefits)/1e9, median(df$prod_benefits)/1e9,
               median(df$care_benefits)/1e9, median(df$edu_benefits)/1e9),
    CI_Lower = c(quantile(df$total_cost, 0.025)/1e9, quantile(df$total_benefits, 0.025)/1e9,
                 quantile(df$BCR, 0.025), quantile(df$emp_benefits, 0.025)/1e9,
                 quantile(df$prod_benefits, 0.025)/1e9, quantile(df$care_benefits, 0.025)/1e9,
                 quantile(df$edu_benefits, 0.025)/1e9),
    CI_Upper = c(quantile(df$total_cost, 0.975)/1e9, quantile(df$total_benefits, 0.975)/1e9,
                 quantile(df$BCR, 0.975), quantile(df$emp_benefits, 0.975)/1e9,
                 quantile(df$prod_benefits, 0.975)/1e9, quantile(df$care_benefits, 0.975)/1e9,
                 quantile(df$edu_benefits, 0.975)/1e9)
  )

  # ==================== COSTS BY INTERVENTION (TOTALS) ====================
  costs_summary <- tibble(
    Intervention = c("1: Expansion of community screening",
                     "2: On-the-spot provision of near-vision spectacles",
                     "3: Expansion of refraction and eye examination capacity",
                     "4: Increased cataract surgical capacity",
                     "5: Removal of barriers to uptake",
                     "6: Improvements in cataract surgical quality", "TOTAL"),
    Mean_B = c(mean(df$int_1)/1e9, mean(df$int_2)/1e9, mean(df$int_3)/1e9,
               mean(df$int_4)/1e9, mean(df$int_5)/1e9, mean(df$int_6)/1e9,
               mean(df$total_cost)/1e9),
    CI_Lower_B = c(quantile(df$int_1, 0.025)/1e9, quantile(df$int_2, 0.025)/1e9,
                   quantile(df$int_3, 0.025)/1e9, quantile(df$int_4, 0.025)/1e9,
                   quantile(df$int_5, 0.025)/1e9, quantile(df$int_6, 0.025)/1e9,
                   quantile(df$total_cost, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_1, 0.975)/1e9, quantile(df$int_2, 0.975)/1e9,
                   quantile(df$int_3, 0.975)/1e9, quantile(df$int_4, 0.975)/1e9,
                   quantile(df$int_5, 0.975)/1e9, quantile(df$int_6, 0.975)/1e9,
                   quantile(df$total_cost, 0.975)/1e9)
  )

  # ==================== INTERVENTION 1 BY YEAR (community screening) ====================
  acc1_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_1_26)/1e9, mean(df$int_1_27)/1e9, mean(df$int_1_28)/1e9,
               mean(df$int_1_29)/1e9, mean(df$int_1_30)/1e9, mean(df$int_1)/1e9),
    CI_Lower_B = c(quantile(df$int_1_26, 0.025)/1e9, quantile(df$int_1_27, 0.025)/1e9,
                   quantile(df$int_1_28, 0.025)/1e9, quantile(df$int_1_29, 0.025)/1e9,
                   quantile(df$int_1_30, 0.025)/1e9, quantile(df$int_1, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_1_26, 0.975)/1e9, quantile(df$int_1_27, 0.975)/1e9,
                   quantile(df$int_1_28, 0.975)/1e9, quantile(df$int_1_29, 0.975)/1e9,
                   quantile(df$int_1_30, 0.975)/1e9, quantile(df$int_1, 0.975)/1e9)
  )

  # ==================== INTERVENTION 2 BY YEAR (Near vision glasses) ====================
  acc2_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_2_26)/1e9, mean(df$int_2_27)/1e9, mean(df$int_2_28)/1e9,
               mean(df$int_2_29)/1e9, mean(df$int_2_30)/1e9, mean(df$int_2)/1e9),
    CI_Lower_B = c(quantile(df$int_2_26, 0.025)/1e9, quantile(df$int_2_27, 0.025)/1e9,
                   quantile(df$int_2_28, 0.025)/1e9, quantile(df$int_2_29, 0.025)/1e9,
                   quantile(df$int_2_30, 0.025)/1e9, quantile(df$int_2, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_2_26, 0.975)/1e9, quantile(df$int_2_27, 0.975)/1e9,
                   quantile(df$int_2_28, 0.975)/1e9, quantile(df$int_2_29, 0.975)/1e9,
                   quantile(df$int_2_30, 0.975)/1e9, quantile(df$int_2, 0.975)/1e9)
  )

  # ==================== INTERVENTION 3 BY YEAR (Refraction/optometrist) ====================
  acc3_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_3_26)/1e9, mean(df$int_3_27)/1e9, mean(df$int_3_28)/1e9,
               mean(df$int_3_29)/1e9, mean(df$int_3_30)/1e9, mean(df$int_3)/1e9),
    CI_Lower_B = c(quantile(df$int_3_26, 0.025)/1e9, quantile(df$int_3_27, 0.025)/1e9,
                   quantile(df$int_3_28, 0.025)/1e9, quantile(df$int_3_29, 0.025)/1e9,
                   quantile(df$int_3_30, 0.025)/1e9, quantile(df$int_3, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_3_26, 0.975)/1e9, quantile(df$int_3_27, 0.975)/1e9,
                   quantile(df$int_3_28, 0.975)/1e9, quantile(df$int_3_29, 0.975)/1e9,
                   quantile(df$int_3_30, 0.975)/1e9, quantile(df$int_3, 0.975)/1e9)
  )

  # ==================== INTERVENTION 4 BY YEAR (Surgical capacity) ====================
  acc4_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_4_26)/1e9, mean(df$int_4_27)/1e9, mean(df$int_4_28)/1e9,
               mean(df$int_4_29)/1e9, mean(df$int_4_30)/1e9, mean(df$int_4)/1e9),
    CI_Lower_B = c(quantile(df$int_4_26, 0.025)/1e9, quantile(df$int_4_27, 0.025)/1e9,
                   quantile(df$int_4_28, 0.025)/1e9, quantile(df$int_4_29, 0.025)/1e9,
                   quantile(df$int_4_30, 0.025)/1e9, quantile(df$int_4, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_4_26, 0.975)/1e9, quantile(df$int_4_27, 0.975)/1e9,
                   quantile(df$int_4_28, 0.975)/1e9, quantile(df$int_4_29, 0.975)/1e9,
                   quantile(df$int_4_30, 0.975)/1e9, quantile(df$int_4, 0.975)/1e9)
  )

  # ==================== INTERVENTION 5 BY YEAR (Patient barriers) ====================
  acc5_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_5_26)/1e9, mean(df$int_5_27)/1e9, mean(df$int_5_28)/1e9,
               mean(df$int_5_29)/1e9, mean(df$int_5_30)/1e9, mean(df$int_5)/1e9),
    CI_Lower_B = c(quantile(df$int_5_26, 0.025)/1e9, quantile(df$int_5_27, 0.025)/1e9,
                   quantile(df$int_5_28, 0.025)/1e9, quantile(df$int_5_29, 0.025)/1e9,
                   quantile(df$int_5_30, 0.025)/1e9, quantile(df$int_5, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_5_26, 0.975)/1e9, quantile(df$int_5_27, 0.975)/1e9,
                   quantile(df$int_5_28, 0.975)/1e9, quantile(df$int_5_29, 0.975)/1e9,
                   quantile(df$int_5_30, 0.975)/1e9, quantile(df$int_5, 0.975)/1e9)
  )

  # ==================== INTERVENTION 6 BY YEAR (Quality) ====================
  acc6_by_year <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$int_6_26)/1e9, mean(df$int_6_27)/1e9, mean(df$int_6_28)/1e9,
               mean(df$int_6_29)/1e9, mean(df$int_6_30)/1e9, mean(df$int_6)/1e9),
    CI_Lower_B = c(quantile(df$int_6_26, 0.025)/1e9, quantile(df$int_6_27, 0.025)/1e9,
                   quantile(df$int_6_28, 0.025)/1e9, quantile(df$int_6_29, 0.025)/1e9,
                   quantile(df$int_6_30, 0.025)/1e9, quantile(df$int_6, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$int_6_26, 0.975)/1e9, quantile(df$int_6_27, 0.975)/1e9,
                   quantile(df$int_6_28, 0.975)/1e9, quantile(df$int_6_29, 0.975)/1e9,
                   quantile(df$int_6_30, 0.975)/1e9, quantile(df$int_6, 0.975)/1e9)
  )

  # ==================== EYOS BY YEAR ====================
  eyos_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$EYOS_26), mean(df$EYOS_27), mean(df$EYOS_28),
             mean(df$EYOS_29), mean(df$EYOS_30), mean(df$EYOS_total)),
    Median = c(median(df$EYOS_26), median(df$EYOS_27), median(df$EYOS_28),
               median(df$EYOS_29), median(df$EYOS_30), median(df$EYOS_total)),
    CI_Lower = c(quantile(df$EYOS_26, 0.025), quantile(df$EYOS_27, 0.025),
                 quantile(df$EYOS_28, 0.025), quantile(df$EYOS_29, 0.025),
                 quantile(df$EYOS_30, 0.025), quantile(df$EYOS_total, 0.025)),
    CI_Upper = c(quantile(df$EYOS_26, 0.975), quantile(df$EYOS_27, 0.975),
                 quantile(df$EYOS_28, 0.975), quantile(df$EYOS_29, 0.975),
                 quantile(df$EYOS_30, 0.975), quantile(df$EYOS_total, 0.975))
  )

  # ==================== DEPRESSION BY YEAR ====================
  depression_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$depression_26), mean(df$depression_27), mean(df$depression_28),
             mean(df$depression_29), mean(df$depression_30), mean(df$depression_total)),
    Median = c(median(df$depression_26), median(df$depression_27), median(df$depression_28),
               median(df$depression_29), median(df$depression_30), median(df$depression_total)),
    CI_Lower = c(quantile(df$depression_26, 0.025), quantile(df$depression_27, 0.025),
                 quantile(df$depression_28, 0.025), quantile(df$depression_29, 0.025),
                 quantile(df$depression_30, 0.025), quantile(df$depression_total, 0.025)),
    CI_Upper = c(quantile(df$depression_26, 0.975), quantile(df$depression_27, 0.975),
                 quantile(df$depression_28, 0.975), quantile(df$depression_29, 0.975),
                 quantile(df$depression_30, 0.975), quantile(df$depression_total, 0.975))
  )

  # ==================== LONGEVITY DEATHS BY YEAR ====================
  longevity_deaths_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$longevity_deaths_26), mean(df$longevity_deaths_27),
             mean(df$longevity_deaths_28), mean(df$longevity_deaths_29),
             mean(df$longevity_deaths_30), mean(df$longevity_deaths_total)),
    Median = c(median(df$longevity_deaths_26), median(df$longevity_deaths_27),
               median(df$longevity_deaths_28), median(df$longevity_deaths_29),
               median(df$longevity_deaths_30), median(df$longevity_deaths_total)),
    CI_Lower = c(quantile(df$longevity_deaths_26, 0.025), quantile(df$longevity_deaths_27, 0.025),
                 quantile(df$longevity_deaths_28, 0.025), quantile(df$longevity_deaths_29, 0.025),
                 quantile(df$longevity_deaths_30, 0.025), quantile(df$longevity_deaths_total, 0.025)),
    CI_Upper = c(quantile(df$longevity_deaths_26, 0.975), quantile(df$longevity_deaths_27, 0.975),
                 quantile(df$longevity_deaths_28, 0.975), quantile(df$longevity_deaths_29, 0.975),
                 quantile(df$longevity_deaths_30, 0.975), quantile(df$longevity_deaths_total, 0.975))
  )

  # ==================== LONGEVITY YEARS BY YEAR ====================
  longevity_years_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$longevity_years_26), mean(df$longevity_years_27),
             mean(df$longevity_years_28), mean(df$longevity_years_29),
             mean(df$longevity_years_30), mean(df$longevity_years_total)),
    Median = c(median(df$longevity_years_26), median(df$longevity_years_27),
               median(df$longevity_years_28), median(df$longevity_years_29),
               median(df$longevity_years_30), median(df$longevity_years_total)),
    CI_Lower = c(quantile(df$longevity_years_26, 0.025), quantile(df$longevity_years_27, 0.025),
                 quantile(df$longevity_years_28, 0.025), quantile(df$longevity_years_29, 0.025),
                 quantile(df$longevity_years_30, 0.025), quantile(df$longevity_years_total, 0.025)),
    CI_Upper = c(quantile(df$longevity_years_26, 0.975), quantile(df$longevity_years_27, 0.975),
                 quantile(df$longevity_years_28, 0.975), quantile(df$longevity_years_29, 0.975),
                 quantile(df$longevity_years_30, 0.975), quantile(df$longevity_years_total, 0.975))
  )

  # ==================== TRAFFIC DEATHS BY YEAR ====================
  traffic_deaths_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$traffic_deaths_26), mean(df$traffic_deaths_27),
             mean(df$traffic_deaths_28), mean(df$traffic_deaths_29),
             mean(df$traffic_deaths_30), mean(df$traffic_deaths_total)),
    Median = c(median(df$traffic_deaths_26), median(df$traffic_deaths_27),
               median(df$traffic_deaths_28), median(df$traffic_deaths_29),
               median(df$traffic_deaths_30), median(df$traffic_deaths_total)),
    CI_Lower = c(quantile(df$traffic_deaths_26, 0.025), quantile(df$traffic_deaths_27, 0.025),
                 quantile(df$traffic_deaths_28, 0.025), quantile(df$traffic_deaths_29, 0.025),
                 quantile(df$traffic_deaths_30, 0.025), quantile(df$traffic_deaths_total, 0.025)),
    CI_Upper = c(quantile(df$traffic_deaths_26, 0.975), quantile(df$traffic_deaths_27, 0.975),
                 quantile(df$traffic_deaths_28, 0.975), quantile(df$traffic_deaths_29, 0.975),
                 quantile(df$traffic_deaths_30, 0.975), quantile(df$traffic_deaths_total, 0.975))
  )

  # ==================== TRAFFIC INJURIES BY YEAR ====================
  traffic_injuries_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean = c(mean(df$traffic_injuries_26), mean(df$traffic_injuries_27),
             mean(df$traffic_injuries_28), mean(df$traffic_injuries_29),
             mean(df$traffic_injuries_30), mean(df$traffic_injuries_total)),
    Median = c(median(df$traffic_injuries_26), median(df$traffic_injuries_27),
               median(df$traffic_injuries_28), median(df$traffic_injuries_29),
               median(df$traffic_injuries_30), median(df$traffic_injuries_total)),
    CI_Lower = c(quantile(df$traffic_injuries_26, 0.025), quantile(df$traffic_injuries_27, 0.025),
                 quantile(df$traffic_injuries_28, 0.025), quantile(df$traffic_injuries_29, 0.025),
                 quantile(df$traffic_injuries_30, 0.025), quantile(df$traffic_injuries_total, 0.025)),
    CI_Upper = c(quantile(df$traffic_injuries_26, 0.975), quantile(df$traffic_injuries_27, 0.975),
                 quantile(df$traffic_injuries_28, 0.975), quantile(df$traffic_injuries_29, 0.975),
                 quantile(df$traffic_injuries_30, 0.975), quantile(df$traffic_injuries_total, 0.975))
  )

  # ==================== MONETIZED BENEFITS BY YEAR ====================
  # Employment benefits by year
  emp_benefits_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$emp_26)/1e9, mean(df$emp_27)/1e9, mean(df$emp_28)/1e9,
               mean(df$emp_29)/1e9, mean(df$emp_30)/1e9, mean(df$emp_benefits)/1e9),
    CI_Lower_B = c(quantile(df$emp_26, 0.025)/1e9, quantile(df$emp_27, 0.025)/1e9,
                   quantile(df$emp_28, 0.025)/1e9, quantile(df$emp_29, 0.025)/1e9,
                   quantile(df$emp_30, 0.025)/1e9, quantile(df$emp_benefits, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$emp_26, 0.975)/1e9, quantile(df$emp_27, 0.975)/1e9,
                   quantile(df$emp_28, 0.975)/1e9, quantile(df$emp_29, 0.975)/1e9,
                   quantile(df$emp_30, 0.975)/1e9, quantile(df$emp_benefits, 0.975)/1e9)
  )

  # Productivity benefits by year
  prod_benefits_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$prod_26)/1e9, mean(df$prod_27)/1e9, mean(df$prod_28)/1e9,
               mean(df$prod_29)/1e9, mean(df$prod_30)/1e9, mean(df$prod_benefits)/1e9),
    CI_Lower_B = c(quantile(df$prod_26, 0.025)/1e9, quantile(df$prod_27, 0.025)/1e9,
                   quantile(df$prod_28, 0.025)/1e9, quantile(df$prod_29, 0.025)/1e9,
                   quantile(df$prod_30, 0.025)/1e9, quantile(df$prod_benefits, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$prod_26, 0.975)/1e9, quantile(df$prod_27, 0.975)/1e9,
                   quantile(df$prod_28, 0.975)/1e9, quantile(df$prod_29, 0.975)/1e9,
                   quantile(df$prod_30, 0.975)/1e9, quantile(df$prod_benefits, 0.975)/1e9)
  )

  # Caregiver benefits by year
  care_benefits_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$care_26)/1e9, mean(df$care_27)/1e9, mean(df$care_28)/1e9,
               mean(df$care_29)/1e9, mean(df$care_30)/1e9, mean(df$care_benefits)/1e9),
    CI_Lower_B = c(quantile(df$care_26, 0.025)/1e9, quantile(df$care_27, 0.025)/1e9,
                   quantile(df$care_28, 0.025)/1e9, quantile(df$care_29, 0.025)/1e9,
                   quantile(df$care_30, 0.025)/1e9, quantile(df$care_benefits, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$care_26, 0.975)/1e9, quantile(df$care_27, 0.975)/1e9,
                   quantile(df$care_28, 0.975)/1e9, quantile(df$care_29, 0.975)/1e9,
                   quantile(df$care_30, 0.975)/1e9, quantile(df$care_benefits, 0.975)/1e9)
  )

  # Education benefits by year
  edu_benefits_summary <- tibble(
    Year = c("2026", "2027", "2028", "2029", "2030", "TOTAL"),
    Mean_B = c(mean(df$edu_26)/1e9, mean(df$edu_27)/1e9, mean(df$edu_28)/1e9,
               mean(df$edu_29)/1e9, mean(df$edu_30)/1e9, mean(df$edu_benefits)/1e9),
    CI_Lower_B = c(quantile(df$edu_26, 0.025)/1e9, quantile(df$edu_27, 0.025)/1e9,
                   quantile(df$edu_28, 0.025)/1e9, quantile(df$edu_29, 0.025)/1e9,
                   quantile(df$edu_30, 0.025)/1e9, quantile(df$edu_benefits, 0.025)/1e9),
    CI_Upper_B = c(quantile(df$edu_26, 0.975)/1e9, quantile(df$edu_27, 0.975)/1e9,
                   quantile(df$edu_28, 0.975)/1e9, quantile(df$edu_29, 0.975)/1e9,
                   quantile(df$edu_30, 0.975)/1e9, quantile(df$edu_benefits, 0.975)/1e9)
  )

  # ==================== PREVALENCE: NVL BY YEAR ====================
  # Calculate reductions from baseline to IC for each iteration
  df <- df %>% mutate(
    NVL_red_25 = NVL_BL_25 - NVL_IC_25, NVL_red_26 = NVL_BL_26 - NVL_IC_26,
    NVL_red_27 = NVL_BL_27 - NVL_IC_27, NVL_red_28 = NVL_BL_28 - NVL_IC_28,
    NVL_red_29 = NVL_BL_29 - NVL_IC_29, NVL_red_30 = NVL_BL_30 - NVL_IC_30,
    NVL_pct_25 = 100 * NVL_red_25 / NVL_BL_25, NVL_pct_26 = 100 * NVL_red_26 / NVL_BL_26,
    NVL_pct_27 = 100 * NVL_red_27 / NVL_BL_27, NVL_pct_28 = 100 * NVL_red_28 / NVL_BL_28,
    NVL_pct_29 = 100 * NVL_red_29 / NVL_BL_29, NVL_pct_30 = 100 * NVL_red_30 / NVL_BL_30
  )

  prevalence_nvl <- tibble(
    Year = c("2025", "2026", "2027", "2028", "2029", "2030"),
    BL_Mean_M = c(mean(df$NVL_BL_25)/1e6, mean(df$NVL_BL_26)/1e6, mean(df$NVL_BL_27)/1e6,
                  mean(df$NVL_BL_28)/1e6, mean(df$NVL_BL_29)/1e6, mean(df$NVL_BL_30)/1e6),
    IC_Mean_M = c(mean(df$NVL_IC_25)/1e6, mean(df$NVL_IC_26)/1e6, mean(df$NVL_IC_27)/1e6,
                  mean(df$NVL_IC_28)/1e6, mean(df$NVL_IC_29)/1e6, mean(df$NVL_IC_30)/1e6),
    Reduction_Mean_M = c(mean(df$NVL_red_25)/1e6, mean(df$NVL_red_26)/1e6, mean(df$NVL_red_27)/1e6,
                         mean(df$NVL_red_28)/1e6, mean(df$NVL_red_29)/1e6, mean(df$NVL_red_30)/1e6),
    Reduction_CI_Lower_M = c(quantile(df$NVL_red_25, 0.025)/1e6, quantile(df$NVL_red_26, 0.025)/1e6,
                             quantile(df$NVL_red_27, 0.025)/1e6, quantile(df$NVL_red_28, 0.025)/1e6,
                             quantile(df$NVL_red_29, 0.025)/1e6, quantile(df$NVL_red_30, 0.025)/1e6),
    Reduction_CI_Upper_M = c(quantile(df$NVL_red_25, 0.975)/1e6, quantile(df$NVL_red_26, 0.975)/1e6,
                             quantile(df$NVL_red_27, 0.975)/1e6, quantile(df$NVL_red_28, 0.975)/1e6,
                             quantile(df$NVL_red_29, 0.975)/1e6, quantile(df$NVL_red_30, 0.975)/1e6),
    Pct_Reduction_Mean = c(mean(df$NVL_pct_25), mean(df$NVL_pct_26), mean(df$NVL_pct_27),
                           mean(df$NVL_pct_28), mean(df$NVL_pct_29), mean(df$NVL_pct_30)),
    Pct_Reduction_CI_Lower = c(quantile(df$NVL_pct_25, 0.025), quantile(df$NVL_pct_26, 0.025),
                               quantile(df$NVL_pct_27, 0.025), quantile(df$NVL_pct_28, 0.025),
                               quantile(df$NVL_pct_29, 0.025), quantile(df$NVL_pct_30, 0.025)),
    Pct_Reduction_CI_Upper = c(quantile(df$NVL_pct_25, 0.975), quantile(df$NVL_pct_26, 0.975),
                               quantile(df$NVL_pct_27, 0.975), quantile(df$NVL_pct_28, 0.975),
                               quantile(df$NVL_pct_29, 0.975), quantile(df$NVL_pct_30, 0.975))
  )

  # ==================== PREVALENCE: RE BY YEAR ====================
  df <- df %>% mutate(
    RE_red_25 = RE_BL_25 - RE_IC_25, RE_red_26 = RE_BL_26 - RE_IC_26,
    RE_red_27 = RE_BL_27 - RE_IC_27, RE_red_28 = RE_BL_28 - RE_IC_28,
    RE_red_29 = RE_BL_29 - RE_IC_29, RE_red_30 = RE_BL_30 - RE_IC_30,
    RE_pct_25 = 100 * RE_red_25 / RE_BL_25, RE_pct_26 = 100 * RE_red_26 / RE_BL_26,
    RE_pct_27 = 100 * RE_red_27 / RE_BL_27, RE_pct_28 = 100 * RE_red_28 / RE_BL_28,
    RE_pct_29 = 100 * RE_red_29 / RE_BL_29, RE_pct_30 = 100 * RE_red_30 / RE_BL_30
  )

  prevalence_re <- tibble(
    Year = c("2025", "2026", "2027", "2028", "2029", "2030"),
    BL_Mean_M = c(mean(df$RE_BL_25)/1e6, mean(df$RE_BL_26)/1e6, mean(df$RE_BL_27)/1e6,
                  mean(df$RE_BL_28)/1e6, mean(df$RE_BL_29)/1e6, mean(df$RE_BL_30)/1e6),
    IC_Mean_M = c(mean(df$RE_IC_25)/1e6, mean(df$RE_IC_26)/1e6, mean(df$RE_IC_27)/1e6,
                  mean(df$RE_IC_28)/1e6, mean(df$RE_IC_29)/1e6, mean(df$RE_IC_30)/1e6),
    Reduction_Mean_M = c(mean(df$RE_red_25)/1e6, mean(df$RE_red_26)/1e6, mean(df$RE_red_27)/1e6,
                         mean(df$RE_red_28)/1e6, mean(df$RE_red_29)/1e6, mean(df$RE_red_30)/1e6),
    Reduction_CI_Lower_M = c(quantile(df$RE_red_25, 0.025)/1e6, quantile(df$RE_red_26, 0.025)/1e6,
                             quantile(df$RE_red_27, 0.025)/1e6, quantile(df$RE_red_28, 0.025)/1e6,
                             quantile(df$RE_red_29, 0.025)/1e6, quantile(df$RE_red_30, 0.025)/1e6),
    Reduction_CI_Upper_M = c(quantile(df$RE_red_25, 0.975)/1e6, quantile(df$RE_red_26, 0.975)/1e6,
                             quantile(df$RE_red_27, 0.975)/1e6, quantile(df$RE_red_28, 0.975)/1e6,
                             quantile(df$RE_red_29, 0.975)/1e6, quantile(df$RE_red_30, 0.975)/1e6),
    Pct_Reduction_Mean = c(mean(df$RE_pct_25), mean(df$RE_pct_26), mean(df$RE_pct_27),
                           mean(df$RE_pct_28), mean(df$RE_pct_29), mean(df$RE_pct_30)),
    Pct_Reduction_CI_Lower = c(quantile(df$RE_pct_25, 0.025), quantile(df$RE_pct_26, 0.025),
                               quantile(df$RE_pct_27, 0.025), quantile(df$RE_pct_28, 0.025),
                               quantile(df$RE_pct_29, 0.025), quantile(df$RE_pct_30, 0.025)),
    Pct_Reduction_CI_Upper = c(quantile(df$RE_pct_25, 0.975), quantile(df$RE_pct_26, 0.975),
                               quantile(df$RE_pct_27, 0.975), quantile(df$RE_pct_28, 0.975),
                               quantile(df$RE_pct_29, 0.975), quantile(df$RE_pct_30, 0.975))
  )

  # ==================== PREVALENCE: CATARACT BY YEAR ====================
  df <- df %>% mutate(
    cat_red_25 = cat_BL_25 - cat_IC_25, cat_red_26 = cat_BL_26 - cat_IC_26,
    cat_red_27 = cat_BL_27 - cat_IC_27, cat_red_28 = cat_BL_28 - cat_IC_28,
    cat_red_29 = cat_BL_29 - cat_IC_29, cat_red_30 = cat_BL_30 - cat_IC_30,
    cat_pct_25 = 100 * cat_red_25 / cat_BL_25, cat_pct_26 = 100 * cat_red_26 / cat_BL_26,
    cat_pct_27 = 100 * cat_red_27 / cat_BL_27, cat_pct_28 = 100 * cat_red_28 / cat_BL_28,
    cat_pct_29 = 100 * cat_red_29 / cat_BL_29, cat_pct_30 = 100 * cat_red_30 / cat_BL_30
  )

  prevalence_cat <- tibble(
    Year = c("2025", "2026", "2027", "2028", "2029", "2030"),
    BL_Mean_M = c(mean(df$cat_BL_25)/1e6, mean(df$cat_BL_26)/1e6, mean(df$cat_BL_27)/1e6,
                  mean(df$cat_BL_28)/1e6, mean(df$cat_BL_29)/1e6, mean(df$cat_BL_30)/1e6),
    IC_Mean_M = c(mean(df$cat_IC_25)/1e6, mean(df$cat_IC_26)/1e6, mean(df$cat_IC_27)/1e6,
                  mean(df$cat_IC_28)/1e6, mean(df$cat_IC_29)/1e6, mean(df$cat_IC_30)/1e6),
    Reduction_Mean_M = c(mean(df$cat_red_25)/1e6, mean(df$cat_red_26)/1e6, mean(df$cat_red_27)/1e6,
                         mean(df$cat_red_28)/1e6, mean(df$cat_red_29)/1e6, mean(df$cat_red_30)/1e6),
    Reduction_CI_Lower_M = c(quantile(df$cat_red_25, 0.025)/1e6, quantile(df$cat_red_26, 0.025)/1e6,
                             quantile(df$cat_red_27, 0.025)/1e6, quantile(df$cat_red_28, 0.025)/1e6,
                             quantile(df$cat_red_29, 0.025)/1e6, quantile(df$cat_red_30, 0.025)/1e6),
    Reduction_CI_Upper_M = c(quantile(df$cat_red_25, 0.975)/1e6, quantile(df$cat_red_26, 0.975)/1e6,
                             quantile(df$cat_red_27, 0.975)/1e6, quantile(df$cat_red_28, 0.975)/1e6,
                             quantile(df$cat_red_29, 0.975)/1e6, quantile(df$cat_red_30, 0.975)/1e6),
    Pct_Reduction_Mean = c(mean(df$cat_pct_25), mean(df$cat_pct_26), mean(df$cat_pct_27),
                           mean(df$cat_pct_28), mean(df$cat_pct_29), mean(df$cat_pct_30)),
    Pct_Reduction_CI_Lower = c(quantile(df$cat_pct_25, 0.025), quantile(df$cat_pct_26, 0.025),
                               quantile(df$cat_pct_27, 0.025), quantile(df$cat_pct_28, 0.025),
                               quantile(df$cat_pct_29, 0.025), quantile(df$cat_pct_30, 0.025)),
    Pct_Reduction_CI_Upper = c(quantile(df$cat_pct_25, 0.975), quantile(df$cat_pct_26, 0.975),
                               quantile(df$cat_pct_27, 0.975), quantile(df$cat_pct_28, 0.975),
                               quantile(df$cat_pct_29, 0.975), quantile(df$cat_pct_30, 0.975))
  )

  # ==================== PREVALENCE: TOTAL VI BY YEAR ====================
  df <- df %>% mutate(
    tot_red_25 = tot_BL_25 - tot_IC_25, tot_red_26 = tot_BL_26 - tot_IC_26,
    tot_red_27 = tot_BL_27 - tot_IC_27, tot_red_28 = tot_BL_28 - tot_IC_28,
    tot_red_29 = tot_BL_29 - tot_IC_29, tot_red_30 = tot_BL_30 - tot_IC_30,
    tot_pct_25 = 100 * tot_red_25 / tot_BL_25, tot_pct_26 = 100 * tot_red_26 / tot_BL_26,
    tot_pct_27 = 100 * tot_red_27 / tot_BL_27, tot_pct_28 = 100 * tot_red_28 / tot_BL_28,
    tot_pct_29 = 100 * tot_red_29 / tot_BL_29, tot_pct_30 = 100 * tot_red_30 / tot_BL_30
  )

  prevalence_total <- tibble(
    Year = c("2025", "2026", "2027", "2028", "2029", "2030"),
    BL_Mean_M = c(mean(df$tot_BL_25)/1e6, mean(df$tot_BL_26)/1e6, mean(df$tot_BL_27)/1e6,
                  mean(df$tot_BL_28)/1e6, mean(df$tot_BL_29)/1e6, mean(df$tot_BL_30)/1e6),
    IC_Mean_M = c(mean(df$tot_IC_25)/1e6, mean(df$tot_IC_26)/1e6, mean(df$tot_IC_27)/1e6,
                  mean(df$tot_IC_28)/1e6, mean(df$tot_IC_29)/1e6, mean(df$tot_IC_30)/1e6),
    Reduction_Mean_M = c(mean(df$tot_red_25)/1e6, mean(df$tot_red_26)/1e6, mean(df$tot_red_27)/1e6,
                         mean(df$tot_red_28)/1e6, mean(df$tot_red_29)/1e6, mean(df$tot_red_30)/1e6),
    Reduction_CI_Lower_M = c(quantile(df$tot_red_25, 0.025)/1e6, quantile(df$tot_red_26, 0.025)/1e6,
                             quantile(df$tot_red_27, 0.025)/1e6, quantile(df$tot_red_28, 0.025)/1e6,
                             quantile(df$tot_red_29, 0.025)/1e6, quantile(df$tot_red_30, 0.025)/1e6),
    Reduction_CI_Upper_M = c(quantile(df$tot_red_25, 0.975)/1e6, quantile(df$tot_red_26, 0.975)/1e6,
                             quantile(df$tot_red_27, 0.975)/1e6, quantile(df$tot_red_28, 0.975)/1e6,
                             quantile(df$tot_red_29, 0.975)/1e6, quantile(df$tot_red_30, 0.975)/1e6),
    Pct_Reduction_Mean = c(mean(df$tot_pct_25), mean(df$tot_pct_26), mean(df$tot_pct_27),
                           mean(df$tot_pct_28), mean(df$tot_pct_29), mean(df$tot_pct_30)),
    Pct_Reduction_CI_Lower = c(quantile(df$tot_pct_25, 0.025), quantile(df$tot_pct_26, 0.025),
                               quantile(df$tot_pct_27, 0.025), quantile(df$tot_pct_28, 0.025),
                               quantile(df$tot_pct_29, 0.025), quantile(df$tot_pct_30, 0.025)),
    Pct_Reduction_CI_Upper = c(quantile(df$tot_pct_25, 0.975), quantile(df$tot_pct_26, 0.975),
                               quantile(df$tot_pct_27, 0.975), quantile(df$tot_pct_28, 0.975),
                               quantile(df$tot_pct_29, 0.975), quantile(df$tot_pct_30, 0.975))
  )

  # Return all summary tables
  return(list(
    headline_summary = headline_summary,
    costs_summary = costs_summary,
    acc1_by_year = acc1_by_year,
    acc2_by_year = acc2_by_year,
    acc3_by_year = acc3_by_year,
    acc4_by_year = acc4_by_year,
    acc5_by_year = acc5_by_year,
    acc6_by_year = acc6_by_year,
    emp_benefits_summary = emp_benefits_summary,
    prod_benefits_summary = prod_benefits_summary,
    care_benefits_summary = care_benefits_summary,
    edu_benefits_summary = edu_benefits_summary,
    eyos_summary = eyos_summary,
    depression_summary = depression_summary,
    longevity_deaths_summary = longevity_deaths_summary,
    longevity_years_summary = longevity_years_summary,
    traffic_deaths_summary = traffic_deaths_summary,
    traffic_injuries_summary = traffic_injuries_summary,
    prevalence_nvl = prevalence_nvl,
    prevalence_re = prevalence_re,
    prevalence_cat = prevalence_cat,
    prevalence_total = prevalence_total
  ))
}

# Run complete PSA with parallel full model re-runs
# WITH CHECKPOINTS: Saves every batch_size iterations, can resume from crash
run_full_psa_parallel <- function(n_iterations = 10000, seed = 12345,
                                   n_cores = NULL, batch_size = 500,
                                   output_file = NULL,
                                   checkpoint_file = NULL,
                                   resume = TRUE) {

  if (is.null(n_cores)) {
    n_cores <- min(10, max(1, detectCores() - 1))  # Use up to 10 cores
  }

  # Write to ../results when it exists, otherwise to ./results
  results_dir <- if (dir.exists("../results")) {
    "../results"
  } else {
    if (!dir.exists("results")) dir.create("results", recursive = TRUE)
    "results"
  }
  if (is.null(output_file)) {
    output_file <- file.path(results_dir, "PSA_Results_Comprehensive.xlsx")
  }
  # Keep the checkpoint with the outputs
  if (is.null(checkpoint_file)) {
    checkpoint_file <- file.path(results_dir, "PSA_checkpoint.rds")
  }

  # Check for existing checkpoint
  start_iteration <- 1
  all_results <- list()
  draws <- NULL

  if (resume && file.exists(checkpoint_file)) {
    checkpoint <- readRDS(checkpoint_file)

    # Verify same parameters
    if (checkpoint$n_iterations == n_iterations && checkpoint$seed == seed) {
      all_results <- checkpoint$results
      draws <- checkpoint$draws
      start_iteration <- checkpoint$last_completed + 1
    }
  }

  # Generate draws if not loaded from checkpoint
  if (is.null(draws)) {
    draws <- generate_psa_draws(n_iterations, seed)
  }

  # Calculate batches (empty if a completed checkpoint is being resumed)
  remaining_iterations <- if (start_iteration <= n_iterations) {
    start_iteration:n_iterations
  } else {
    integer(0)
  }
  if (length(remaining_iterations) > 0) {
    n_batches <- ceiling(length(remaining_iterations) / batch_size)

    # Process each batch
    for (batch_num in 1:n_batches) {
      batch_start_idx <- (batch_num - 1) * batch_size + 1
      batch_end_idx <- min(batch_num * batch_size, length(remaining_iterations))
      batch_indices <- remaining_iterations[batch_start_idx:batch_end_idx]

      # Run the batch
      batch_results <- tryCatch({
        run_psa_batch(draws, batch_indices, n_cores)
      }, error = function(e) {
        # Save what we have
        saveRDS(list(
          n_iterations = n_iterations,
          seed = seed,
          draws = draws,
          results = all_results,
          last_completed = max(batch_indices) - length(batch_indices)
        ), checkpoint_file)

        stop("Batch failed. Run again to resume from checkpoint.")
      })

      # Add batch results to all results
      all_results <- c(all_results, batch_results)

      # Save checkpoint
      saveRDS(list(
        n_iterations = n_iterations,
        seed = seed,
        draws = draws,
        results = all_results,
        last_completed = max(batch_indices)
      ), checkpoint_file)

      # Force garbage collection between batches
      gc(verbose = FALSE)
    }
  }

  # Combine all results
  errors <- sapply(all_results, function(x) isTRUE(x$error))
  n_errors <- sum(errors)

  if (n_errors > 0) {
    warning(sprintf("%d PSA iterations had errors", n_errors))
  }

  results_df <- bind_rows(all_results[!errors])

  # Calculate summary statistics
  summary_output <- create_summary(results_df)

  # Save comprehensive results (includes all iterations)
  write_xlsx(list(
    Results                  = results_df,
    Headline_Summary         = summary_output$headline_summary,
    Costs_by_Intervention    = summary_output$costs_summary,
    Acc1_CHW_Screening       = summary_output$acc1_by_year,
    Acc2_NV_Glasses          = summary_output$acc2_by_year,
    Acc3_Refraction          = summary_output$acc3_by_year,
    Acc4_Surgical            = summary_output$acc4_by_year,
    Acc5_Barriers            = summary_output$acc5_by_year,
    Acc6_Quality             = summary_output$acc6_by_year,
    Emp_Benefits_by_Year     = summary_output$emp_benefits_summary,
    Prod_Benefits_by_Year    = summary_output$prod_benefits_summary,
    Care_Benefits_by_Year    = summary_output$care_benefits_summary,
    Edu_Benefits_by_Year     = summary_output$edu_benefits_summary,
    EYOS_by_Year             = summary_output$eyos_summary,
    Depression_by_Year       = summary_output$depression_summary,
    Longevity_Deaths_by_Year = summary_output$longevity_deaths_summary,
    Longevity_Years_by_Year  = summary_output$longevity_years_summary,
    Traffic_Deaths_by_Year   = summary_output$traffic_deaths_summary,
    Traffic_Injuries_by_Year = summary_output$traffic_injuries_summary,
    Prevalence_NVL           = summary_output$prevalence_nvl,
    Prevalence_RE            = summary_output$prevalence_re,
    Prevalence_Cataract      = summary_output$prevalence_cat,
    Prevalence_Total         = summary_output$prevalence_total,
    Parameters               = draws
  ), output_file)

  # Save summary-only file (no individual iterations)
  summary_only_file <- gsub("\\.xlsx$", "_Summary.xlsx", output_file)
  write_xlsx(list(
    Headline_Summary         = summary_output$headline_summary,
    Costs_by_Intervention    = summary_output$costs_summary,
    Acc1_CHW_Screening       = summary_output$acc1_by_year,
    Acc2_NV_Glasses          = summary_output$acc2_by_year,
    Acc3_Refraction          = summary_output$acc3_by_year,
    Acc4_Surgical            = summary_output$acc4_by_year,
    Acc5_Barriers            = summary_output$acc5_by_year,
    Acc6_Quality             = summary_output$acc6_by_year,
    Emp_Benefits_by_Year     = summary_output$emp_benefits_summary,
    Prod_Benefits_by_Year    = summary_output$prod_benefits_summary,
    Care_Benefits_by_Year    = summary_output$care_benefits_summary,
    Edu_Benefits_by_Year     = summary_output$edu_benefits_summary,
    EYOS_by_Year             = summary_output$eyos_summary,
    Depression_by_Year       = summary_output$depression_summary,
    Longevity_Deaths_by_Year = summary_output$longevity_deaths_summary,
    Longevity_Years_by_Year  = summary_output$longevity_years_summary,
    Traffic_Deaths_by_Year   = summary_output$traffic_deaths_summary,
    Traffic_Injuries_by_Year = summary_output$traffic_injuries_summary,
    Prevalence_NVL           = summary_output$prevalence_nvl,
    Prevalence_RE            = summary_output$prevalence_re,
    Prevalence_Cataract      = summary_output$prevalence_cat,
    Prevalence_Total         = summary_output$prevalence_total
  ), summary_only_file)

  # Clean up checkpoint file on successful completion
  if (file.exists(checkpoint_file)) {
    file.remove(checkpoint_file)
  }

  return(results_df)
}

# =============================================================================
#                    SECTION 6: QUICK TEST FUNCTION
# =============================================================================

# Run a quick test with a small number of iterations
run_psa_test <- function(n_iterations = 10) {

  results_dir <- if (dir.exists("../results")) "../results" else "results"
  results <- run_full_psa_parallel(
    n_iterations = n_iterations,
    seed = 12345,
    n_cores = min(4, max(1, detectCores() - 1)),  # Use fewer cores for testing
    output_file = file.path(results_dir, "PSA_Results_TEST.xlsx")
  )

  return(results)
}
