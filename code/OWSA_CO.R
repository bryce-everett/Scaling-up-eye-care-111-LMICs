# =============================================================================
# One-Way Sensitivity Analysis
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(tibble)
  library(stringr)
  library(ggplot2)
  library(readxl)
  library(writexl)
  library(ggplot2)
  library(scales)
  library(parallel)
  library(doParallel)
  library(foreach)
})

# =============================================================================
#                              CONFIGURATION
# =============================================================================

owsa_config <- list(

  # Code folder (model + data files); run this script from there
  model_dir = getwd(),
  owsa_dir  = getwd(),

  # Input data directory
  data_dir  = if (dir.exists("../data")) normalizePath("../data") else getwd(),

  # Output directory
  output_dir = if (dir.exists("../results")) "../results/OWSA" else "results/OWSA",

  # Main model file (canonical published model)
  model_file = file.path(getwd(), "IC_Model_final_CO.R"),

  # Outcome metrics tracked
  outcomes = c(
    "BCR",                    # Benefit-cost ratio (primary)
    "total_benefit",          # Total monetized benefits (USD)
    "total_cost",             # Total intervention costs (USD)
    "emp_gain",               # Employment benefits (USD)
    "prod_gain",              # Productivity benefits (USD)
    "care_gain",              # Caregiving benefits (USD)
    "edu_gain",               # Education benefits (USD)
    "VI_prev_reduction"       # Prevalence reduction (proportion)
  ),

  # Baseline values (populated from the baseline run)
  baseline_values = list(
    BCR = NULL, total_benefit = NULL, total_cost = NULL,
    emp_gain = NULL, prod_gain = NULL, care_gain = NULL,
    edu_gain = NULL, VI_prev_reduction = NULL
  ),

  # Percentile bounds (matching the PSA approach)
  use_percentile_bounds = TRUE,
  lower_percentile = 0.025,
  upper_percentile = 0.975,

  # Unit cost handling (scalar multiplier approach; single application)
  unit_cost_approach = "scalar_multiplier",
  unit_cost_multiplier_low = 0.50,
  unit_cost_multiplier_high = 1.50,
  unit_cost_base = 1.00,

  # Education return handling (global multiplier approach)
  edu_return_approach = "global_multiplier",
  edu_return_multiplier_low = 0.70,
  edu_return_multiplier_high = 1.30,
  edu_return_base = 1.00,

  # Computational settings
  save_intermediate = TRUE,
  checkpoint_freq = 10,
  use_parallel = TRUE,
  n_cores = min(10, max(1, parallel::detectCores() - 1)),

  # Visualization settings
  tornado_top_n = 20,
  fig_width = 10,
  fig_height = 8,
  fig_dpi = 300,
  color_low = "#E74C3C",
  color_high = "#3498DB",
  color_baseline = "#2C3E50"
)

dir.create(owsa_config$output_dir, recursive = TRUE, showWarnings = FALSE)

# =============================================================================
# PART 1: PARAMETER SPECIFICATIONS AND BOUNDS
# =============================================================================

# HELPER FUNCTIONS FOR BOUND CALCULATION

# Calculate OWSA bounds from distribution parameters

calculate_owsa_bounds <- function(dist_type, params) {

  result <- switch(dist_type,

    "uniform" = {
      # For uniform: use min and max directly
      c(low = params$min,
        base = (params$min + params$max) / 2,
        high = params$max)
    },

    "beta" = {
      # Use 95% CI (2.5th to 97.5th percentile) to match literature CIs
      mean_val <- params$shape1 / (params$shape1 + params$shape2)
      c(low = qbeta(0.025, params$shape1, params$shape2),
        base = mean_val,
        high = qbeta(0.975, params$shape1, params$shape2))
    },

    "normal" = {
      # Use 95% CI (2.5th to 97.5th percentile)
      low_val <- qnorm(0.025, params$mean, params$sd)
      high_val <- qnorm(0.975, params$mean, params$sd)
      # Apply truncation if specified
      if (!is.null(params$min)) low_val <- max(low_val, params$min)
      if (!is.null(params$max)) high_val <- min(high_val, params$max)
      c(low = low_val,
        base = params$mean,
        high = high_val)
    },

    "lognormal" = {
      # Use 95% CI (2.5th to 97.5th percentile) to match literature CIs
      c(low = qlnorm(0.025, params$meanlog, params$sdlog),
        base = exp(params$meanlog),  # median of lognormal (more stable than mean)
        high = qlnorm(0.975, params$meanlog, params$sdlog))
    },

    # Default fallback
    c(low = NA, base = NA, high = NA)
  )

  return(result)
}

# =============================================================================
#                    PARAMETER SPECIFICATIONS
# =============================================================================

# Build comprehensive parameter specification list
# Each entry contains: category, base, distribution, params, low, high

owsa_param_specs <- list()

# =============================================================================
#                    COSTING PARAMETERS (6)
# =============================================================================

owsa_param_specs$OH_costs <- list(
  category = "costing",
  param_path = c("costing", "OH_costs"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.10, max = 0.50),
  low = 0.10,
  high = 0.50,
  description = "Overhead costs multiplier"
)

owsa_param_specs$CHW_cost_anchor <- list(
  category = "costing",
  param_path = c("costing", "CHW_cost_anchor"),
  base = 125,
  distribution = "uniform",
  dist_params = list(min = 100, max = 150),
  low = 100,
  high = 150,
  description = "CHW cost anchor (Bangladesh)"
)

owsa_param_specs$counsel_total_cost_IND <- list(
  category = "costing",
  param_path = c("costing", "counsel_total_cost_IND"),
  base = 2800,
  distribution = "uniform",
  dist_params = list(min = 2300, max = 3300),
  low = 2300,
  high = 3300,
  description = "Total counseling cost (India)"
)

owsa_param_specs$pat_travel_cost_IND <- list(
  category = "costing",
  param_path = c("costing", "pat_travel_cost_IND"),
  base = 4.60,
  distribution = "uniform",
  dist_params = list(min = 3.1, max = 6.1),
  low = 3.1,
  high = 6.1,
  description = "Patient travel cost (India)"
)

owsa_param_specs$working_days <- list(
  category = "costing",
  param_path = c("delivery", "working_days"),
  base = 240,
  distribution = "uniform",
  dist_params = list(min = 220, max = 260),
  low = 220,
  high = 260,
  description = "Working days per year"
)

owsa_param_specs$disc_mult <- list(
  category = "benefits",
  param_path = c("benefits", "disc_mult"),
  base = 1.4,
  distribution = "uniform",
  dist_params = list(min = 0.5, max = 2.0),
  low = 0.5,
  high = 2.0,
  description = "Discount rate multiplier"
)

# =============================================================================
#                    DELIVERY PARAMETERS (7)
# =============================================================================

owsa_param_specs$CHW_cap <- list(
  category = "delivery",
  param_path = c("delivery", "CHW_cap"),
  base = 5500,
  distribution = "uniform",
  dist_params = list(min = 5000, max = 6000),
  low = 5000,
  high = 6000,
  description = "CHW annual screening capacity"
)

owsa_param_specs$glasses_replace <- list(
  category = "delivery",
  param_path = c("delivery", "glasses_replace"),
  base = 3,
  distribution = "uniform",
  dist_params = list(min = 2, max = 4),
  low = 2,
  high = 4,
  description = "Glasses replacement period (years)"
)

owsa_param_specs$P1_ceiling <- list(
  category = "delivery",
  param_path = c("delivery", "P1_ceiling"),
  base = 4000,
  distribution = "uniform",
  dist_params = list(min = 3500, max = 4500),
  low = 3500,
  high = 4500,
  description = "Priority 1 productivity ceiling"
)

owsa_param_specs$P2_ceiling <- list(
  category = "delivery",
  param_path = c("delivery", "P2_ceiling"),
  base = 4800,
  distribution = "uniform",
  dist_params = list(min = 4300, max = 5300),
  low = 4300,
  high = 5300,
  description = "Priority 2 productivity ceiling"
)

owsa_param_specs$opto_increase_rate <- list(
  category = "delivery",
  param_path = c("delivery", "opto_increase_rate"),
  base = 0.10,
  distribution = "uniform",
  dist_params = list(min = 0.075, max = 0.125),
  low = 0.075,
  high = 0.125,
  description = "Optometrist annual increase rate",
  derived = list(
    param = "ophth_growth",
    path = c("delivery", "ophth_growth"),
    formula = "0.5 * value"
  )
)

owsa_param_specs$chw_per_pop40 <- list(
  category = "delivery",
  param_path = c("delivery", "chw_per_pop40"),
  base = 10000,
  distribution = "uniform",
  dist_params = list(min = 7500, max = 12500),
  low = 7500,
  high = 12500,
  description = "Population per CHW (40+ adults)"
)

# =============================================================================
#                    BENEFIT PARAMETERS (13)
# =============================================================================

owsa_param_specs$emp_inc <- list(
  category = "benefits",
  param_path = c("benefits", "emp_inc"),
  base = 0.302,
  distribution = "uniform",
  dist_params = list(min = 0.195, max = 0.435),
  low = 0.195,
  high = 0.435,
  description = "Employment increase effect"
)

# prod_inc: beta(5.525, 49.725) - mean ~0.10
owsa_param_specs$prod_inc <- list(
  category = "benefits",
  param_path = c("benefits", "prod_inc"),
  base = 0.10,
  distribution = "beta",
  dist_params = list(shape1 = 5.525, shape2 = 49.725),
  low = qbeta(0.025, 5.525, 49.725),   # 95% CI: 2.5th percentile
  high = qbeta(0.975, 5.525, 49.725),  # 95% CI: 97.5th percentile
  description = "Productivity increase effect"
)

owsa_param_specs$msviCG_inc <- list(
  category = "benefits",
  param_path = c("benefits", "msviCG_inc"),
  base = 0.05,
  distribution = "uniform",
  dist_params = list(min = 0.025, max = 0.075),
  low = 0.025,
  high = 0.075,
  description = "MSVI caregiving reduction",
  derived = list(
    param = "blindCG_inc",
    path = c("benefits", "blindCG_inc"),
    formula = "2 * value"
  )
)

# LL_impact_ITT: normal(0.106, 0.030), truncated at 0.01
owsa_param_specs$LL_impact_ITT <- list(
  category = "benefits",
  param_path = c("benefits", "LL_impact_ITT"),
  base = 0.106,
  distribution = "normal",
  dist_params = list(mean = 0.106, sd = 0.030, min = 0.01),
  low = max(0.01, qnorm(0.025, 0.106, 0.030)),   # 95% CI with truncation
  high = qnorm(0.975, 0.106, 0.030),              # 95% CI: 97.5th percentile
  description = "Learning impact ITT effect"
)

# dep_prev: beta(35.9, 107.8) - mean ~0.25
owsa_param_specs$dep_prev <- list(
  category = "benefits",
  param_path = c("benefits", "dep_prev"),
  base = 0.25,
  distribution = "beta",
  dist_params = list(shape1 = 35.9, shape2 = 107.8),
  low = qbeta(0.025, 35.9, 107.8),   # 95% CI
  high = qbeta(0.975, 35.9, 107.8),  # 95% CI
  description = "Depression prevalence"
)

# dep_red: beta(5.2, 20.8) - mean ~0.20
owsa_param_specs$dep_red <- list(
  category = "benefits",
  param_path = c("benefits", "dep_red"),
  base = 0.20,
  distribution = "beta",
  dist_params = list(shape1 = 5.2, shape2 = 20.8),
  low = qbeta(0.025, 5.2, 20.8),   # 95% CI
  high = qbeta(0.975, 5.2, 20.8),  # 95% CI
  description = "Depression reduction effect"
)

# RR_drivers: lognormal(log(1.46), 0.101)
owsa_param_specs$RR_drivers <- list(
  category = "benefits",
  param_path = c("benefits", "RR_drivers"),
  base = 1.46,
  distribution = "lognormal",
  dist_params = list(meanlog = log(1.46), sdlog = 0.101),
  low = qlnorm(0.025, log(1.46), 0.101),   # 95% CI
  high = qlnorm(0.975, log(1.46), 0.101),  # 95% CI
  description = "Relative risk for drivers with VI"
)

# comm_driv_prev: beta(0.82, 5.40) - mean ~0.132
owsa_param_specs$comm_driv_prev <- list(
  category = "benefits",
  param_path = c("benefits", "comm_driv_prev"),
  base = 0.132,
  distribution = "beta",
  dist_params = list(shape1 = 0.82, shape2 = 5.40),
  low = qbeta(0.025, 0.82, 5.40),   # 95% CI
  high = qbeta(0.975, 0.82, 5.40),  # 95% CI
  description = "Commercial driver prevalence"
)

# obs_rr1: lognormal(log(1.29), 0.04)
owsa_param_specs$obs_rr1 <- list(
  category = "benefits",
  param_path = c("benefits", "obs_rr1"),
  base = 1.29,
  distribution = "lognormal",
  dist_params = list(meanlog = log(1.29), sdlog = 0.04),
  low = qlnorm(0.025, log(1.29), 0.04),   # 95% CI
  high = qlnorm(0.975, log(1.29), 0.04),  # 95% CI
  description = "Fall mortality RR - mild VI"
)

# obs_rr2: lognormal(log(1.43), 0.08)
owsa_param_specs$obs_rr2 <- list(
  category = "benefits",
  param_path = c("benefits", "obs_rr2"),
  base = 1.43,
  distribution = "lognormal",
  dist_params = list(meanlog = log(1.43), sdlog = 0.08),
  low = qlnorm(0.025, log(1.43), 0.08),   # 95% CI
  high = qlnorm(0.975, log(1.43), 0.08),  # 95% CI
  description = "Fall mortality RR - moderate VI"
)

# obs_rr3: lognormal(log(1.89), 0.14)
owsa_param_specs$obs_rr3 <- list(
  category = "benefits",
  param_path = c("benefits", "obs_rr3"),
  base = 1.89,
  distribution = "lognormal",
  dist_params = list(meanlog = log(1.89), sdlog = 0.14),
  low = qlnorm(0.025, log(1.89), 0.14),   # 95% CI
  high = qlnorm(0.975, log(1.89), 0.14),  # 95% CI
  description = "Fall mortality RR - severe VI"
)

# =============================================================================
#                    PLATFORM PARAMETERS: CHW_ref (14)
# =============================================================================

# Referral success parameters
owsa_param_specs$ref_success_CHW_ref_P1_Cat <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "ref_success",
  filter_condition = list(priority_group = "priority_1", condition = "Cataract"),
  base = 0.60,
  distribution = "uniform",
  dist_params = list(min = 0.40, max = 0.80),
  low = 0.40,
  high = 0.80,
  description = "CHW_ref referral success - P1 Cataract"
)

owsa_param_specs$ref_success_CHW_ref_child_P1_RE <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "ref_success",
  filter_condition = list(type_2 = "5 to 14", priority_group = "priority_1",
                          condition = "Refractive disorders"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_ref referral success - child P1 RE"
)

owsa_param_specs$ref_success_CHW_ref_adult_P1_RE <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "ref_success",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_1",
                          condition = "Refractive disorders"),
  base = 0.80,
  distribution = "uniform",
  dist_params = list(min = 0.60, max = 1.00),
  low = 0.60,
  high = 1.00,
  description = "CHW_ref referral success - adult P1 RE"
)

owsa_param_specs$ref_success_CHW_ref_child_P1_NVL <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "ref_success",
  filter_condition = list(type_2 = "5 to 14", priority_group = "priority_1",
                          condition = "Near vision loss"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_ref referral success - child P1 NVL"
)

# Uptake parameters
owsa_param_specs$uptake_CHW_ref_child_RE_NVL <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14",
                          condition = c("Refractive disorders", "Near vision loss")),
  base = 0.40,
  distribution = "uniform",
  dist_params = list(min = 0.25, max = 0.55),
  low = 0.25,
  high = 0.55,
  description = "CHW_ref uptake - child RE/NVL"
)

owsa_param_specs$uptake_CHW_ref_child_P1_Cat <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14", priority_group = "priority_1",
                          condition = "Cataract"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_ref uptake - child P1 Cataract"
)

owsa_param_specs$uptake_CHW_ref_child_P2_Cat <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14", priority_group = "priority_2",
                          condition = "Cataract"),
  base = 0.50,
  distribution = "uniform",
  dist_params = list(min = 0.35, max = 0.65),
  low = 0.35,
  high = 0.65,
  description = "CHW_ref uptake - child P2 Cataract"
)

owsa_param_specs$uptake_CHW_ref_adult_P1_RE <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_1",
                          condition = "Refractive disorders"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.20, max = 0.40),
  low = 0.20,
  high = 0.40,
  description = "CHW_ref uptake - adult P1 RE"
)

owsa_param_specs$uptake_CHW_ref_adult_P2_RE <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_2",
                          condition = "Refractive disorders"),
  base = 0.65,
  distribution = "uniform",
  dist_params = list(min = 0.50, max = 0.80),
  low = 0.50,
  high = 0.80,
  description = "CHW_ref uptake - adult P2 RE"
)

owsa_param_specs$uptake_CHW_ref_adult_P1_NVL <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_1",
                          condition = "Near vision loss"),
  base = 0.25,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.35),
  low = 0.15,
  high = 0.35,
  description = "CHW_ref uptake - adult P1 NVL"
)

owsa_param_specs$uptake_CHW_ref_adult_P2_NVL <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_2",
                          condition = "Near vision loss"),
  base = 0.65,
  distribution = "uniform",
  dist_params = list(min = 0.50, max = 0.80),
  low = 0.50,
  high = 0.80,
  description = "CHW_ref uptake - adult P2 NVL"
)

owsa_param_specs$uptake_CHW_ref_adult_P1_Cat <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_1",
                          condition = "Cataract"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_ref uptake - adult P1 Cataract"
)

owsa_param_specs$uptake_CHW_ref_adult_P2_Cat <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          priority_group = "priority_2",
                          condition = "Cataract"),
  base = 0.50,
  distribution = "uniform",
  dist_params = list(min = 0.35, max = 0.65),
  low = 0.35,
  high = 0.65,
  description = "CHW_ref uptake - adult P2 Cataract"
)

# Quality factors
owsa_param_specs$quality_factor_CHW_ref_RE_NVL <- list(
  category = "platform_CHW_ref",
  param_path = c("platform", "CHW_ref"),
  platform_param = "quality_factor",
  filter_condition = list(condition = c("Refractive disorders", "Near vision loss")),
  base = 0.90,
  distribution = "beta",
  dist_params = list(shape1 = 81, shape2 = 9),
  low = qbeta(0.025, 81, 9),   # 95% CI
  high = qbeta(0.975, 81, 9),  # 95% CI
  description = "CHW_ref quality factor - RE/NVL"
)

# =============================================================================
#                    PLATFORM PARAMETERS: CHW_NR (9)
# =============================================================================

owsa_param_specs$ref_success_CHW_NR_child <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "ref_success",
  filter_condition = list(type_2 = "5 to 14"),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_NR referral success - children"
)

owsa_param_specs$ref_success_CHW_NR_adult_RE_Cat <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "ref_success",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          condition = c("Refractive disorders", "Cataract")),
  base = 0.30,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.45),
  low = 0.15,
  high = 0.45,
  description = "CHW_NR referral success - adult RE/Cat"
)

owsa_param_specs$uptake_CHW_NR_child_RE_NVL <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14",
                          condition = c("Refractive disorders", "Near vision loss")),
  base = 0.40,
  distribution = "uniform",
  dist_params = list(min = 0.25, max = 0.55),
  low = 0.25,
  high = 0.55,
  description = "CHW_NR uptake - child RE/NVL"
)

owsa_param_specs$uptake_CHW_NR_child_Cat <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14", condition = "Cataract"),
  base = 0.60,
  distribution = "uniform",
  dist_params = list(min = 0.40, max = 0.80),
  low = 0.40,
  high = 0.80,
  description = "CHW_NR uptake - child Cataract"
)

owsa_param_specs$uptake_CHW_NR_adult_RE <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          condition = "Refractive disorders"),
  base = 0.80,
  distribution = "uniform",
  dist_params = list(min = 0.60, max = 1.00),
  low = 0.60,
  high = 1.00,
  description = "CHW_NR uptake - adult RE"
)

owsa_param_specs$uptake_CHW_NR_adult_P1_NVL <- list(
  category = "platform_CHW_NR",
  # Scalar held outside the platform tibble (priority-specific; applied by the
  # model at join time). No platform_param => routed to modify_scalar_param.
  param_path = c("CHW_NR_NVL_uptake", "adult_P1"),
  base = 0.24,
  distribution = "uniform",
  dist_params = list(min = 0.15, max = 0.35),
  low = 0.15,
  high = 0.35,
  description = "CHW_NR uptake - adult P1 NVL"
)

owsa_param_specs$uptake_CHW_NR_adult_P2_NVL <- list(
  category = "platform_CHW_NR",
  param_path = c("CHW_NR_NVL_uptake", "adult_P2"),
  base = 0.65,
  distribution = "uniform",
  dist_params = list(min = 0.50, max = 0.80),
  low = 0.50,
  high = 0.80,
  description = "CHW_NR uptake - adult P2 NVL"
)

owsa_param_specs$uptake_CHW_NR_adult_Cat <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          condition = "Cataract"),
  base = 0.60,
  distribution = "uniform",
  dist_params = list(min = 0.40, max = 0.80),
  low = 0.40,
  high = 0.80,
  description = "CHW_NR uptake - adult Cataract"
)

owsa_param_specs$quality_factor_CHW_NR_RE_NVL <- list(
  category = "platform_CHW_NR",
  param_path = c("platform", "CHW_NR"),
  platform_param = "quality_factor",
  filter_condition = list(condition = c("Refractive disorders", "Near vision loss")),
  base = 0.90,
  distribution = "beta",
  dist_params = list(shape1 = 81, shape2 = 9),
  low = qbeta(0.025, 81, 9),   # 95% CI
  high = qbeta(0.975, 81, 9),  # 95% CI
  description = "CHW_NR quality factor - RE/NVL"
)

# =============================================================================
#                    PLATFORM PARAMETERS: VC (5)
# =============================================================================

owsa_param_specs$uptake_VC_child_RE_NVL <- list(
  category = "platform_VC",
  param_path = c("platform", "VC"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14",
                          condition = c("Refractive disorders", "Near vision loss")),
  base = 0.40,
  distribution = "uniform",
  dist_params = list(min = 0.25, max = 0.55),
  low = 0.25,
  high = 0.55,
  description = "VC uptake - child RE/NVL"
)

owsa_param_specs$uptake_VC_child_Cat <- list(
  category = "platform_VC",
  param_path = c("platform", "VC"),
  platform_param = "uptake",
  filter_condition = list(type_2 = "5 to 14", condition = "Cataract"),
  base = 0.50,
  distribution = "uniform",
  dist_params = list(min = 0.35, max = 0.65),
  low = 0.35,
  high = 0.65,
  description = "VC uptake - child Cataract"
)

owsa_param_specs$uptake_VC_adult_RE_NVL <- list(
  category = "platform_VC",
  param_path = c("platform", "VC"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          condition = c("Refractive disorders", "Near vision loss")),
  base = 0.65,
  distribution = "uniform",
  dist_params = list(min = 0.50, max = 0.80),
  low = 0.50,
  high = 0.80,
  description = "VC uptake - adult RE/NVL"
)

owsa_param_specs$uptake_VC_adult_Cat <- list(
  category = "platform_VC",
  param_path = c("platform", "VC"),
  platform_param = "uptake",
  filter_condition = list(type_2 = c("15 to 39", "40 to 64", "65 plus"),
                          condition = "Cataract"),
  base = 0.50,
  distribution = "uniform",
  dist_params = list(min = 0.35, max = 0.65),
  low = 0.35,
  high = 0.65,
  description = "VC uptake - adult Cataract"
)

owsa_param_specs$quality_factor_VC_RE_NVL <- list(
  category = "platform_VC",
  param_path = c("platform", "VC"),
  platform_param = "quality_factor",
  filter_condition = list(condition = c("Refractive disorders", "Near vision loss")),
  base = 0.90,
  distribution = "beta",
  dist_params = list(shape1 = 81, shape2 = 9),
  low = qbeta(0.025, 81, 9),   # 95% CI
  high = qbeta(0.975, 81, 9),  # 95% CI
  description = "VC quality factor - RE/NVL"
)

# =============================================================================
#                    SPECIAL PARAMETERS (Unit Costs & Education Returns)
# =============================================================================

owsa_param_specs$unit_cost_multiplier <- list(
  category = "special",
  param_path = c("costing", "unit_cost_multiplier"),
  base = 1.00,
  distribution = "scalar_multiplier",
  dist_params = list(min = 0.50, max = 1.50),
  low = 0.50,
  high = 1.50,
  description = "Unit cost multiplier (all services)"
)

owsa_param_specs$edu_return_multiplier <- list(
  category = "special",
  param_path = c("benefits", "edu_return_multiplier"),
  base = 1.00,
  distribution = "scalar_multiplier",
  dist_params = list(min = 0.70, max = 1.30),
  low = 0.70,
  high = 1.30,
  description = "Education return multiplier (all countries)"
)

# =============================================================================
#                    CONVERSION TO DATAFRAME
# =============================================================================

# Convert parameter specifications to dataframe for easy iteration
specs_to_dataframe <- function(specs = owsa_param_specs) {

  df <- data.frame(
    param_name = character(),
    category = character(),
    base = numeric(),
    low = numeric(),
    high = numeric(),
    distribution = character(),
    description = character(),
    stringsAsFactors = FALSE
  )

  for (name in names(specs)) {
    spec <- specs[[name]]
    df <- rbind(df, data.frame(
      param_name = name,
      category = spec$category,
      base = spec$base,
      low = spec$low,
      high = spec$high,
      distribution = spec$distribution,
      description = spec$description,
      stringsAsFactors = FALSE
    ))
  }

  return(df)
}

# Create summary dataframe
owsa_param_df <- specs_to_dataframe(owsa_param_specs)

# =============================================================================
# PART 2: MODEL ITERATION FUNCTIONS
# =============================================================================

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(stringr)
library(ggplot2)
library(writexl)

# =============================================================================
#                    PARAMETER MODIFICATION FUNCTIONS
# =============================================================================

# Create a deep copy of the params object
deep_copy_params <- function(params) {
  # Use rapply to recursively copy all elements
  params_copy <- rapply(params, function(x) x, how = "replace")
  return(params_copy)
}

# Modify a single scalar parameter in the params object

modify_scalar_param <- function(params, spec, new_value) {

  # Create deep copy
  new_params <- deep_copy_params(params)

  # Get the path to the parameter
  path <- spec$param_path

  if (length(path) == 2) {
    # Simple nested parameter
    new_params[[path[1]]][[path[2]]] <- new_value

  } else if (length(path) == 3) {
    # Deeper nesting
    new_params[[path[1]]][[path[2]]][[path[3]]] <- new_value
  }

  # Handle derived parameters if specified
  if (!is.null(spec$derived)) {
    derived <- spec$derived
    derived_path <- derived$path

    # Apply the formula to calculate derived value
    derived_value <- switch(derived$formula,
      "2 * value" = 2 * new_value,
      "0.5 * value" = 0.5 * new_value,
      new_value  # Default: same value
    )

    if (length(derived_path) == 2) {
      new_params[[derived_path[1]]][[derived_path[2]]] <- derived_value
    } else if (length(derived_path) == 3) {
      new_params[[derived_path[1]]][[derived_path[2]]][[derived_path[3]]] <- derived_value
    }
  }

  return(new_params)
}

# Modify a platform parameter (CHW_ref, CHW_NR, or VC)

# Platform parameters are stored in tibbles and need special handling

modify_platform_param <- function(params, spec, new_value) {

  # Create deep copy
  new_params <- deep_copy_params(params)

  # Get the platform (CHW_ref, CHW_NR, or VC)
  platform_name <- spec$param_path[2]
  param_name <- spec$platform_param
  filter_cond <- spec$filter_condition

  # Get the platform tibble
  platform_df <- new_params$platform[[platform_name]]

  # Build the filter condition dynamically
  for (filter_var in names(filter_cond)) {
    filter_values <- filter_cond[[filter_var]]

    # Apply filter based on the variable
    if (filter_var == "type_2") {
      platform_df <- platform_df %>%
        mutate(
          !!param_name := ifelse(type_2 %in% filter_values,
                                  new_value, !!sym(param_name))
        )
    } else if (filter_var == "condition") {
      platform_df <- platform_df %>%
        mutate(
          !!param_name := ifelse(condition %in% filter_values,
                                  new_value, !!sym(param_name))
        )
    } else if (filter_var == "priority_group") {
      platform_df <- platform_df %>%
        mutate(
          !!param_name := ifelse(priority_group %in% filter_values,
                                  new_value, !!sym(param_name))
        )
    }
  }

  if (length(filter_cond) > 1) {
    # Rebuild the platform tibble with precise filtering
    platform_df <- new_params$platform[[platform_name]]

    mask <- rep(TRUE, nrow(platform_df))

    for (filter_var in names(filter_cond)) {
      filter_values <- filter_cond[[filter_var]]
      mask <- mask & (platform_df[[filter_var]] %in% filter_values)
    }

    platform_df[[param_name]][mask] <- new_value
  }

  # Update the params object
  new_params$platform[[platform_name]] <- platform_df

  return(new_params)
}

# Apply unit cost multiplier to the model
# This stores the multiplier in params (used during cost calculations)
apply_unit_cost_multiplier <- function(params, multiplier) {

  new_params <- deep_copy_params(params)

  # Store the multiplier in costing parameters
  new_params$costing$unit_cost_multiplier <- multiplier

  return(new_params)
}

# Apply education return multiplier
# This stores the multiplier in params (used during edu benefit calculations)
apply_edu_return_multiplier <- function(params, multiplier) {

  new_params <- deep_copy_params(params)

  # Store the multiplier in benefits parameters
  new_params$benefits$edu_return_multiplier <- multiplier

  return(new_params)
}

# Master function to modify any parameter
# Routes to the appropriate modification function based on parameter type
modify_single_param <- function(params, param_name, new_value, owsa_specs) {

  spec <- owsa_specs[[param_name]]

  if (is.null(spec)) {
    warning(sprintf("Parameter '%s' not found in specifications.", param_name))
    return(params)
  }

  # Determine parameter type and route accordingly
  if (spec$category %in% c("costing", "delivery", "benefits")) {
    # Standard scalar parameter
    return(modify_scalar_param(params, spec, new_value))

  } else if (startsWith(spec$category, "platform_")) {
    if (is.null(spec$platform_param)) {
      # Platform-related scalar held outside the platform tibble (adult NVL
      # uptake for CHW_NR lives in params$CHW_NR_NVL_uptake)
      return(modify_scalar_param(params, spec, new_value))
    }
    # Platform parameter stored in the platform tibble (CHW_ref, CHW_NR, VC)
    return(modify_platform_param(params, spec, new_value))

  } else if (param_name == "unit_cost_multiplier") {
    return(apply_unit_cost_multiplier(params, new_value))

  } else if (param_name == "edu_return_multiplier") {
    return(apply_edu_return_multiplier(params, new_value))

  } else {
    warning(sprintf("Unknown parameter category: %s", spec$category))
    return(params)
  }
}

# =============================================================================
#                    MODEL ITERATION FUNCTION
# =============================================================================

# Run a single model iteration and extract key outputs
# This function sources / executes the main model code with modified parameters
run_model_iteration <- function(params, static_data, iter_id, config) {

  # Set up environment for model execution
  PSA_SKIP_DATA_LOADING <<- TRUE

  # Export static data to global environment (model expects these)
  for (name in names(static_data)) {
    assign(name, static_data[[name]], envir = .GlobalEnv)
  }

  # Export params to global environment
  assign("params", params, envir = .GlobalEnv)

  # Handle unit cost multiplier if set
  if (!is.null(params$costing$unit_cost_multiplier)) {
    # Apply multiplier to unit cost data
    if (exists("df_wide_UC", envir = .GlobalEnv)) {
      df_wide_UC_orig <- get("df_wide_UC", envir = .GlobalEnv)
      df_wide_UC_modified <- df_wide_UC_orig %>%
        mutate(across(starts_with("total_UC_"),
                      ~ .x * params$costing$unit_cost_multiplier))
      assign("df_wide_UC", df_wide_UC_modified, envir = .GlobalEnv)
    }
  }

  # Handle education return multiplier if set
  if (!is.null(params$benefits$edu_return_multiplier)) {
    # Apply multiplier to education return data
    if (exists("df_educ", envir = .GlobalEnv)) {
      df_educ_orig <- get("df_educ", envir = .GlobalEnv)
      df_educ_modified <- df_educ_orig %>%
        mutate(across(c(edu_return_prim, edu_return_sec),
                      ~ .x * params$benefits$edu_return_multiplier))
      assign("df_educ", df_educ_modified, envir = .GlobalEnv)
    }
  }

  # Source and run the model
  tryCatch({
    source(config$model_file, local = FALSE)
  }, error = function(e) {
    warning(sprintf("Error in iteration %s: %s", iter_id, e$message))
    return(NULL)
  })

  # Extract outputs from global environment
  results <- extract_model_outputs(iter_id)

  return(results)
}

# Extract key outputs from the model run
extract_model_outputs <- function(iter_id) {

  # Get results from global environment
  if (!exists("full_BCA_results", envir = .GlobalEnv)) {
    warning("full_BCA_results not found in global environment")
    return(NULL)
  }

  full_BCA_results <- get("full_BCA_results", envir = .GlobalEnv)

  # Calculate aggregate outputs
  total_benefit <- sum(full_BCA_results$total_benefit, na.rm = TRUE)
  total_cost    <- sum(full_BCA_results$total_cost,    na.rm = TRUE)
  BCR           <- total_benefit / total_cost

  emp_gain  <- sum(full_BCA_results$emp_gain,  na.rm = TRUE)
  prod_gain <- sum(full_BCA_results$prod_gain, na.rm = TRUE)
  care_gain <- sum(full_BCA_results$care_gain, na.rm = TRUE)
  edu_gain  <- sum(full_BCA_results$edu_gain,  na.rm = TRUE)

  # Prevalence reduction calculations
  VI_prev_reduction <- NA
  if (exists("df_model_country", envir = .GlobalEnv)) {
    df_model_country <- get("df_model_country", envir = .GlobalEnv)

    # Calculate baseline and intervention prevalence
    if ("CF_tot_VI_30" %in% names(df_model_country) &&
        "ICP_tot_vi_30" %in% names(df_model_country)) {
      VI_BL_30 <- sum(df_model_country$CF_tot_VI_30,  na.rm = TRUE)
      VI_IC_30 <- sum(df_model_country$ICP_tot_vi_30, na.rm = TRUE)
      VI_prev_reduction <- (VI_BL_30 - VI_IC_30) / VI_BL_30
    }
  }

  # Non-monetized outcomes
  depression_averted <- NA
  if (exists("df_depression", envir = .GlobalEnv)) {
    df_depression <- get("df_depression", envir = .GlobalEnv)
    if ("VI_dep_30" %in% names(df_depression)) {
      depression_averted <- sum(df_depression$VI_dep_30, na.rm = TRUE)
    }
  }

  traffic_deaths_averted   <- NA
  traffic_injuries_averted <- NA
  if (exists("df_road_PAF_results", envir = .GlobalEnv)) {
    df_road <- get("df_road_PAF_results", envir = .GlobalEnv)
    if ("att_tot" %in% names(df_road)) {
      traffic_deaths_averted <- sum(df_road$att_tot, na.rm = TRUE)
    }
    if ("att_inj_tot" %in% names(df_road)) {
      traffic_injuries_averted <- sum(df_road$att_inj_tot, na.rm = TRUE)
    }
  }

  # Compile results
  results <- list(
    iter_id = iter_id,

    # Primary outcomes
    BCR           = BCR,
    total_benefit = total_benefit,
    total_cost    = total_cost,

    # Benefit components
    emp_gain  = emp_gain,
    prod_gain = prod_gain,
    care_gain = care_gain,
    edu_gain  = edu_gain,

    # Prevalence
    VI_prev_reduction = VI_prev_reduction,

    # Non-monetized (for reference)
    depression_averted       = depression_averted,
    traffic_deaths_averted   = traffic_deaths_averted,
    traffic_injuries_averted = traffic_injuries_averted
  )

  return(results)
}

# Simplified model run for OWSA
# This is a wrapper that handles all the setup for a single OWSA iteration
run_owsa_iteration <- function(params_modified, static_data, iter_id,
                                model_file) {

  config <- list(model_file = model_file)
  return(run_model_iteration(params_modified, static_data, iter_id, config))
}

# =============================================================================
#                    DATA LOADING FUNCTION
# =============================================================================

# Load all static data files once for efficiency
load_static_data <- function(data_dir) {


  old_wd <- getwd()
  on.exit(setwd(old_wd))
  setwd(data_dir)

  static_data <- list()

  # -------------------- Prevalence Data --------------------

  static_data$df_env1     <- read_excel("env_EA_OC_ME_AF.xlsx")
  static_data$df_env2     <- read_excel("env_EU_HI_LAC_SA.xlsx")
  static_data$df_cause1   <- read_excel("cause_EA_OC_ME_AF.xlsx")
  static_data$df_cause2   <- read_excel("cause_EU_HI_LAC_SA.xlsx")
  static_data$df_causereg <- read_excel("cause_region.xlsx")

  # -------------------- Classification Data --------------------
  static_data$df_classification <- read_excel("country_classifications.xlsx")
  static_data$country_IDs       <- read_excel("country_codes.xlsx")

  # -------------------- GNI Data --------------------
  static_data$df_GNIpc_PPP <- read_excel("WDI_GNIpc_countries_PPPcurrent.xlsx")
  static_data$df_GNIpc_USD <- read_excel("WDI_GNIpc_countries_AtlasCurrentUSD.xlsx")
  static_data$df_GNI_23    <- read_excel("GNI_23_WDI.xlsx")
  static_data$df_proj_GNI  <- read_excel("growth_proj_SSP.xlsx")

  # -------------------- GDP Data --------------------
  static_data$df_GDPpc_PPP <- read_excel("GDPpc_PPP_WDI.xlsx")
  static_data$df_GDPpc_USD <- read_excel("GDPpc_USD_WDI.xlsx")
  static_data$df_GDPpc_LCU <- read_excel("GDPpc_LCU_WDI.xlsx")
  static_data$df_GDP_PPP   <- read_excel("GDP_PPP_WDI.xlsx")
  static_data$df_GDP_USD   <- read_excel("GDP_USD_WDI.xlsx")
  static_data$df_GDP_LCU   <- read_excel("GDP_LCU_WDI.xlsx")

  # -------------------- Employment Data --------------------
  static_data$df_EPR <- read_excel("EPR_15plus_ILO_10yr.xlsx")

  # -------------------- Population Data --------------------
  static_data$df_pop_perc    <- read_excel("population_percentages_WDI.xlsx")
  static_data$df_pop_1yr     <- read_excel("population_1yr_UN.xlsx")
  static_data$df_life_exp    <- read_excel("life_expectancy_UN.xlsx")
  static_data$df_pop_30_wide <- read_excel("UN_pop_30.xlsx")
  static_data$df_pop_29_wide <- read_excel("UN_pop_29.xlsx")
  static_data$df_pop_28_wide <- read_excel("UN_pop_28.xlsx")
  static_data$df_pop_27_wide <- read_excel("UN_pop_27.xlsx")
  static_data$df_pop_26_wide <- read_excel("UN_pop_26.xlsx")
  static_data$df_pop_25_wide <- read_excel("UN_pop_25.xlsx")

  # -------------------- GBD Mortality Data --------------------
  static_data$df_allcause_mort_n    <- read_excel("allcause_mort_n.xlsx")
  static_data$df_allcause_mort_rate <- read_excel("allcause_mort_rate.xlsx")

  # -------------------- Visual Impairment Data --------------------
  static_data$df_VI_20_n        <- read_excel("VI_prev_2020_n.xlsx")
  static_data$df_VI_20_rate     <- read_excel("VI_prev_2020_rate.xlsx")
  static_data$df_VI_20_tot_n    <- read_excel("VI_totprev_20_n.xlsx")
  static_data$df_VI_20_tot_rate <- read_excel("VI_totprev_20_rate.xlsx")
  static_data$df_VI_comb_prev_n <- read_excel("VI_comb_prev_20_n.xlsx")
  static_data$df_VI_comb_tot_n  <- read_excel("VI_comb_totprev_20_n.xlsx")

  # -------------------- Traffic/Road Data --------------------
  static_data$df_road_mort_n         <- read_excel("road_mort_n_all.xlsx")
  static_data$df_road_mort_rate      <- read_excel("road_mort_rate.xlsx")
  static_data$df_road_incidence_n    <- read_excel("road_incidence_n.xlsx")
  static_data$df_road_incidence_rate <- read_excel("road_incidence_rate.xlsx")
  static_data$df_traffic_mort        <- read_excel("traffic_mortality_per100K_WHO.xls")
  static_data$df_driver_prev_SR      <- read_excel("SR_VI_prev_extraction.xlsx")
  static_data$df_GBD_prev_male_SR    <- read_excel("VI_prev_rate_m_SR.xlsx")
  static_data$df_21_driverprev       <- read_excel("driverprev_IND_IRN_NGR.xlsx")
  static_data$df_avg_driverprev      <- read_excel("avg_driverprev.xlsx")
  static_data$df_road_mort_cause     <- read_excel("road_cause.xlsx")
  static_data$df_road_occ_risk       <- read_excel("road_occ_risk.xlsx")
  static_data$df_inj_ratio           <- read_excel("inj_ratio.xlsx")

  # -------------------- Education Data --------------------
  static_data$df_enr          <- read_csv("enroll_rates.csv", show_col_types = FALSE)
  static_data$df_educ         <- read_csv("edu_return.csv", show_col_types = FALSE)
  static_data$df_edu_return_sd <- read_excel("edu_return_sd.xlsx")  # For PSA variation
  static_data$df_prim_sec_inc <- read_excel("disc_prim_sec_rates.xlsx")
  static_data$df_envsev_5_19  <- read_excel("env_edu_5_19.xlsx")
  static_data$df_envsev_0_4   <- read_excel("env_edu_0_4.xlsx")

  # -------------------- eCSC/eREC Data --------------------
  static_data$df_eREC_full      <- read_excel("eREC_table_updated.xlsx")
  static_data$eCSC_region_QG    <- read_xlsx("eCSC_quality_gap_26.xlsx")

  # -------------------- Vision Atlas Data --------------------
  static_data$df_ophth <- read_excel("32_Ophthalmologists.xlsx")
  static_data$df_opto  <- read_excel("33_Optometrists.xlsx")
  static_data$df_CSR   <- read_excel("47_surgical_rate.xlsx")

  # -------------------- Life Expectancy Data --------------------
  static_data$df_life_exp_60 <- read_xlsx("life_exp_60.xlsx")

  # -------------------- Costing Data --------------------
  static_data$df_UC_raw         <- read_excel("master_UC.xlsx")
  static_data$df_opto_training  <- read_excel("opto_training_cost.xlsx")
  static_data$df_ophth_edu_cost <- read_excel("ophth_edu_cost.xlsx")

  # -------------------- WHO-CHOICE Data for Unit Cost PSA --------------------
  static_data$df_WHOC_nobed    <- read_csv("WHOC_health_centre_nobed.csv", show_col_types = FALSE)
  static_data$df_WHOC_withbed  <- read_csv("WHOC_health_centre_withbed.csv", show_col_types = FALSE)
  static_data$df_WHOC_tertiary <- read_csv("WHOC_tertiary.csv", show_col_types = FALSE)

  return(static_data)
}

# =============================================================================
# PART 3: OWSA ORCHESTRATION
# =============================================================================

library(parallel)
library(doParallel)
library(foreach)

# =============================================================================
#                    PARALLEL ITERATION FUNCTION
# =============================================================================

# Run a single OWSA iteration (designed for parallel execution)

run_single_iteration <- function(iter_spec, baseline_params, static_data,
                                  owsa_specs, model_file) {

  param_name <- iter_spec$param_name
  new_value  <- iter_spec$value
  iter_id    <- iter_spec$iter_id

  # Modify parameter
  if (param_name == "unit_cost_multiplier") {
    params_modified <- apply_unit_cost_multiplier(baseline_params, new_value)
  } else if (param_name == "edu_return_multiplier") {
    params_modified <- apply_edu_return_multiplier(baseline_params, new_value)
  } else {
    params_modified <- modify_single_param(baseline_params, param_name,
                                            new_value, owsa_specs)
  }

  # Set up environment
  PSA_SKIP_DATA_LOADING <<- TRUE

  # Export static data to global environment
  for (name in names(static_data)) {
    assign(name, static_data[[name]], envir = .GlobalEnv)
  }

  # Export params
  assign("params", params_modified, envir = .GlobalEnv)

  # Handle unit cost multiplier
  if (!is.null(params_modified$costing$unit_cost_multiplier)) {
    multiplier <- params_modified$costing$unit_cost_multiplier
    if (exists("df_UC_raw", envir = .GlobalEnv)) {
      df_UC_raw_modified <- get("df_UC_raw", envir = .GlobalEnv)
      df_UC_raw_modified$total_UC_NO <- df_UC_raw_modified$total_UC_NO * multiplier
      assign("df_UC_raw", df_UC_raw_modified, envir = .GlobalEnv)
    }
  }

  # Handle education return multiplier
  if (!is.null(params_modified$benefits$edu_return_multiplier)) {
    multiplier <- params_modified$benefits$edu_return_multiplier
    if (exists("df_educ", envir = .GlobalEnv)) {
      df_educ_modified <- get("df_educ", envir = .GlobalEnv)
      if ("edu_return" %in% names(df_educ_modified)) {
        df_educ_modified$edu_return <- df_educ_modified$edu_return * multiplier
      }
      assign("df_educ", df_educ_modified, envir = .GlobalEnv)
    }
  }

  # Run model
  tryCatch({
    source(model_file, local = FALSE)

    # Extract results
    results <- extract_model_outputs(iter_id)
    return(results)

  }, error = function(e) {
    warning(sprintf("Error in iteration %s: %s", iter_id, e$message))
    return(list(
      iter_id = iter_id,
      error = TRUE,
      error_message = e$message
    ))
  })
}

# =============================================================================
#                    MAIN OWSA FUNCTION (PARALLEL)
# =============================================================================

# Run complete One-Way Sensitivity Analysis with parallel processing
run_owsa <- function(config = NULL, owsa_specs = NULL,
                      baseline_params = NULL, static_data = NULL) {

  # Load configuration if not provided
  if (is.null(config)) {
    config <- owsa_config
  }

  # Load parameter specs if not provided
  if (is.null(owsa_specs)) {
    owsa_specs <- owsa_param_specs
  }

  owsa_dir <- config$owsa_dir

  # ---------------------------------------------------------------------------
  # STEP 1: Load Static Data
  # ---------------------------------------------------------------------------

  if (is.null(static_data)) {
    static_data <- load_static_data(config$data_dir)
  }

  # ---------------------------------------------------------------------------
  # STEP 2: Get Baseline Parameters and Run Baseline
  # ---------------------------------------------------------------------------

  if (is.null(baseline_params)) {
    # Clear existing params
    if (exists("params", envir = .GlobalEnv)) {
      rm("params", envir = .GlobalEnv)
    }

    PSA_SKIP_DATA_LOADING <<- TRUE

    # Export static data
    for (name in names(static_data)) {
      assign(name, static_data[[name]], envir = .GlobalEnv)
    }

    # Source model to get default params
    source(config$model_file, local = FALSE)
    baseline_params <- get("params", envir = .GlobalEnv)
  }

  # Run baseline and extract results
  baseline_results <- extract_model_outputs("baseline")

  if (is.null(baseline_results) || is.null(baseline_results$BCR)) {
    stop("Baseline iteration failed. Cannot proceed with OWSA.")
  }

  # Store baseline values in config
  config$baseline_values$BCR               <- baseline_results$BCR
  config$baseline_values$total_benefit     <- baseline_results$total_benefit
  config$baseline_values$total_cost        <- baseline_results$total_cost
  config$baseline_values$emp_gain          <- baseline_results$emp_gain
  config$baseline_values$prod_gain         <- baseline_results$prod_gain
  config$baseline_values$care_gain         <- baseline_results$care_gain
  config$baseline_values$edu_gain          <- baseline_results$edu_gain
  config$baseline_values$VI_prev_reduction <- baseline_results$VI_prev_reduction

  # ---------------------------------------------------------------------------
  # STEP 3: Build Iteration Specifications
  # ---------------------------------------------------------------------------

  # Get parameter names (excluding special cases)
  param_names <- names(owsa_specs)
  param_names <- param_names[!param_names %in% c("unit_cost_multiplier",
                                                   "edu_return_multiplier")]

  # Build list of all iterations to run
  iter_specs <- list()

  for (param_name in param_names) {
    spec <- owsa_specs[[param_name]]

    # Low value
    iter_specs[[length(iter_specs) + 1]] <- list(
      param_name = param_name,
      value = spec$low,
      iter_id = paste0(param_name, "_low"),
      bound_type = "low"
    )

    # High value
    iter_specs[[length(iter_specs) + 1]] <- list(
      param_name = param_name,
      value = spec$high,
      iter_id = paste0(param_name, "_high"),
      bound_type = "high"
    )
  }

  # Add special cases
  # Unit cost multiplier
  iter_specs[[length(iter_specs) + 1]] <- list(
    param_name = "unit_cost_multiplier",
    value = config$unit_cost_multiplier_low,
    iter_id = "unit_cost_multiplier_low",
    bound_type = "low"
  )
  iter_specs[[length(iter_specs) + 1]] <- list(
    param_name = "unit_cost_multiplier",
    value = config$unit_cost_multiplier_high,
    iter_id = "unit_cost_multiplier_high",
    bound_type = "high"
  )

  # Education return multiplier
  iter_specs[[length(iter_specs) + 1]] <- list(
    param_name = "edu_return_multiplier",
    value = config$edu_return_multiplier_low,
    iter_id = "edu_return_multiplier_low",
    bound_type = "low"
  )
  iter_specs[[length(iter_specs) + 1]] <- list(
    param_name = "edu_return_multiplier",
    value = config$edu_return_multiplier_high,
    iter_id = "edu_return_multiplier_high",
    bound_type = "high"
  )

  n_iterations <- length(iter_specs)

  # ---------------------------------------------------------------------------
  # STEP 4: Run Iterations (Parallel or Sequential)
  # ---------------------------------------------------------------------------

  if (config$use_parallel && config$n_cores > 1) {
    # =========================================================================
    # PARALLEL EXECUTION
    # =========================================================================

    # Set up parallel cluster
    cl <- makeCluster(config$n_cores)
    registerDoParallel(cl)

    # Export all required objects and functions
    model_file <- config$model_file

    clusterExport(cl, varlist = c(
      "baseline_params",
      "static_data",
      "owsa_specs",
      "model_file",
      "iter_specs",
      "run_single_iteration",
      "deep_copy_params",
      "modify_scalar_param",
      "modify_platform_param",
      "modify_single_param",
      "apply_unit_cost_multiplier",
      "apply_edu_return_multiplier",
      "extract_model_outputs"
    ), envir = environment())

    # Load packages on each worker
    clusterEvalQ(cl, {
      suppressPackageStartupMessages({
        library(dplyr)
        library(tidyr)
        library(readr)
        library(purrr)
        library(tibble)
        library(stringr)
        library(ggplot2)
        library(dplyr)
        library(readxl)
      })
    })

    results_list <- foreach(
      i = 1:n_iterations,
      .packages = c("dplyr", "tidyr", "readr", "purrr", "tibble", "stringr", "ggplot2", "readxl"),
      .errorhandling = "pass",
      .verbose = FALSE
    ) %dopar% {

      iter_spec <- iter_specs[[i]]

      # Run iteration with error capture
      tryCatch({
        result <- run_single_iteration(
          iter_spec = iter_spec,
          baseline_params = baseline_params,
          static_data = static_data,
          owsa_specs = owsa_specs,
          model_file = model_file
        )
        return(result)
      }, error = function(e) {
        return(list(
          iter_id = iter_spec$iter_id,
          error = TRUE,
          error_message = as.character(e$message)
        ))
      })
    }

    # Stop cluster
    stopCluster(cl)
    registerDoSEQ()  # Reset to sequential

    # Convert results list to named list
    owsa_results <- list()
    owsa_results[["baseline"]] <- baseline_results

    for (i in 1:length(results_list)) {
      result <- results_list[[i]]
      if (!is.null(result) && !is.null(result$iter_id)) {
        owsa_results[[result$iter_id]] <- result
      }
    }

  } else {

    owsa_results <- list()
    owsa_results[["baseline"]] <- baseline_results

    for (i in 1:n_iterations) {
      iter_spec <- iter_specs[[i]]

      result <- run_single_iteration(
        iter_spec = iter_spec,
        baseline_params = baseline_params,
        static_data = static_data,
        owsa_specs = owsa_specs,
        model_file = config$model_file
      )

      if (!is.null(result)) {
        owsa_results[[result$iter_id]] <- result
      }

      # Checkpoint
      if (config$save_intermediate && i %% config$checkpoint_freq == 0) {
        checkpoint_file <- file.path(config$output_dir,
                                     sprintf("checkpoint_%d.rds", i))
        saveRDS(owsa_results, checkpoint_file)
      }
    }
  }

  # ---------------------------------------------------------------------------
  # STEP 5: Save Results
  # ---------------------------------------------------------------------------

  # Save raw results
  results_file <- file.path(config$output_dir, "owsa_results.rds")
  saveRDS(owsa_results, results_file)

  # Save config with baseline values
  config_file <- file.path(config$output_dir, "owsa_config.rds")
  saveRDS(config, config_file)

  return(list(
    results = owsa_results,
    config = config,
    baseline_params = baseline_params
  ))
}

# =============================================================================
# PART 4: RESULTS COMPILATION
# =============================================================================

# Compile OWSA results into a structured dataframe
compile_owsa_results <- function(owsa_results, owsa_specs, outcome = "BCR",
                                  baseline_value = NULL) {

  # Get baseline value if not provided
  if (is.null(baseline_value)) {
    if ("baseline" %in% names(owsa_results)) {
      baseline_value <- owsa_results[["baseline"]][[outcome]]
    } else {
      stop("Baseline results not found. Please provide baseline_value.")
    }
  }

  # Get all parameter names (excluding baseline and special cases)
  param_names <- names(owsa_specs)

  # Initialize results dataframe
  results_df <- data.frame(
    param_name = character(),
    category = character(),
    description = character(),
    base_param_value = numeric(),
    low_param_value = numeric(),
    high_param_value = numeric(),
    low_outcome = numeric(),
    high_outcome = numeric(),
    low_delta = numeric(),
    high_delta = numeric(),
    swing = numeric(),
    pct_change = numeric(),
    stringsAsFactors = FALSE
  )

  # Process each parameter
  for (param_name in param_names) {
    spec <- owsa_specs[[param_name]]

    # Get iteration names
    iter_low <- paste0(param_name, "_low")
    iter_high <- paste0(param_name, "_high")

    # Check if results exist
    if (!(iter_low %in% names(owsa_results)) ||
        !(iter_high %in% names(owsa_results))) {
      next
    }

    # Extract outcome values
    low_result <- owsa_results[[iter_low]][[outcome]]
    high_result <- owsa_results[[iter_high]][[outcome]]

    if (is.null(low_result) || is.null(high_result)) {
      next
    }

    # Calculate metrics
    low_delta <- low_result - baseline_value
    high_delta <- high_result - baseline_value
    swing <- abs(high_result - low_result)
    pct_change <- (swing / baseline_value) * 100

    # Add to results
    results_df <- rbind(results_df, data.frame(
      param_name       = param_name,
      category         = spec$category,
      description      = spec$description,
      base_param_value = spec$base,
      low_param_value  = spec$low,
      high_param_value = spec$high,
      low_outcome      = low_result,
      high_outcome     = high_result,
      low_delta        = low_delta,
      high_delta       = high_delta,
      swing            = swing,
      pct_change       = pct_change,
      stringsAsFactors = FALSE
    ))
  }

  # Sort by swing (most influential first)
  results_df <- results_df %>%
    arrange(desc(swing))

  # Add rank (handle empty dataframe)
  if (nrow(results_df) > 0) {
    results_df$rank <- 1:nrow(results_df)
  }

  return(results_df)
}

# Parameter-activity check: relative swing of every parameter on every tracked
# outcome; a parameter with zero swing everywhere is flagged INERT.
check_parameter_activity <- function(all_results, owsa_specs, config,
                                     rel_tol = 1e-9) {
  params <- names(owsa_specs)
  outcomes <- names(all_results)
  act <- data.frame(param_name = params, stringsAsFactors = FALSE)
  for (outcome in outcomes) {
    df <- all_results[[outcome]]
    base <- config$baseline_values[[outcome]]
    sw <- df$swing[match(params, df$param_name)]
    rel <- if (is.finite(base) && base != 0) sw / abs(base) else sw
    act[[paste0("rel_swing_", outcome)]] <- rel
  }
  rel_cols <- grep("^rel_swing_", names(act), value = TRUE)
  act$max_rel_swing <- apply(act[, rel_cols, drop = FALSE], 1,
                             function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE))
  act$status <- ifelse(is.na(act$max_rel_swing), "not run",
                       ifelse(act$max_rel_swing > rel_tol, "active", "INERT"))
  act$description <- vapply(params, function(p) owsa_specs[[p]]$description, "")
  act <- act[order(act$status, -act$max_rel_swing), ]
  writexl::write_xlsx(list(parameter_activity = act),
                      file.path(config$output_dir, "owsa_parameter_activity.xlsx"))
  inert <- act$param_name[act$status == "INERT"]
  if (length(inert) > 0) {
    warning("OWSA parameter-activity check: ", length(inert),
            " parameter(s) moved no tracked outcome at either bound: ",
            paste(inert, collapse = ", "),
            " (see owsa_parameter_activity.xlsx)", call. = FALSE)
  }
  invisible(act)
}

# Compile results for all outcomes
compile_all_outcomes <- function(owsa_results, owsa_specs, config) {

  outcomes <- config$outcomes
  baseline_values <- config$baseline_values

  all_results <- list()

  for (outcome in outcomes) {
    baseline_val <- baseline_values[[outcome]]

    if (is.null(baseline_val) || is.na(baseline_val)) {
      warning(sprintf("No baseline value for outcome '%s'. Skipping.", outcome))
      next
    }

    result_df <- compile_owsa_results(
      owsa_results = owsa_results,
      owsa_specs = owsa_specs,
      outcome = outcome,
      baseline_value = baseline_val
    )

    all_results[[outcome]] <- result_df
  }

  return(all_results)
}

# =============================================================================
#                    SUMMARY STATISTICS
# =============================================================================

# Generate summary statistics for OWSA results
generate_summary_stats <- function(results_df, outcome, baseline_value) {

  summary_stats <- data.frame(
    metric = c(
      "Outcome",
      "Baseline Value",
      "Number of Parameters",
      "Most Influential Parameter",
      "Max Swing",
      "Max % Change",
      "Parameters with >5% Impact",
      "Parameters with >10% Impact"
    ),
    value = c(
      outcome,
      sprintf("%.4f", baseline_value),
      nrow(results_df),
      results_df$param_name[1],
      sprintf("%.4f", results_df$swing[1]),
      sprintf("%.2f%%", results_df$pct_change[1]),
      sum(results_df$pct_change > 5),
      sum(results_df$pct_change > 10)
    ),
    stringsAsFactors = FALSE
  )

  return(summary_stats)
}

# =============================================================================
#                    EXPORT FUNCTIONS
# =============================================================================

# Export OWSA results to Excel
export_to_excel <- function(all_results, config, output_file = NULL) {

  if (is.null(output_file)) {
    output_file <- file.path(config$output_dir, "owsa_summary.xlsx")
  }

  # Create list of sheets
  sheets <- list()

  # Add summary sheet
  summary_df <- data.frame(
    Outcome = character(),
    Baseline = numeric(),
    Top_Parameter = character(),
    Max_Swing = numeric(),
    Max_Pct_Change = numeric(),
    stringsAsFactors = FALSE
  )

  for (outcome in names(all_results)) {
    result_df <- all_results[[outcome]]
    baseline_val <- config$baseline_values[[outcome]]

    summary_df <- rbind(summary_df, data.frame(
      Outcome = outcome,
      Baseline = baseline_val,
      Top_Parameter = result_df$param_name[1],
      Max_Swing = result_df$swing[1],
      Max_Pct_Change = result_df$pct_change[1],
      stringsAsFactors = FALSE
    ))
  }

  sheets[["Summary"]] <- summary_df

  # Add individual outcome sheets
  for (outcome in names(all_results)) {
    # Format for Excel
    result_df <- all_results[[outcome]] %>%
      select(
        Rank = rank,
        Parameter = param_name,
        Category = category,
        Description = description,
        `Base Value` = base_param_value,
        `Low Value` = low_param_value,
        `High Value` = high_param_value,
        `Outcome at Low` = low_outcome,
        `Outcome at High` = high_outcome,
        `Delta (Low)` = low_delta,
        `Delta (High)` = high_delta,
        Swing = swing,
        `% Change` = pct_change
      )

    sheets[[outcome]] <- result_df
  }

  # Write to Excel
  writexl::write_xlsx(sheets, output_file)

  return(output_file)
}

# Export OWSA results to CSV (one file per outcome)
export_to_csv <- function(all_results, config) {

  for (outcome in names(all_results)) {
    output_file <- file.path(config$output_dir,
                             sprintf("owsa_%s.csv", outcome))

    result_df <- all_results[[outcome]]
    write.csv(result_df, output_file, row.names = FALSE)

  }
}

# =============================================================================
#                    TABLE FORMATTING (for manuscript)
# =============================================================================

# Format OWSA results as manuscript table
format_manuscript_table <- function(results_df, outcome, top_n = 20) {

  # Select top N parameters
  top_df <- results_df %>%
    head(top_n) %>%
    mutate(
      # Format parameter range
      param_range = sprintf("%.3f to %.3f", low_param_value, high_param_value),
      # Format outcome range
      outcome_range = sprintf("%.2f to %.2f", low_outcome, high_outcome),
      # Format swing
      swing_fmt = sprintf("%.3f", swing),
      # Format % change
      pct_fmt = sprintf("%.1f%%", pct_change)
    ) %>%
    select(
      Rank = rank,
      Parameter = param_name,
      Category = category,
      `Base Value` = base_param_value,
      `Parameter Range` = param_range,
      `Outcome Range` = outcome_range,
      Swing = swing_fmt,
      `Impact` = pct_fmt
    )

  return(top_df)
}

# =============================================================================
# PART 5: TORNADO DIAGRAMS
# =============================================================================

library(scales)

# =============================================================================
#                    PARAMETER NAME MAPPING
# =============================================================================

# Mapping from variable names to descriptive labels for figures
param_name_mapping <- c(

  # Benefits
  "prod_inc"       = "Occ. productivity effect size",
  "emp_inc"        = "Employment effect size",
  "disc_mult"      = "Discount multiplier",
  "LL_impact_ITT"  = "Learning impact (ITT)",
  "msviCG_inc"     = "MSVI caregiving reduction",
  "blindCG_inc"    = "Blindness caregiving reduction",
  "dep_prev"       = "Depression prevalence (VI)",
  "dep_red"        = "Depression reduction",
  "RR_drivers"     = "Traffic crash relative risk",
  "comm_driv_prev" = "Commercial driver prevalence",
  "obs_rr1"        = "Fall mortality RR (mild VI)",
  "obs_rr2"        = "Fall mortality RR (moderate VI)",
  "obs_rr3"        = "Fall mortality RR (severe VI)",


  # Costing
  "OH_costs"               = "Overhead cost rate",
  "CHW_cost_anchor"        = "CHW cost anchor",
  "counsel_total_cost_IND" = "Counseling cost (India)",
  "pat_travel_cost_IND"    = "Patient travel cost",
  "working_days"           = "Working days per year",

  # Delivery
  "CHW_cap"            = "CHW screening capacity",
  "glasses_replace"    = "Spectacle replacement interval",
  "P1_ceiling"         = "P1 productivity ceiling",
  "P2_ceiling"         = "P2 productivity ceiling",
  "opto_increase_rate" = "Optometrist workforce growth",
  "chw_per_pop40"      = "Population per CHW",

  # Special multipliers
  "unit_cost_multiplier"  = "Unit cost multiplier",
  "edu_return_multiplier" = "Education return multiplier",

  # Platform - CHW_ref
  "ref_success_CHW_ref_P1_Cat"       = "Referral success (P1 cataract)",
  "ref_success_CHW_ref_child_P1_RE"  = "Referral success (child P1 RE)",
  "ref_success_CHW_ref_adult_P1_RE"  = "Referral success (adult P1 RE)",
  "ref_success_CHW_ref_child_P1_NVL" = "Referral success (child P1 NVL)",
  "uptake_CHW_ref_child_RE_NVL"      = "Uptake (child RE/NVL)",
  "uptake_CHW_ref_child_P1_Cat"      = "Uptake (child P1 cataract)",
  "uptake_CHW_ref_child_P2_Cat"      = "Uptake (child P2 cataract)",
  "uptake_CHW_ref_adult_P1_RE"       = "Uptake (adult P1 RE)",
  "uptake_CHW_ref_adult_P2_RE"       = "Uptake (adult P2 RE)",
  "uptake_CHW_ref_adult_P1_NVL"      = "Uptake (adult P1 NVL)",
  "uptake_CHW_ref_adult_P2_NVL"      = "Uptake (adult P2 NVL)",
  "uptake_CHW_ref_adult_P1_Cat"      = "Uptake (adult P1 cataract)",
  "uptake_CHW_ref_adult_P2_Cat"      = "Uptake (adult P2 cataract)",
  "quality_factor_CHW_ref_RE_NVL"    = "Quality factor (RE/NVL)",

  # Platform - CHW_NR
  "ref_success_CHW_NR_child"        = "Referral success (child, no refrac.)",
  "ref_success_CHW_NR_adult_RE_Cat" = "Referral success (adult RE/cat, no refrac.)",
  "uptake_CHW_NR_child_RE_NVL"      = "Uptake (child RE/NVL, no refrac.)",
  "uptake_CHW_NR_child_Cat"         = "Uptake (child cataract, no refrac.)",
  "uptake_CHW_NR_adult_RE"          = "Uptake (adult RE, no refrac.)",
  "uptake_CHW_NR_adult_P1_NVL"      = "Uptake (adult P1 NVL, no refrac.)",
  "uptake_CHW_NR_adult_P2_NVL"      = "Uptake (adult P2 NVL, no refrac.)",
  "uptake_CHW_NR_adult_Cat"         = "Uptake (adult cataract, no refrac.)",
  "quality_factor_CHW_NR_RE_NVL"    = "Quality factor (RE/NVL, no refrac.)",

  # Platform - VC
  "uptake_VC_child_RE_NVL"   = "Uptake (child RE/NVL, VC)",
  "uptake_VC_child_Cat"      = "Uptake (child cataract, VC)",
  "uptake_VC_adult_RE_NVL"   = "Uptake (adult RE/NVL, VC)",
  "uptake_VC_adult_Cat"      = "Uptake (adult cataract, VC)",
  "quality_factor_VC_RE_NVL" = "Quality factor (RE/NVL, VC)"
)

# Get descriptive label for parameter
get_param_label <- function(param_name) {
  if (param_name %in% names(param_name_mapping)) {
    return(param_name_mapping[param_name])
  }
  return(param_name)
}

# =============================================================================
#                    TORNADO DIAGRAM GENERATION
# =============================================================================

# Create a tornado diagram for OWSA results
create_tornado_diagram <- function(results_df, outcome, baseline_value,
                                    top_n = 20, config = NULL) {

  # Use defaults if config not provided
  if (is.null(config)) {
    color_low <- "#E74C3C"   # Red
    color_high <- "#3498DB"  # Blue
    color_baseline <- "#2C3E50"  # Dark grey
  } else {
    color_low <- config$color_low
    color_high <- config$color_high
    color_baseline <- config$color_baseline
  }

  # Select top N parameters by swing
  plot_data <- results_df %>%
    head(top_n) %>%
    mutate(
      # Map to descriptive names
      param_display = sapply(param_name, get_param_label),
      # Create factor with levels in order (reversed for coord_flip)
      param_label = factor(param_display, levels = rev(param_display)),
      # Calculate bar positions relative to baseline
      low_bar = low_outcome - baseline_value,
      high_bar = high_outcome - baseline_value,
      # Determine which direction is "worse" vs "better"
      # For BCR: higher is better, for costs: lower is better
      # We'll use the sign to determine bar direction
      bar_start = pmin(low_bar, high_bar),
      bar_end = pmax(low_bar, high_bar),
      # Color assignment based on which value is lower/higher
      low_is_left = low_bar < high_bar
    )

  # Format outcome label
  outcome_label <- switch(outcome,
    "BCR"               = "Benefit-Cost Ratio",
    "total_benefit"     = "Total Benefits (USD billions)",
    "total_cost"        = "Total Costs (USD billions)",
    "emp_gain"          = "Employment Benefits (USD billions)",
    "prod_gain"         = "Productivity Benefits (USD billions)",
    "care_gain"         = "Caregiving Benefits (USD billions)",
    "edu_gain"          = "Education Benefits (USD billions)",
    "VI_prev_reduction" = "Prevalence Reduction (%)",
    outcome
  )

  # Format baseline value for subtitle
  baseline_fmt <- switch(outcome,
    "BCR"               = sprintf("%.2f", baseline_value),
    "total_benefit"     = sprintf("$%.2f billion", baseline_value / 1e9),
    "total_cost"        = sprintf("$%.2f billion", baseline_value / 1e9),
    "emp_gain"          = sprintf("$%.2f billion", baseline_value / 1e9),
    "prod_gain"         = sprintf("$%.2f billion", baseline_value / 1e9),
    "care_gain"         = sprintf("$%.2f billion", baseline_value / 1e9),
    "edu_gain"          = sprintf("$%.2f billion", baseline_value / 1e9),
    "VI_prev_reduction" = sprintf("%.1f%%", baseline_value * 100),
                          sprintf("%.4f", baseline_value)
  )

  # Create base plot
  p <- ggplot(plot_data, aes(x = param_label))

  # Add bars for low parameter value
  p <- p +
    geom_segment(
      aes(xend = param_label, y = 0, yend = low_bar),
      color = color_low,
      linewidth = 6,
      lineend = "butt"
    )

  # Add bars for high parameter value
  p <- p +
    geom_segment(
      aes(xend = param_label, y = 0, yend = high_bar),
      color = color_high,
      linewidth = 6,
      lineend = "butt"
    )

  # Add baseline reference line
  p <- p +
    geom_hline(yintercept = 0, linetype = "dashed",
               color = color_baseline, linewidth = 0.5)

  # Flip coordinates for horizontal bars
  p <- p + coord_flip()

  # Format axis labels based on outcome type
  if (outcome %in% c("total_benefit", "total_cost", "emp_gain",
                     "prod_gain", "care_gain", "edu_gain")) {
    # Dollar amounts in billions
    p <- p + scale_y_continuous(
      labels = function(x) sprintf("$%.1fB", x / 1e9)
    )
  } else if (outcome == "VI_prev_reduction") {
    # Percentage
    p <- p + scale_y_continuous(
      labels = function(x) sprintf("%.1f%%", x * 100)
    )
  }

  # Add labels and theme
  p <- p +
    labs(
      title = paste("One-Way Sensitivity Analysis:", outcome_label),
      subtitle = paste("Baseline =", baseline_fmt),
      x = "Parameter",
      y = paste("Change in", outcome_label, "from Baseline"),
      caption = paste0("Red = Low parameter value | Blue = High parameter value\n",
                       "Top ", top_n, " most influential parameters shown")
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title         = element_text(face = "bold", size = 14),
      plot.subtitle      = element_text(size = 11, color = "grey40"),
      plot.caption       = element_text(size = 9, color = "grey50", hjust = 0),
      axis.title         = element_text(size = 11),
      axis.text.y        = element_text(size = 9),
      axis.text.x        = element_text(size = 9),
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      plot.margin        = margin(10, 20, 10, 10)
    )

  return(p)
}

# Create tornado diagram with improved readability
create_tornado_enhanced <- function(results_df, outcome, baseline_value,
                                     top_n = 20, config = NULL) {

  if (is.null(config)) {
    color_low <- "#E74C3C"
    color_high <- "#3498DB"
  } else {
    color_low <- config$color_low
    color_high <- config$color_high
  }

  # Prepare data
  plot_data <- results_df %>%
    head(top_n) %>%
    mutate(
      param_display = sapply(param_name, get_param_label),
      param_label = factor(param_display, levels = rev(param_display)),
      low_bar = low_outcome - baseline_value,
      high_bar = high_outcome - baseline_value,
      # For plotting, we need to identify the "leftmost" and "rightmost" positions
      bar_min = pmin(low_bar, high_bar),
      bar_max = pmax(low_bar, high_bar),
      # Color assignment
      left_color = ifelse(low_bar < high_bar, color_low, color_high),
      right_color = ifelse(low_bar < high_bar, color_high, color_low)
    )

  # Create plot with separate geom_rect for each bar
  p <- ggplot(plot_data) +
    # Left bar (from bar_min to 0)
    geom_rect(
      aes(xmin = as.numeric(param_label) - 0.35,
          xmax = as.numeric(param_label) + 0.35,
          ymin = pmin(0, bar_min),
          ymax = 0),
          fill = color_low,
          alpha = 0.9
       ) +
    # Right bar (from 0 to bar_max)
    geom_rect(
      aes(xmin = as.numeric(param_label) - 0.35,
          xmax = as.numeric(param_label) + 0.35,
          ymin = 0,
          ymax = pmax(0, bar_max)),
          fill = color_high,
          alpha = 0.9
       ) +
    # Baseline reference
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
    # Labels
    scale_x_continuous(
      breaks = 1:top_n,
      labels = rev(plot_data$param_display)
       ) +
    coord_flip() +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank()
    )

  return(p)
}

# =============================================================================
#                    SAVE TORNADO DIAGRAMS
# =============================================================================

# Save tornado diagram to file
save_tornado <- function(plot, filename, config = NULL) {

  if (is.null(config)) {
    width <- 10
    height <- 8
    dpi <- 300
  } else {
    width <- config$fig_width
    height <- config$fig_height
    dpi <- config$fig_dpi
  }

  ggsave(
    filename = filename,
    plot     = plot,
    width    = width,
    height   = height,
    dpi      = dpi,
    bg       = "white"
  )
}

# Generate all tornado diagrams for OWSA
generate_all_tornados <- function(all_results, config) {

  # Map outcome names to friendly filenames
  outcome_files <- list(
    "BCR"               = "tornado_BCR.png",
    "total_benefit"     = "tornado_benefits.png",
    "total_cost"        = "tornado_costs.png",
    "VI_prev_reduction" = "tornado_prevalence.png",
    "emp_gain"          = "tornado_employment.png",
    "prod_gain"         = "tornado_productivity.png",
    "care_gain"         = "tornado_caregiving.png",
    "edu_gain"          = "tornado_education.png"
  )

  for (outcome in names(all_results)) {
    results_df <- all_results[[outcome]]
    baseline_val <- config$baseline_values[[outcome]]

    if (is.null(baseline_val) || is.na(baseline_val)) {
      next
    }

    # Create tornado
    p <- create_tornado_diagram(
      results_df = results_df,
      outcome = outcome,
      baseline_value = baseline_val,
      top_n = config$tornado_top_n,
      config = config
    )

    # Determine filename
    if (outcome %in% names(outcome_files)) {
      filename <- outcome_files[[outcome]]
    } else {
      filename <- sprintf("tornado_%s.png", outcome)
    }

    output_path <- file.path(config$output_dir, filename)

    # Save
    save_tornado(p, output_path, config)
  }
}

# =============================================================================
#                    COMBINED TORNADO (Multiple Outcomes)
# =============================================================================

# Create a faceted tornado showing multiple outcomes
create_combined_tornado <- function(all_results, config, outcomes = NULL,
                                     top_n = 10) {

  if (is.null(outcomes)) {
    outcomes <- c("BCR", "total_benefit", "total_cost", "VI_prev_reduction")
  }

  # Prepare combined data
  combined_data <- data.frame()

  for (outcome in outcomes) {
    if (!(outcome %in% names(all_results))) next

    results_df <- all_results[[outcome]]
    baseline_val <- config$baseline_values[[outcome]]

    if (is.null(baseline_val) || is.na(baseline_val)) next

    # Get top N for this outcome
    top_df <- results_df %>%
      head(top_n) %>%
      mutate(
        outcome  = outcome,
        low_bar  = low_outcome - baseline_val,
        high_bar = high_outcome - baseline_val,
        # Normalize to percentage for comparison
        low_pct  = (low_outcome - baseline_val) / baseline_val * 100,
        high_pct = (high_outcome - baseline_val) / baseline_val * 100
      )

    combined_data <- rbind(combined_data, top_df)
  }

  # Add descriptive labels
  combined_data <- combined_data %>%
    mutate(param_display = sapply(param_name, get_param_label))

  # Map outcome names to display names
  outcome_display_mapping <- c(
    "BCR"               = "Benefit-Cost Ratio",
    "total_benefit"     = "Total Benefits",
    "total_cost"        = "Total Costs",
    "VI_prev_reduction" = "Prevalence Reduction",
    "emp_gain"          = "Employment Benefits",
    "prod_gain"         = "Productivity Benefits",
    "care_gain"         = "Caregiving Benefits",
    "edu_gain"          = "Education Benefits"
  )

  combined_data <- combined_data %>%
    mutate(outcome_display = ifelse(outcome %in% names(outcome_display_mapping),
                                     outcome_display_mapping[outcome],
                                     outcome))

  # Create faceted plot
  p <- ggplot(combined_data, aes(x = reorder(param_display, swing))) +
    geom_segment(aes(xend = reorder(param_display, swing), y = low_pct, yend = high_pct),
                 color = "grey70", linewidth = 4) +
    geom_point(aes(y = low_pct), color = "#E74C3C", size = 3) +
    geom_point(aes(y = high_pct), color = "#3498DB", size = 3) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    coord_flip() +
    facet_wrap(~ outcome_display, scales = "free_x", ncol = 2) +
    labs(
      title   = "One-Way Sensitivity Analysis: All Outcomes",
      x       = "Parameter",
      y       = "% Change from Baseline",
      caption = "Red = Low parameter value | Blue = High parameter value"
    ) +
    theme_minimal() +
    theme(
      strip.text = element_text(face = "bold"),
      panel.grid.major.y = element_blank()
    )

  return(p)
}

# =============================================================================
# PART 6: THRESHOLD ANALYSIS
# =============================================================================

# Key thresholds for BCR:
#   - BCR = 1 (break-even)
#   - BCR = 5 (strong return)
#   - BCR = 10 (very strong return)
#   - BCR = 15 (exceptional return)

library(dplyr)
library(tidyr)
library(readr)
library(purrr)
library(tibble)
library(stringr)
library(ggplot2)
library(ggplot2)

# =============================================================================
#                    PARAMETER NAME MAPPING
# =============================================================================

# Mapping from variable names to descriptive labels for figures
param_name_mapping <- c(
  # Benefits
  "prod_inc"       = "Occ. productivity effect size",
  "emp_inc"        = "Employment effect size",
  "disc_mult"      = "Discount multiplier",
  "LL_impact_ITT"  = "Learning impact (ITT)",
  "msviCG_inc"     = "MSVI caregiving reduction",
  "blindCG_inc"    = "Blindness caregiving reduction",
  "dep_prev"       = "Depression prevalence (VI)",
  "dep_red"        = "Depression reduction",
  "RR_drivers"     = "Traffic crash relative risk",
  "comm_driv_prev" = "Commercial driver prevalence",
  "obs_rr1"        = "Fall mortality RR (mild VI)",
  "obs_rr2"        = "Fall mortality RR (moderate VI)",
  "obs_rr3"        = "Fall mortality RR (severe VI)",

  # Costing
  "OH_costs"               = "Overhead cost rate",
  "CHW_cost_anchor"        = "CHW cost anchor",
  "counsel_total_cost_IND" = "Counseling cost (India)",
  "pat_travel_cost_IND"    = "Patient travel cost",
  "working_days"           = "Working days per year",

  # Delivery
  "CHW_cap"            = "CHW screening capacity",
  "glasses_replace"    = "Spectacle replacement interval",
  "P1_ceiling"         = "P1 productivity ceiling",
  "P2_ceiling"         = "P2 productivity ceiling",
  "opto_increase_rate" = "Optometrist workforce growth",
  "chw_per_pop40"      = "Population per CHW",

  # Special multipliers
  "unit_cost_multiplier"  = "Unit cost multiplier",
  "edu_return_multiplier" = "Education return multiplier",

  # Platform - CHW_ref
  "ref_success_CHW_ref_P1_Cat"       = "Referral success (P1 cataract)",
  "ref_success_CHW_ref_child_P1_RE"  = "Referral success (child P1 RE)",
  "ref_success_CHW_ref_adult_P1_RE"  = "Referral success (adult P1 RE)",
  "ref_success_CHW_ref_child_P1_NVL" = "Referral success (child P1 NVL)",
  "uptake_CHW_ref_child_RE_NVL"      = "Uptake (child RE/NVL)",
  "uptake_CHW_ref_child_P1_Cat"      = "Uptake (child P1 cataract)",
  "uptake_CHW_ref_child_P2_Cat"      = "Uptake (child P2 cataract)",
  "uptake_CHW_ref_adult_P1_RE"       = "Uptake (adult P1 RE)",
  "uptake_CHW_ref_adult_P2_RE"       = "Uptake (adult P2 RE)",
  "uptake_CHW_ref_adult_P1_NVL"      = "Uptake (adult P1 NVL)",
  "uptake_CHW_ref_adult_P2_NVL"      = "Uptake (adult P2 NVL)",
  "uptake_CHW_ref_adult_P1_Cat"      = "Uptake (adult P1 cataract)",
  "uptake_CHW_ref_adult_P2_Cat"      = "Uptake (adult P2 cataract)",
  "quality_factor_CHW_ref_RE_NVL"    = "Quality factor (RE/NVL)",

  # Platform - CHW_NR
  "ref_success_CHW_NR_child"        = "Referral success (child, no refrac.)",
  "ref_success_CHW_NR_adult_RE_Cat" = "Referral success (adult RE/cat, no refrac.)",
  "uptake_CHW_NR_child_RE_NVL"      = "Uptake (child RE/NVL, no refrac.)",
  "uptake_CHW_NR_child_Cat"         = "Uptake (child cataract, no refrac.)",
  "uptake_CHW_NR_adult_RE"          = "Uptake (adult RE, no refrac.)",
  "uptake_CHW_NR_adult_P1_NVL"      = "Uptake (adult P1 NVL, no refrac.)",
  "uptake_CHW_NR_adult_P2_NVL"      = "Uptake (adult P2 NVL, no refrac.)",
  "uptake_CHW_NR_adult_Cat"         = "Uptake (adult cataract, no refrac.)",
  "quality_factor_CHW_NR_RE_NVL"    = "Quality factor (RE/NVL, no refrac.)",

  # Platform - VC
  "uptake_VC_child_RE_NVL"   = "Uptake (child RE/NVL, VC)",
  "uptake_VC_child_Cat"      = "Uptake (child cataract, VC)",
  "uptake_VC_adult_RE_NVL"   = "Uptake (adult RE/NVL, VC)",
  "uptake_VC_adult_Cat"      = "Uptake (adult cataract, VC)",
  "quality_factor_VC_RE_NVL" = "Quality factor (RE/NVL, VC)"
)

#' Get descriptive label for parameter
get_param_label <- function(param_name) {
  if (param_name %in% names(param_name_mapping)) {
    return(param_name_mapping[param_name])
  }
  return(param_name)
}

# =============================================================================
#                    THRESHOLD ANALYSIS FUNCTIONS
# =============================================================================

# Perform threshold analysis on OWSA results
perform_threshold_analysis <- function(results_df, baseline_BCR,
                                        thresholds = c(1, 5, 10, 15)) {

  # Initialize results
  threshold_results <- data.frame(
    param_name = character(),
    description = character(),
    base_param_value = numeric(),
    low_param_value = numeric(),
    high_param_value = numeric(),
    low_BCR = numeric(),
    high_BCR = numeric(),
    crosses_threshold = logical(),
    threshold_crossed = numeric(),
    direction = character(),  # "low" or "high" indicates which direction crosses
    critical_value = numeric(),  # Estimated parameter value at threshold
    stringsAsFactors = FALSE
  )

  for (i in 1:nrow(results_df)) {
    row <- results_df[i, ]

    # Determine BCR range for this parameter
    bcr_min <- min(row$low_outcome, row$high_outcome)
    bcr_max <- max(row$low_outcome, row$high_outcome)

    # Check each threshold
    for (thresh in thresholds) {
      # Does the parameter range span this threshold?
      crosses <- (bcr_min < thresh) && (bcr_max >= thresh) ||
                 (bcr_min <= thresh) && (bcr_max > thresh) ||
                 (bcr_min < thresh) && (baseline_BCR >= thresh) ||
                 (bcr_max > thresh) && (baseline_BCR <= thresh)

      if (crosses || bcr_min < thresh) {
        # Determine direction (which parameter extreme causes BCR to drop)
        if (row$low_outcome < row$high_outcome) {
          direction <- "low"  # Low parameter value causes lower BCR
        } else {
          direction <- "high"  # High parameter value causes lower BCR
        }

        # Estimate critical value using linear interpolation
        # (This is approximate - actual relationship may be non-linear)
        if (bcr_min < thresh && bcr_max >= thresh) {
          # Threshold is crossed within parameter range
          if (direction == "low") {
            # BCR increases from low to high param value
            # Interpolate: at what param value does BCR = thresh?
            param_range <- row$high_param_value - row$low_param_value
            bcr_range <- row$high_outcome - row$low_outcome
            if (bcr_range != 0) {
              critical_value <- row$low_param_value +
                param_range * (thresh - row$low_outcome) / bcr_range
            } else {
              critical_value <- NA
            }
          } else {
            # BCR decreases from low to high param value
            param_range <- row$high_param_value - row$low_param_value
            bcr_range <- row$low_outcome - row$high_outcome
            if (bcr_range != 0) {
              critical_value <- row$low_param_value +
                param_range * (row$low_outcome - thresh) / bcr_range
            } else {
              critical_value <- NA
            }
          }
        } else {
          critical_value <- NA  # Threshold not crossed within range
        }

        threshold_results <- rbind(threshold_results, data.frame(
          param_name        = row$param_name,
          description       = row$description,
          base_param_value  = row$base_param_value,
          low_param_value   = row$low_param_value,
          high_param_value  = row$high_param_value,
          low_BCR           = row$low_outcome,
          high_BCR          = row$high_outcome,
          crosses_threshold = bcr_min < thresh && bcr_max >= thresh,
          threshold_crossed = thresh,
          direction         = direction,
          critical_value    = critical_value,
          stringsAsFactors  = FALSE
        ))
      }
    }
  }

  # Sort by threshold (ascending) then by proximity to threshold
  threshold_results <- threshold_results %>%
    arrange(threshold_crossed, desc(crosses_threshold))

  return(threshold_results)
}

# Generate threshold summary table
generate_threshold_summary <- function(threshold_results) {

  # For each threshold, identify parameters that cross it
  summary_list <- list()

  for (thresh in unique(threshold_results$threshold_crossed)) {
    thresh_data <- threshold_results %>%
      filter(threshold_crossed == thresh, crosses_threshold == TRUE) %>%
      select(param_name, description, direction, critical_value, low_BCR, high_BCR)

    if (nrow(thresh_data) > 0) {
      summary_list[[paste0("BCR_", thresh)]] <- thresh_data
    }
  }

  return(summary_list)
}

# Create robustness statement
generate_robustness_statement <- function(results_df, baseline_BCR, threshold_results) {

  # Find minimum BCR across all parameter variations
  min_bcr <- min(c(results_df$low_outcome, results_df$high_outcome), na.rm = TRUE)
  max_bcr <- max(c(results_df$low_outcome, results_df$high_outcome), na.rm = TRUE)

  # Count parameters crossing each threshold
  n_cross_15 <- sum(threshold_results$threshold_crossed == 15 &
                     threshold_results$crosses_threshold, na.rm = TRUE)
  n_cross_10 <- sum(threshold_results$threshold_crossed == 10 &
                     threshold_results$crosses_threshold, na.rm = TRUE)
  n_cross_5  <- sum(threshold_results$threshold_crossed == 5 &
                     threshold_results$crosses_threshold, na.rm = TRUE)
  n_cross_1  <- sum(threshold_results$threshold_crossed == 1 &
                     threshold_results$crosses_threshold, na.rm = TRUE)

  # Most influential parameters (top 3)
  top_params <- results_df %>%
    head(3) %>%
    pull(param_name)

  # Generate statement
  statement <- sprintf(
    paste0(
      "One-way sensitivity analysis demonstrated robust results across all ",
      "parameter variations. The benefit-cost ratio (BCR) ranged from %.1f to %.1f ",
      "(baseline: %.1f) when individual parameters were varied across their full ",
      "plausible ranges. ",
      "Results were most sensitive to %s, %s, and %s. ",
      ifelse(n_cross_1 == 0,
             "Notably, no single parameter variation caused the BCR to fall below 1 (break-even), ",
             sprintf("%d parameter(s) could cause BCR to fall below break-even under extreme values. ", n_cross_1)),
      ifelse(n_cross_5 == 0,
             "and BCR remained above 5 across all variations. ",
             sprintf("BCR fell below 5 for %d parameter variation(s). ", n_cross_5)),
      "These findings support the robustness of the investment case."
    ),
    min_bcr, max_bcr, baseline_BCR,
    top_params[1], top_params[2], top_params[3]
  )

  return(statement)
}

# =============================================================================
#                    THRESHOLD VISUALIZATION
# =============================================================================

# Create threshold analysis visualization
# Shows BCR ranges for top parameters with threshold reference lines
create_threshold_plot <- function(results_df, baseline_BCR,
                                   thresholds = c(1, 15),
                                   top_n = 15) {

  # Prepare data
  plot_data <- results_df %>%
    head(top_n) %>%
    mutate(
      param_display = sapply(param_name, get_param_label),
      param_label = factor(param_display, levels = rev(param_display)),
      bcr_min = pmin(low_outcome, high_outcome),
      bcr_max = pmax(low_outcome, high_outcome)
    )

  # Determine plot limits
  x_min <- min(0, plot_data$bcr_min - 1)
  x_max <- max(plot_data$bcr_max + 5, baseline_BCR + 10)

  # Create plot
  p <- ggplot(plot_data, aes(y = param_label)) +
    # BCR range bars
    geom_segment(aes(x = bcr_min, xend = bcr_max,
                     yend = param_label),
                 color = "#2C3E50", linewidth = 4, lineend = "round") +
    # Low BCR point
    geom_point(aes(x = bcr_min), color = "#E74C3C", size = 3) +
    # High BCR point
    geom_point(aes(x = bcr_max), color = "#3498DB", size = 3) +
    # Baseline reference
    geom_vline(xintercept = baseline_BCR, linetype = "dashed",
               color = "#27AE60", linewidth = 1) +
    # Threshold reference lines (only 1 and 15)
    geom_vline(xintercept = c(1, 15),
               linetype = "dotted", color = "grey50", linewidth = 0.5) +
    # Threshold labels
    annotate("text", x = 1, y = top_n + 0.8,
             label = "BCR = 1", hjust = 0.5, vjust = 0, size = 3, color = "grey40") +
    annotate("text", x = 15, y = top_n + 0.8,
             label = "BCR = 15", hjust = 0.5, vjust = 0, size = 3, color = "grey40") +
    # Labels
    labs(
      title = "One-Way Sensitivity Analysis: BCR Threshold Analysis",
      subtitle = sprintf("Baseline BCR = %.1f (green dashed line)", baseline_BCR),
      x = "Benefit-Cost Ratio (BCR)",
      y = "Parameter",
      caption = paste0(
        "Red = minimum BCR | Blue = maximum BCR | ",
        "Dotted lines = BCR thresholds (1, 15)\n",
        "Top ", top_n, " most influential parameters shown"
      )
    ) +
    # Theme
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 11, color = "grey40"),
      plot.caption = element_text(size = 9, color = "grey50", hjust = 0),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 20, r = 10, b = 10, l = 10)
    ) +
    # Ensure x-axis shows relevant range with breaks every 10
    scale_x_continuous(
      limits = c(x_min, x_max),
      breaks = seq(0, ceiling(x_max / 10) * 10, by = 10)
    ) +
    # Expand y-axis to make room for labels
    scale_y_discrete(expand = expansion(add = c(0.5, 1.5))) +
    # Allow drawing outside plot area
    coord_cartesian(clip = "off")

  return(p)
}

# =============================================================================
#                    EXPORT FUNCTIONS
# =============================================================================

# Export threshold analysis to Excel
export_threshold_analysis <- function(threshold_results, threshold_summary,
                                       robustness_statement, config,
                                       output_file = NULL) {

  if (is.null(output_file)) {
    output_file <- file.path(config$output_dir, "owsa_threshold_analysis.xlsx")
  }

  sheets <- list()

  # Summary sheet with robustness statement
  summary_df <- data.frame(
    Section = c("Robustness Statement", rep("", 2),
                "Threshold Crossings Summary"),
    Content = c(robustness_statement, "", "",
                paste("See individual threshold sheets for details")),
    stringsAsFactors = FALSE
  )
  sheets[["Summary"]] <- summary_df

  # Full threshold results
  sheets[["All_Thresholds"]] <- threshold_results %>%
    select(
      Parameter           = param_name,
      Description         = description,
      `Base Value`        = base_param_value,
      `Low Value`         = low_param_value,
      `High Value`        = high_param_value,
      `BCR at Low`        = low_BCR,
      `BCR at High`       = high_BCR,
      `Crosses Threshold` = crosses_threshold,
      `Threshold`         = threshold_crossed,
      `Critical Value`    = critical_value
    )

  # Individual threshold sheets
  for (thresh_name in names(threshold_summary)) {
    thresh_df <- threshold_summary[[thresh_name]]
    if (nrow(thresh_df) > 0) {
      sheets[[thresh_name]] <- thresh_df
    }
  }

  # Write to Excel
  writexl::write_xlsx(sheets, output_file)

  return(output_file)
}

# =============================================================================
#                    MAIN THRESHOLD ANALYSIS FUNCTION
# =============================================================================

# Run complete threshold analysis
run_threshold_analysis <- function(all_results, config,
                                    thresholds = c(1, 5, 10, 15)) {

  # Check that BCR results exist
  if (!("BCR" %in% names(all_results))) {
    stop("BCR results not found. Run OWSA compilation first.")
  }

  bcr_results <- all_results[["BCR"]]
  baseline_BCR <- config$baseline_values$BCR

  # Perform threshold analysis
  threshold_results <- perform_threshold_analysis(
    results_df = bcr_results,
    baseline_BCR = baseline_BCR,
    thresholds = thresholds
  )

  # Generate summary
  threshold_summary <- generate_threshold_summary(threshold_results)

  # Generate robustness statement
  robustness_statement <- generate_robustness_statement(
    results_df = bcr_results,
    baseline_BCR = baseline_BCR,
    threshold_results = threshold_results
  )

  # Create threshold plot
  p_threshold <- create_threshold_plot(
    results_df = bcr_results,
    baseline_BCR = baseline_BCR,
    thresholds = thresholds,
    top_n = 15
  )

  # Save plot
  threshold_plot_file <- file.path(config$output_dir, "threshold_analysis.png")
  ggsave(
    filename = threshold_plot_file,
    plot = p_threshold,
    width = config$fig_width,
    height = config$fig_height,
    dpi = config$fig_dpi,
    bg = "white"
  )

  # Export to Excel
  export_threshold_analysis(
    threshold_results = threshold_results,
    threshold_summary = threshold_summary,
    robustness_statement = robustness_statement,
    config = config
  )

  return(list(
    threshold_results = threshold_results,
    threshold_summary = threshold_summary,
    robustness_statement = robustness_statement,
    plot = p_threshold
  ))
}


# =============================================================================
# PART 7: RUN OWSA
# =============================================================================

# Run the complete OWSA workflow
run_full_owsa <- function(skip_model_runs = FALSE,
                           results_file   = NULL) {

  # -------------------------------------------------------------------------
  # PHASE 1: Run OWSA Iterations (or load existing)
  # -------------------------------------------------------------------------

  if (skip_model_runs) {

    if (is.null(results_file)) {
      results_file <- file.path(owsa_config$output_dir, "owsa_results.rds")
    }

    if (!file.exists(results_file)) {
      stop(sprintf("Results file not found: %s", results_file))
    }

    owsa_results <- readRDS(results_file)
    config <- readRDS(file.path(owsa_config$output_dir, "owsa_config.rds"))

  } else {

    # Run the full OWSA
    owsa_output <- run_owsa(
      config     = owsa_config,
      owsa_specs = owsa_param_specs
    )

    owsa_results <- owsa_output$results
    config <- owsa_output$config
  }

  # -------------------------------------------------------------------------
  # PHASE 2: Compile Results
  # -------------------------------------------------------------------------

  all_results <- compile_all_outcomes(owsa_results, owsa_param_specs, config)

  # -------------------------------------------------------------------------
  # PHASE 3: Export to Excel
  # -------------------------------------------------------------------------

  excel_file <- export_to_excel(all_results, config)

  # Parameter-activity (inert-parameter) check
  parameter_activity <- check_parameter_activity(all_results, owsa_param_specs, config)

  # -------------------------------------------------------------------------
  # PHASE 4: Generate Tornado Diagrams
  # -------------------------------------------------------------------------

  generate_all_tornados(all_results, config)

  # Also create combined tornado
  p_combined <- create_combined_tornado(all_results, config)
  combined_file <- file.path(config$output_dir, "tornado_combined.png")
  save_tornado(p_combined, combined_file, config)

  # -------------------------------------------------------------------------
  # PHASE 5: Threshold Analysis
  # -------------------------------------------------------------------------

  threshold_output <- run_threshold_analysis(
    all_results = all_results,
    config = config,
    thresholds = c(1, 5, 10, 15)
  )

  # Return results invisibly
  return(invisible(list(
    results = owsa_results,
    compiled = all_results,
    threshold = threshold_output,
    config = config
  )))
}
# =============================================================================
#                              EXECUTE
# =============================================================================

# Set OWSA_AUTORUN=FALSE in the environment to load functions without running.

if (!identical(Sys.getenv("OWSA_AUTORUN"), "FALSE")) {
  owsa_run <- run_full_owsa()
}
