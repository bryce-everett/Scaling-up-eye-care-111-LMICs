# =============================================================================
# Parameter-plumbing check
# =============================================================================
#
# Verifies that the following parameters reach the model through params and
# move its outcomes, and that the deterministic base case reproduces the
# published headline:
#
#   params$CHW_NR_NVL_uptake$adult_P1 / adult_P2
#       priority-specific uptake of on-the-spot near-vision spectacles by
#       adults screened by CHWs without a refractionist (P1 = low-income
#       countries, P2 = all others; base 0.24 / 0.65; PSA Uniform(0.15, 0.35)
#       and Uniform(0.50, 0.80), Table S24)
#   params$delivery$chw_per_pop40
#       adults aged 40+ per newly deployed CHW (base 10,000; PSA
#       Uniform(7,500, 12,500), Table S24)
#   platform quality factors (params$platform$*$quality_factor, RE/NVL base 0.9)
#   params$costing$postop_success_target (MIC cataract surgical success, base 0.80)
#
# Five deterministic model runs (~2 min each; data loaded once):
#   base        params as built by the model            -> published headline
#   zero_NVL    adult_P1 = adult_P2 = 0                  -> no adult NVL successes on CHW_NR
#   P1_0.35     adult_P1 raised to its PSA upper bound   -> P1 successes rise, P2 unchanged
#   P2_0.50     adult_P2 lowered to its PSA lower bound  -> P2 successes fall, P1 unchanged
#   CHW_12500   chw_per_pop40 raised to its upper bound  -> fewer CHWs: costs and benefits fall
#   Q_RE_0.5    all RE/NVL platform quality factors 0.5  -> RE/NVL successes and benefits fall
#   surg_0.6    postop_success_target 0.6                -> cataract successes fall

suppressPackageStartupMessages({
  library(dplyr)
  library(writexl)
})

results_dir <- if (dir.exists("../results")) "../results" else {
  if (!dir.exists("results")) dir.create("results", recursive = TRUE)
  "results"
}

# ---- base run (loads data, builds params) -----------------------------------
suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))
baseline_params <- params
df_UC_raw       <- readxl::read_excel(dp("master_UC.xlsx"))  # re-runs skip file loading

extract <- function(env) {
  with(env, {
    # per-CHW annual successes for adult NVL on the CHW-without-refractionist
    # platform, by priority group (df_CHW_VC_results carries condition, type_2,
    # priority_1 and CHW_NR_n_success)
    by_pri <- df_CHW_VC_results %>%
      filter(condition == "Near vision loss",
             type_2 %in% c("15 to 39", "40 to 64", "65 plus")) %>%
      group_by(priority_1) %>%
      summarise(succ = sum(CHW_NR_n_success, na.rm = TRUE), .groups = "drop")
    c(cost           = sum(df_CD_full$total_cost_fin, na.rm = TRUE),
      benefits       = sum(df_country_curr_prod$emp_gain, df_country_curr_prod$prod_gain,
                           df_country_curr_prod$care_gain, na.rm = TRUE) +
                       sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
                           df_model_school$total_1yr_28, df_model_school$total_1yr_29,
                           df_model_school$total_1yr_30, na.rm = TRUE),
      nvl_succ_NR_P1 = by_pri$succ[by_pri$priority_1 == 1],
      nvl_succ_NR_P2 = by_pri$succ[by_pri$priority_1 == 0],
      new_CHW_30     = sum(df_CHW_wf$new_CHW_30, na.rm = TRUE),
      re_nvl_succ_30 = sum(df_model_full$success_NVL_CHW_30, df_model_full$success_mobref_RE_30,
                           df_model_full$success_RE_opto_30, df_model_full$success_NVL_opto_30,
                           na.rm = TRUE),
      cat_succ_30    = sum(df_model_full$success_cat_surg_30, na.rm = TRUE),
      uptake_P1      = params$CHW_NR_NVL_uptake$adult_P1,
      uptake_P2      = params$CHW_NR_NVL_uptake$adult_P2,
      chw_per_pop40  = params$delivery$chw_per_pop40)
  })
}

run_with <- function(p) {
  env <- new.env(parent = globalenv())
  env$params <- p
  env$PSA_SKIP_DATA_LOADING <- TRUE
  suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", local = env)))
  extract(env)
}

base <- extract(globalenv())

p <- baseline_params; p$CHW_NR_NVL_uptake <- list(adult_P1 = 0, adult_P2 = 0)
zero <- run_with(p)
p <- baseline_params; p$CHW_NR_NVL_uptake$adult_P1 <- 0.35
hiP1 <- run_with(p)
p <- baseline_params; p$CHW_NR_NVL_uptake$adult_P2 <- 0.50
loP2 <- run_with(p)
p <- baseline_params; p$delivery$chw_per_pop40 <- 12500
chw <- run_with(p)
lower_q <- function(df) dplyr::mutate(df, quality_factor = dplyr::if_else(
  condition %in% c("Refractive disorders", "Near vision loss"), 0.5, quality_factor))
p <- baseline_params
p$platform$CHW_ref <- lower_q(p$platform$CHW_ref)
p$platform$CHW_NR  <- lower_q(p$platform$CHW_NR)
p$platform$VC      <- lower_q(p$platform$VC)
qre <- run_with(p)
p <- baseline_params; p$costing$postop_success_target <- 0.6
surg <- run_with(p)

# ---- checks -----------------------------------------------------------------
tab <- rbind(base = base, zero_NVL = zero, P1_0.35 = hiP1, P2_0.50 = loP2, CHW_12500 = chw,
             Q_RE_0.5 = qre, surg_0.6 = surg)
tab <- data.frame(run = rownames(tab), tab, BCR = tab[, "benefits"] / tab[, "cost"],
                  row.names = NULL)

same <- function(a, b) isTRUE(all.equal(unname(a), unname(b)))
checks <- c(
  base_headline_BCR_28.2        = abs(tab$BCR[1] - 28.18) < 0.05,
  base_uptake_is_0.24_0.65      = same(base["uptake_P1"], 0.24) && same(base["uptake_P2"], 0.65),
  base_chw_per_pop40_is_10000   = same(base["chw_per_pop40"], 10000),
  zero_removes_P1_successes     = same(zero["nvl_succ_NR_P1"], 0),
  zero_removes_P2_successes     = same(zero["nvl_succ_NR_P2"], 0),
  zero_lowers_benefits          = zero["benefits"] < base["benefits"],
  P1_up_raises_P1_successes     = hiP1["nvl_succ_NR_P1"] > base["nvl_succ_NR_P1"],
  P1_up_leaves_P2_unchanged     = same(hiP1["nvl_succ_NR_P2"], base["nvl_succ_NR_P2"]),
  P1_up_changes_BCR             = !same(tab$BCR[3], tab$BCR[1]),
  P2_down_lowers_P2_successes   = loP2["nvl_succ_NR_P2"] < base["nvl_succ_NR_P2"],
  P2_down_leaves_P1_unchanged   = same(loP2["nvl_succ_NR_P1"], base["nvl_succ_NR_P1"]),
  P2_down_changes_BCR           = !same(tab$BCR[4], tab$BCR[1]),
  CHW_up_reduces_new_CHWs       = chw["new_CHW_30"] < base["new_CHW_30"],
  CHW_up_lowers_costs           = chw["cost"] < base["cost"],
  CHW_up_lowers_benefits        = chw["benefits"] < base["benefits"],
  Q_down_lowers_RE_NVL_success  = qre["re_nvl_succ_30"] < base["re_nvl_succ_30"],
  Q_down_leaves_cataract        = same(qre["cat_succ_30"], base["cat_succ_30"]),
  Q_down_lowers_benefits        = qre["benefits"] < base["benefits"],
  surg_down_lowers_cat_success  = surg["cat_succ_30"] < base["cat_succ_30"],
  surg_down_leaves_RE_NVL       = same(surg["re_nvl_succ_30"], base["re_nvl_succ_30"])
)

write_xlsx(list(runs = tab,
                checks = data.frame(check = names(checks), passed = unname(checks))),
           file.path(results_dir, "Uptake_plumbing_check.xlsx"))

if (!all(checks)) {
  stop("Parameter plumbing check FAILED: ",
       paste(names(checks)[!checks], collapse = ", "))
}
