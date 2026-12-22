# ========================== Structural Scenario Analysis ======================

# Sources the model once, then recomputes the benefit-cost ratio
# (BCR) under alternative structural assumptions and writes a single consolidated
# table

suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))

baseline_params <- params
df_UC_raw       <- readxl::read_excel(dp("master_UC.xlsx"))  # PSA-only object name; lets re-runs reuse loaded data

# =============================== 1. Benefit categories ========================

base_ben <- emp_total + prod_total + care_total + edu_total   # == ben_total
secure_ben <- prod_total + edu_total                          # occ. productivity + learning

# =============================== 2. Re-run harness ============================

# Re-runs the full model with an overridden parameter list
run_model_scenario <- function(p, model_path = "IC_Model_final_CO.R") {
  env <- new.env(parent = globalenv())
  env$params <- p
  env$PSA_SKIP_DATA_LOADING <- TRUE
  suppressWarnings(suppressMessages(source(model_path, local = env)))
  with(env, {
    emp  <- sum(df_country_curr_prod$emp_gain,  na.rm = TRUE)
    prod <- sum(df_country_curr_prod$prod_gain, na.rm = TRUE)
    care <- sum(df_country_curr_prod$care_gain, na.rm = TRUE)
    edu  <- sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
                df_model_school$total_1yr_28, df_model_school$total_1yr_29,
                df_model_school$total_1yr_30, na.rm = TRUE)
    cost <- sum(df_CD_full$total_cost_fin, na.rm = TRUE)
    c(benefits = emp + prod + care + edu, cost = cost)
  })
}

# ================ 3. Scenario d: lower uptake & adherence =====================

# All uptake, referral-success and treatment-quality (adherence) parameters are
# set to their lower bounds simultaneously
lower_quality <- function(df) {
  df %>% mutate(quality_factor = case_when(
    condition %in% c("Refractive disorders", "Near vision loss") ~ 0.83,  # base case 0.90
    condition == "Cataract"                                      ~ 0.70,  # base case 0.80
    TRUE ~ quality_factor))
}

p_d <- baseline_params

# CHW with refractionist (carries priority_group)
p_d$platform$CHW_ref <- baseline_params$platform$CHW_ref %>%
  mutate(
    uptake = case_when(
      type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ 0.25,
      type_2 == "5 to 14" & condition == "Cataract" & priority_group == "priority_1"      ~ 0.15,
      type_2 == "5 to 14" & condition == "Cataract" & priority_group == "priority_2"      ~ 0.35,
      type_2 != "5 to 14" & condition == "Refractive disorders" & priority_group == "priority_1" ~ 0.20,
      type_2 != "5 to 14" & condition == "Refractive disorders" & priority_group == "priority_2" ~ 0.50,
      type_2 != "5 to 14" & condition == "Near vision loss"     & priority_group == "priority_1" ~ 0.15,
      type_2 != "5 to 14" & condition == "Near vision loss"     & priority_group == "priority_2" ~ 0.50,
      type_2 != "5 to 14" & condition == "Cataract"             & priority_group == "priority_1" ~ 0.15,
      type_2 != "5 to 14" & condition == "Cataract"             & priority_group == "priority_2" ~ 0.35,
      TRUE ~ uptake),
    ref_success = case_when(
      type_2 == "5 to 14" & priority_group == "priority_1" & condition == "Refractive disorders" ~ 0.15,
      type_2 == "5 to 14" & priority_group == "priority_1" & condition == "Near vision loss"     ~ 0.15,
      type_2 == "5 to 14" & priority_group == "priority_1" & condition == "Cataract"             ~ 0.40,
      type_2 != "5 to 14" & priority_group == "priority_1" & condition == "Refractive disorders" ~ 0.60,
      type_2 != "5 to 14" & priority_group == "priority_1" & condition == "Cataract"             ~ 0.40,
      TRUE ~ ref_success)) %>%
  lower_quality()

# Vision centre (no priority_group; referral happens on the spot, ref_success = 1)
p_d$platform$VC <- baseline_params$platform$VC %>%
  mutate(
    uptake = case_when(
      type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ 0.25,
      type_2 == "5 to 14" & condition == "Cataract"                                      ~ 0.35,
      type_2 != "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ 0.50,
      type_2 != "5 to 14" & condition == "Cataract"                                      ~ 0.35,
      TRUE ~ uptake)) %>%
  lower_quality()

# CHW without refractionist (no priority_group)
p_d$platform$CHW_NR <- baseline_params$platform$CHW_NR %>%
  mutate(
    uptake = case_when(
      type_2 == "5 to 14" & condition %in% c("Refractive disorders", "Near vision loss") ~ 0.25,
      type_2 == "5 to 14" & condition == "Cataract"                                      ~ 0.40,
      type_2 != "5 to 14" & condition == "Refractive disorders"                          ~ 0.60,
      type_2 != "5 to 14" & condition == "Cataract"                                      ~ 0.40,
      TRUE ~ uptake),
    ref_success = case_when(
      type_2 == "5 to 14"                                       ~ 0.15,
      type_2 != "5 to 14" & condition != "Near vision loss"     ~ 0.15,
      TRUE ~ ref_success)) %>%
  lower_quality()

# Adult NVL uptake on the CHW_NR platform is priority-specific and held in
# params$CHW_NR_NVL_uptake (not in the platform table): lower it to the same
# bounds used for the CHW_ref adult NVL cells above (P1 0.24 -> 0.15; P2 0.65 -> 0.50)
p_d$CHW_NR_NVL_uptake <- list(adult_P1 = 0.15, adult_P2 = 0.50)

d <- run_model_scenario(p_d)

# ================ 3b. Scenario e: alternative discount rates ==================

# Apply a single flat rate to all countries (3%, 5%, 8%)
flat_model_src <- gsub(
  "pmax((disc_growth - 1) * params$benefits$disc_mult + 0.01, 1e-8)",
  "params$benefits$flat_disc_rate",
  readLines("IC_Model_final_CO.R"), fixed = TRUE)
stopifnot(sum(flat_model_src != readLines("IC_Model_final_CO.R")) == 1L)
flat_model_path <- tempfile(fileext = ".R")
writeLines(flat_model_src, flat_model_path)

run_flat_disc <- function(rate) {
  p <- baseline_params
  p$benefits$flat_disc_rate <- rate
  run_model_scenario(p, model_path = flat_model_path)
}
e3 <- run_flat_disc(0.03)
e5 <- run_flat_disc(0.05)
e8 <- run_flat_disc(0.08)

# ================= 3c. Scenario i: alternative LIC packages ===================

# Base case: low-income countries (LICs) implement only interventions 1 and 2
# Two alternative packages are tested:
#   i1: LICs additionally receive interventions 3 and 4, but NOT 5 and 6
#   i2: LICs receive all six interventions

model_lines <- readLines("IC_Model_final_CO.R")
patch <- function(lines, old, new, expect) {
  n <- sum(vapply(gregexpr(old, lines, fixed = TRUE),
                  function(m) if (m[1] == -1L) 0L else length(m), integer(1)))
  stopifnot(n == expect)
  gsub(old, new, lines, fixed = TRUE)
}

# ---- i1: give LICs interventions 3 & 4 (decoupled from uptake and quality) --
i1_lines <- model_lines
# Intervention 3: optometrist workforce expansion + raised exam ceiling (4000->4800)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, opto_increase, 0)",     "opto_increase",     1)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, opto_increase * 2, 0)", "opto_increase * 2", 1)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, opto_increase * 3, 0)", "opto_increase * 3", 1)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, opto_increase * 4, 0)", "opto_increase * 4", 1)
i1_lines <- patch(i1_lines, "priority_1 == 1 ~ P1_ceiling", "priority_1 == 1 ~ P2_ceiling", 2)
# Intervention 4: ophthalmologist expansion + surgical productivity (1.2->1.5) + capacity (600->800)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, ophth_increase, 0)",     "ophth_increase",     1)
i1_lines <- patch(i1_lines, "if_else(priority_1 == 0, ophth_increase * 2, 0)", "ophth_increase * 2", 1)
i1_lines <- patch(i1_lines, "ophth_increase = case_when(priority_1 == 1 ~ 0,",
                            "ophth_increase = case_when(priority_1 == 1 ~ ophth_n * ophth_growth,", 1)
i1_lines <- patch(i1_lines, "priority_1 == 1 ~ 1.2", "priority_1 == 1 ~ 1.5", 1)
i1_lines <- patch(i1_lines, "priority_1 == 1 ~ 600", "priority_1 == 1 ~ 800", 1)
i1_path <- tempfile(fileext = ".R"); writeLines(i1_lines, i1_path)

# ---- i2: give LICs all six interventions (priority 2 throughout) ------------
i2_lines <- model_lines
i2_lines <- patch(i2_lines, 'priority_1 = case_when(income_subgroup == "Low income" ~ 1,',
                            "priority_1 = case_when(FALSE ~ 1,", 1)
i2_lines <- patch(i2_lines, 'priority_2 = case_when(income_subgroup == "Low income" ~ 0,',
                            "priority_2 = case_when(FALSE ~ 0,", 1)
i2_lines <- patch(i2_lines, 'priority_1 = if_else(income_subgroup == "Low income", 1, 0),',
                            "priority_1 = if_else(FALSE, 1, 0),", 1)
i2_lines <- patch(i2_lines, 'priority_2 = if_else(income_subgroup != "Low income", 1, 0),',
                            "priority_2 = if_else(TRUE, 1, 0),", 1)
i2_lines <- patch(i2_lines, 'income_subgroup != "Low income" ~', "TRUE ~", 15)
i2_path <- tempfile(fileext = ".R"); writeLines(i2_lines, i2_path)

run_env <- function(model_path) {
  env <- new.env(parent = globalenv())
  env$params <- baseline_params
  env$PSA_SKIP_DATA_LOADING <- TRUE
  suppressWarnings(suppressMessages(source(model_path, local = env)))
  env
}

# Benefits and costs split by income group
summarise_scn <- function(env_) {
  g    <- function(x) get(x, envir = env_)
  cls  <- g("df_classification") %>% dplyr::distinct(country_code, income_subgroup)
  benc <- g("df_country_curr_prod") %>% dplyr::group_by(country_code) %>%
            dplyr::summarise(ben = sum(emp_gain + prod_gain + care_gain, na.rm = TRUE), .groups = "drop")
  educ <- g("df_model_school") %>% dplyr::group_by(country_code) %>%
            dplyr::summarise(edu = sum(total_1yr_26, total_1yr_27, total_1yr_28,
                                       total_1yr_30, total_1yr_29, na.rm = TRUE), .groups = "drop")
  cstc <- g("df_CD_full") %>% dplyr::group_by(country_code) %>%
            dplyr::summarise(cst = sum(total_cost_fin, na.rm = TRUE), .groups = "drop")
  cstc %>%
    dplyr::left_join(cls,  by = "country_code") %>%
    dplyr::left_join(benc, by = "country_code") %>%
    dplyr::left_join(educ, by = "country_code") %>%
    dplyr::mutate(dplyr::across(c(ben, edu, cst), ~ tidyr::replace_na(., 0)),
                  grp = ifelse(income_subgroup == "Low income", "LIC", "nonLIC")) %>%
    dplyr::group_by(grp) %>%
    dplyr::summarise(benefits = sum(ben + edu), cost = sum(cst), .groups = "drop")
}

env_i1 <- run_env(i1_path)   # kept: section 6 reads LIC detail from these envs
env_i2 <- run_env(i2_path)
s_base <- summarise_scn(globalenv())
s_i1   <- summarise_scn(env_i1)
s_i2   <- summarise_scn(env_i2)

# Verify: base split reconciles to headline totals, and non-LIC is unchanged.
stopifnot(isTRUE(all.equal(sum(s_base$benefits), base_ben,  tolerance = 1e-6)),
          isTRUE(all.equal(sum(s_base$cost),     cost_total, tolerance = 1e-6)))
nonLIC <- function(s) as.numeric(s[s$grp == "nonLIC", c("benefits", "cost")])
stopifnot(isTRUE(all.equal(nonLIC(s_base), nonLIC(s_i1), tolerance = 1e-6)),
          isTRUE(all.equal(nonLIC(s_base), nonLIC(s_i2), tolerance = 1e-6)))
i1 <- c(benefits = sum(s_i1$benefits), cost = sum(s_i1$cost))
i2 <- c(benefits = sum(s_i2$benefits), cost = sum(s_i2$cost))

# ===================== 3d. Fixed existing-service capacity ====================
# (alternative baselines 3d-3f are implemented through the model's
#  params$counterfactual$prev_mult hook: counterfactual stocks, flows and the
#  screening yield all follow the alternative trajectory)

FIXCAP_FLOOR <- FALSE   # TRUE => pmax(m, 1): make fixed capacity strictly pessimistic

# eCSC country table, rebuilt from the RAAB survey file, regional-median-imputed
ecsc_surv <- readxl::read_excel(dp("eCSC_CSC_table.xlsx")) %>%
  dplyr::filter(!is.na(country_code)) %>%
  dplyr::transmute(country_code, eCSC_survey = adjusted_eCSC_percent / 100) %>%
  dplyr::distinct(country_code, .keep_all = TRUE)
fc_reg <- df_classification %>%
  dplyr::filter(country_code %in% df_IC$country_code) %>%
  dplyr::select(country_code, region)
fc_regmed <- fc_reg %>% dplyr::inner_join(ecsc_surv, by = "country_code") %>%
  dplyr::group_by(region) %>%
  dplyr::summarise(eCSC_reg = median(eCSC_survey, na.rm = TRUE), .groups = "drop")
ecsc_ic <- fc_reg %>%
  dplyr::left_join(ecsc_surv, by = "country_code") %>%
  dplyr::left_join(fc_regmed, by = "region") %>%
  dplyr::mutate(eCSC = dplyr::coalesce(eCSC_survey, eCSC_reg)) %>%
  dplyr::select(country_code, eCSC)
stopifnot(nrow(ecsc_ic) == 111L, !any(is.na(ecsc_ic$eCSC)))

# coverage-erosion multipliers from baseline burden growth (df_model_drivers)
fc_erec <- df_eREC %>% dplyr::ungroup() %>% dplyr::select(country_code, eREC_23)
fc_mult <- df_model_country %>% dplyr::ungroup() %>%
  dplyr::select(country_code, dplyr::all_of(c(paste0("RE_n_",  25:30),
                                              paste0("NVL_n_", 25:30),
                                              paste0("cat_n_", 25:30)))) %>%
  dplyr::left_join(fc_erec, by = "country_code") %>%
  dplyr::left_join(ecsc_ic, by = "country_code")
stopifnot(nrow(fc_mult) == 111L, !any(is.na(fc_mult$eREC_23)), !any(is.na(fc_mult$eCSC)),
          !any(is.na(as.matrix(fc_mult[paste0("NVL_n_", 25:30)]))))

fc_ramp <- c(1, 2, 3, 4, 5)                       # 2026-2030 workforce ramp weights
fc_m <- function(b25, bt, cov) {
  g <- bt / b25; m <- (1 - cov / g) / (1 - cov)
  m[!is.finite(m)] <- 1
  if (FIXCAP_FLOOR) pmax(m, 1) else m
}
for (yy in 26:30) {
  fc_mult[[paste0("mRE_",  yy)]] <- fc_m(fc_mult$RE_n_25,  fc_mult[[paste0("RE_n_",  yy)]], fc_mult$eREC_23)
  fc_mult[[paste0("mNVL_", yy)]] <- fc_m(fc_mult$NVL_n_25, fc_mult[[paste0("NVL_n_", yy)]], fc_mult$eREC_23)
  fc_mult[[paste0("mCat_", yy)]] <- fc_m(fc_mult$cat_n_25, fc_mult[[paste0("cat_n_", yy)]], fc_mult$eCSC)
}
fc_mult$mbarRE  <- as.numeric(as.matrix(fc_mult[paste0("mRE_",  26:30)]) %*% fc_ramp) / sum(fc_ramp)
fc_mult$mbarNVL <- as.numeric(as.matrix(fc_mult[paste0("mNVL_", 26:30)]) %*% fc_ramp) / sum(fc_ramp)
fc_mult$mbarCat <- as.numeric(as.matrix(fc_mult[paste0("mCat_", 26:30)]) %*% fc_ramp) / sum(fc_ramp)


# ---- counterfactual-table builders (model hook params$counterfactual$prev_mult)
# Alternative baselines are passed to the model through its native hook (see
# IC_Model_final_CO.R, Section 2, "Counterfactual prevalence trajectory"):
# a country x condition table of year-specific multipliers on the counterfactual
# prevalence rate (m_26..m_30), the workforce-ramp-weighted average applied at
# the per-worker screening-yield step (m_yield), and the multiplier on the
# volume of spectacles dispensed by existing refractive-error services
# (v_26..v_30). The counterfactual stocks, annual flows, with-investment stocks,
# cases averted and the stock-based non-monetised outcomes then follow from the
# model itself; no model text is patched for these scenarios.
cf_causes <- c(RE = "Refractive disorders", NVL = "Near vision loss", Cat = "Cataract")
cf_mat <- function(prefix) {                # 111 x 5 matrix of fc_mult columns prefix_26..prefix_30
  m <- as.matrix(fc_mult[paste0(prefix, "_", 26:30)])
  dimnames(m) <- list(fc_mult$country_code, 26:30)
  m
}
build_prev_mult <- function(m_list, v_list) {
  do.call(rbind, lapply(names(cf_causes), function(k) {
    m <- m_list[[k]]; v <- v_list[[k]]
    stopifnot(identical(dim(m), c(111L, 5L)), identical(dim(v), c(111L, 5L)),
              identical(rownames(m), fc_mult$country_code),
              identical(rownames(v), fc_mult$country_code),
              all(is.finite(m)), all(m > 0), all(is.finite(v)), all(v > 0))
    out <- data.frame(country_code = fc_mult$country_code, cause_name = cf_causes[[k]],
                      stringsAsFactors = FALSE)
    for (j in 1:5) out[[paste0("m_", 25 + j)]] <- unname(m[, j])
    out$m_yield <- as.numeric(m %*% fc_ramp) / sum(fc_ramp)
    for (j in 1:5) out[[paste0("v_", 25 + j)]] <- unname(v[, j])
    out
  }))
}
cf_cols_all <- c(paste0("m_", 26:30), "m_yield", paste0("v_", 26:30))

run_baseline <- function(tbl) {
  p <- baseline_params
  p$counterfactual <- list(prev_mult = tbl)
  env <- new.env(parent = globalenv())
  env$params <- p
  env$PSA_SKIP_DATA_LOADING <- TRUE
  suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", local = env)))
  env
}
sec_extract <- function(env_) with(env_, {
  emp  <- sum(df_country_curr_prod$emp_gain,  na.rm = TRUE)
  prod <- sum(df_country_curr_prod$prod_gain, na.rm = TRUE)
  care <- sum(df_country_curr_prod$care_gain, na.rm = TRUE)
  edu  <- sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
              df_model_school$total_1yr_28, df_model_school$total_1yr_29,
              df_model_school$total_1yr_30, na.rm = TRUE)
  cost <- sum(df_CD_full$total_cost_fin, na.rm = TRUE)
  c(benefits = emp + prod + care + edu, cost = cost)
})
# stock diagnostics: 2030 counterfactual and with-investment burden by condition
baseline_diag <- function(env_, label) {
  d  <- dplyr::ungroup(get("df_model_country", envir = env_))
  b  <- sec_extract(env_)
  cf <- c(RE = sum(d$RE_n_30, na.rm = TRUE), NVL = sum(d$NVL_n_30, na.rm = TRUE),
          Cat = sum(d$cat_n_30, na.rm = TRUE))
  ic <- c(RE = sum(d$ICP_RE_30, na.rm = TRUE), NVL = sum(d$ICP_NVL_30, na.rm = TRUE),
          Cat = sum(d$ICP_cat_30, na.rm = TRUE))
  data.frame(scenario = label,
             benefits_bn = unname(b["benefits"]) / 1e9, cost_bn = unname(b["cost"]) / 1e9,
             BCR = unname(b["benefits"] / b["cost"]),
             CF_2030_RE_m = cf[["RE"]] / 1e6, CF_2030_NVL_m = cf[["NVL"]] / 1e6,
             CF_2030_Cat_m = cf[["Cat"]] / 1e6, CF_2030_total_m = sum(cf) / 1e6,
             IC_2030_total_m = sum(ic) / 1e6,
             averted_2030_m = (sum(cf) - sum(ic)) / 1e6,
             pct_reduction_2030 = 100 * (sum(cf) - sum(ic)) / sum(cf),
             stringsAsFactors = FALSE)
}

# ---- fixed capacity and the one-parameter family ---------------------------
# g_t: growth in need relative to 2025 (base-case counterfactual stock, which
#      grows with the population at constant prevalence), per country and condition
# m_t: fixed-capacity erosion factor (1 - c/g_t)/(1 - c) computed above (fc_m)
# The family in which the volume of corrections delivered by existing services
# grows at lambda x the growth in need has
#   m_t(lambda) = (1 - lambda) m_t + lambda
#   v_t(lambda) = (1 + lambda (g_t - 1)) / g_t   (existing volume relative to the base case)
# lambda = 1 is the base case (identity), 0 fixed capacity, 1/2 half-pace
# growth, 2 modest secular improvement. v_t enters only through the existing
# refractive-error service volumes the model derives from the uncorrected stock.
fc_g  <- list(RE  = cf_mat("RE_n")  / fc_mult$RE_n_25,
              NVL = cf_mat("NVL_n") / fc_mult$NVL_n_25,
              Cat = cf_mat("cat_n") / fc_mult$cat_n_25)
fc_mm <- list(RE = cf_mat("mRE"), NVL = cf_mat("mNVL"), Cat = cf_mat("mCat"))
stopifnot(all(unlist(fc_g) > 0.5))          # keeps v(lambda = 2) positive
if (FIXCAP_FLOOR) warning("FIXCAP_FLOOR = TRUE: m is floored at 1 but v is not; ",
                          "the family is internally consistent only with FIXCAP_FLOOR = FALSE")
# Coverage cannot exceed 100%: where the family would carry the corrected
# volume above need, the uncorrected stock is floored at CF_FLOOR of its
# base-case value and the existing-service volume is capped at need (v <= 1/c).
# Affected cells are recorded on the table (attribute "clamped").
CF_FLOOR <- 0.01
cf_cov   <- list(RE = fc_mult$eREC_23, NVL = fc_mult$eREC_23, Cat = fc_mult$eCSC)
cf_n25   <- list(RE = fc_mult$RE_n_25, NVL = fc_mult$NVL_n_25, Cat = fc_mult$cat_n_25)
family_table <- function(lam) {
  m <- lapply(fc_mm, function(mm) (1 - lam) * mm + lam)
  v <- lapply(fc_g,  function(g) (1 + lam * (g - 1)) / g)
  clamped <- data.frame()
  for (k in names(m)) {
    low <- m[[k]] < CF_FLOOR
    if (any(low)) {
      rows <- which(apply(low, 1, any))
      clamped <- rbind(clamped, data.frame(
        cause_name = cf_causes[[k]], cells = sum(low), countries = length(rows),
        share_of_2025_stock = sum(cf_n25[[k]][rows]) / sum(cf_n25[[k]])))
      m[[k]][low] <- CF_FLOOR
    }
    v[[k]] <- pmin(v[[k]], 1 / cf_cov[[k]])
  }
  v$NVL[] <- 1; v$Cat[] <- 1                    # v enters for refractive error only
  tbl <- build_prev_mult(m, v)
  attr(tbl, "clamped") <- clamped
  tbl
}

# identity gate: an all-ones table must reproduce the base case exactly, and
# lambda = 1 must be the identity up to floating point
ones_mat <- matrix(1, 111, 5, dimnames = list(fc_mult$country_code, 26:30))
identity_tbl <- build_prev_mult(list(RE = ones_mat, NVL = ones_mat, Cat = ones_mat),
                                list(RE = ones_mat, NVL = ones_mat, Cat = ones_mat))
stopifnot(isTRUE(all.equal(as.matrix(family_table(1)[cf_cols_all]),
                           as.matrix(identity_tbl[cf_cols_all]), tolerance = 1e-12,
                           check.attributes = FALSE)))
id_env <- run_baseline(identity_tbl)
stopifnot(isTRUE(all.equal(unname(sec_extract(id_env)), unname(sec_extract(globalenv())))))
stopifnot(isTRUE(all.equal(baseline_diag(id_env, "id")[-1], baseline_diag(globalenv(), "id")[-1])))
rm(id_env)

# consistency of m_yield with the ramp-weighted multipliers above (same formula)
stopifnot(isTRUE(all.equal(family_table(0)$m_yield,
                           c(fc_mult$mbarRE, fc_mult$mbarNVL, fc_mult$mbarCat))))

stopifnot(nrow(attr(family_table(1), "clamped")) == 0)

# fixed capacity (lambda = 0)
fc_tbl <- family_table(0)
fc_env <- run_baseline(fc_tbl)
fixcap <- sec_extract(fc_env)

# the counterfactual 2030 stock must move for every condition
fc_chk <- baseline_diag(fc_env, "fc"); base_chk <- baseline_diag(globalenv(), "base")
stopifnot(fc_chk$CF_2030_RE_m  != base_chk$CF_2030_RE_m,
          fc_chk$CF_2030_NVL_m != base_chk$CF_2030_NVL_m,
          fc_chk$CF_2030_Cat_m != base_chk$CF_2030_Cat_m)

# keep only what later sections need, then free the multi-GB model environment
# (six full environments at once exceed the 48 GB vector-memory limit)
fc_diag <- baseline_diag(fc_env, "fixed_capacity")
fc_surg <- dplyr::ungroup(fc_env$df_surg_constraint)
rm(fc_env); invisible(gc(FALSE))

# ========== 3e. Alternative baselines: modest secular improvement =============

# Members of the one-parameter family defined in 3d:
#   lambda = 2:   modest secular improvement in coverage - existing services
#                 outpace need and coverage rises (reflection of fixed capacity
#                 about the base case).
#   lambda = 1/2: existing service volumes grow at half the pace of need
#                 (midpoint between fixed capacity and the base case).

run_baseline_lambda <- function(lam, label) {
  tbl <- family_table(lam)
  stopifnot(all(as.matrix(tbl[cf_cols_all]) > 0))
  env <- run_baseline(tbl)
  out <- list(res = sec_extract(env), surg = dplyr::ungroup(env$df_surg_constraint),
              tbl = tbl, diag = baseline_diag(env, label))
  rm(env); invisible(gc(FALSE))
  out
}

sec_run <- run_baseline_lambda(2,   "secular_improvement")
mid_run <- run_baseline_lambda(0.5, "half_pace_growth")
secimp  <- sec_run$res
midpt   <- mid_run$res

# ============== 3f. Region-/income-group-specific coverage trajectories =======
#
# Alternative baseline. Instead of holding age-specific prevalence constant, the 
# counterfactual lets age-specific prevalence follow the observed secular trend 
# of each country's region or income group.

# ---- GBD trend inputs: clean and relabel to the model's own group names -----
gbd_region_map <- c(
  "East Asia & Pacific - WB"        = "East Asia & Pacific",
  "Europe & Central Asia - WB"      = "Europe & Central Asia",
  "Latin America & Caribbean - WB"  = "Latin America & Caribbean",
  "Middle East & North Africa - WB" = "Middle East & North Africa",
  "North America"                   = "North America",
  "South Asia - WB"                 = "South Asia",
  "Sub-Saharan Africa - WB"         = "Sub-Saharan Africa")
gbd_income_map <- c(
  "World Bank High Income"          = "High income",
  "World Bank Upper Middle Income"  = "Upper middle income",
  "World Bank Lower Middle Income"  = "Lower middle income",
  "World Bank Low Income"           = "Low income")
gbd_cause_map <- c(
  "Refraction disorders"            = "Refractive disorders",                   # align GBD spelling to code
  "Near vision loss"                = "Near vision loss",
  "Cataract"                        = "Cataract")                               # 3 modelled conditions

gbd_fit_years  <- c(2017L, 2018L, 2019L, 2022L, 2023L) # COVID-excluded window
gbd_ref_year   <- 2025L                                # base year for the trend
gbd_ramp_years <- 2026:2030                            # ramp-weighted like 3d

gbd_raw <- readxl::read_excel(dp("GBD_prevalence_WB_trends.xlsx"))
stopifnot(all(names(gbd_region_map) %in% gbd_raw$location_name),
          all(names(gbd_income_map) %in% gbd_raw$location_name))

gbd_long <- gbd_raw %>%
  dplyr::filter(cause_name %in% names(gbd_cause_map)) %>%
  dplyr::transmute(location_name = as.character(location_name),
                   cause = dplyr::recode(as.character(cause_name), !!!gbd_cause_map),
                   year  = as.integer(year),
                   val   = as.numeric(val))
gbd_grouped <- dplyr::bind_rows(
  gbd_long %>% dplyr::filter(location_name %in% names(gbd_region_map)) %>%
    dplyr::mutate(grouping = "region",
                  group = dplyr::recode(location_name, !!!gbd_region_map)),
  gbd_long %>% dplyr::filter(location_name %in% names(gbd_income_map)) %>%
    dplyr::mutate(grouping = "income",
                  group = dplyr::recode(location_name, !!!gbd_income_map)))

# ---- log-linear slope per group x cause; ramp-weighted prevalence multiplier -
gbd_slope <- gbd_grouped %>%
  dplyr::filter(year %in% gbd_fit_years) %>%
  dplyr::group_by(grouping, group, cause) %>%
  dplyr::summarise(b = coef(lm(log(val) ~ year))[["year"]], .groups = "drop")
stopifnot(all(is.finite(gbd_slope$b)))
gbd_mult <- gbd_slope %>%
  dplyr::mutate(mbar = vapply(b, function(bb)
    sum(fc_ramp * exp(bb * (gbd_ramp_years - gbd_ref_year))) / sum(fc_ramp),
    numeric(1)))

# ---- map each modelled country to its region / income group -----------------
cc_class <- df_classification %>%
  dplyr::filter(country_code %in% df_IC$country_code) %>%
  dplyr::distinct(country_code, region, income_subgroup)
stopifnot(nrow(cc_class) == dplyr::n_distinct(df_IC$country_code),
          !any(is.na(cc_class$region)), !any(is.na(cc_class$income_subgroup)),
          all(cc_class$region %in% gbd_mult$group[gbd_mult$grouping == "region"]),
          all(cc_class$income_subgroup %in% gbd_mult$group[gbd_mult$grouping == "income"]))


# ---- year-specific multipliers exp(b (t - 2025)) per country x condition -----
# Each modelled country inherits the fitted log-linear rate of change of its
# World Bank region (respectively income group) for each condition; the same
# proportional change is applied to every age/sex/severity cell (the trends are
# estimated on age-standardised rates). Existing-service volumes follow need
# as in the base case (v = 1): the trajectory is applied to the uncorrected
# prevalence rate itself.
traj_mat <- function(grp, key_col, cause_label) {
  lut    <- gbd_slope %>% dplyr::filter(grouping == grp, cause == cause_label)
  bvec   <- setNames(lut$b, lut$group)
  labels <- setNames(cc_class[[key_col]], cc_class$country_code)
  bb     <- unname(bvec[labels[fc_mult$country_code]])
  stopifnot(length(bb) == 111L, !any(is.na(bb)))
  m <- outer(bb, gbd_ramp_years - gbd_ref_year, function(b, dt) exp(b * dt))
  dimnames(m) <- list(fc_mult$country_code, 26:30)
  m
}
traj_table <- function(grp, key_col) build_prev_mult(
  list(RE = traj_mat(grp, key_col, cf_causes[["RE"]]),
       NVL = traj_mat(grp, key_col, cf_causes[["NVL"]]),
       Cat = traj_mat(grp, key_col, cf_causes[["Cat"]])),
  list(RE = ones_mat, NVL = ones_mat, Cat = ones_mat))
region_tbl <- traj_table("region", "region")
income_tbl <- traj_table("income", "income_subgroup")

# m_yield must equal the group-level ramp-weighted multiplier computed above
chk_grp <- cc_class$region[match(fc_mult$country_code, cc_class$country_code)]
chk_lut <- gbd_mult %>% dplyr::filter(grouping == "region", cause == cf_causes[["Cat"]])
stopifnot(isTRUE(all.equal(
  region_tbl$m_yield[region_tbl$cause_name == cf_causes[["Cat"]]],
  unname(setNames(chk_lut$mbar, chk_lut$group)[chk_grp]))))

region_env  <- run_baseline(region_tbl)
region_traj <- sec_extract(region_env)
region_diag <- baseline_diag(region_env, "region_trajectory")
rm(region_env); invisible(gc(FALSE))
income_env  <- run_baseline(income_tbl)
income_traj <- sec_extract(income_env)
income_diag <- baseline_diag(income_env, "income_trajectory")
rm(income_env); invisible(gc(FALSE))

# ---- stock-level diagnostics for all alternative baselines -------------------
alt_baseline_diag <- rbind(
  baseline_diag(globalenv(),  "base"),
  fc_diag,
  mid_run$diag,
  sec_run$diag,
  region_diag,
  income_diag)
for (v in c("CF_2030_RE_m", "CF_2030_NVL_m", "CF_2030_Cat_m", "CF_2030_total_m",
            "benefits_bn", "cost_bn", "averted_2030_m")) {
  alt_baseline_diag[[paste0(v, "_vs_base_pct")]] <-
    100 * (alt_baseline_diag[[v]] / alt_baseline_diag[[v]][1] - 1)
}
mult_summary <- function(tbl, label) tbl %>%
  dplyr::group_by(cause_name) %>%
  dplyr::summarise(m_yield_median = median(m_yield), m_yield_min = min(m_yield),
                   m_yield_max = max(m_yield), m_30_median = median(m_30),
                   m_30_min = min(m_30), m_30_max = max(m_30),
                   v_30_median = median(v_30), v_30_min = min(v_30), .groups = "drop") %>%
  dplyr::mutate(scenario = label, .before = 1)
clamp_summary <- function(tbl, label) {
  cl <- attr(tbl, "clamped")
  if (is.null(cl) || nrow(cl) == 0) return(NULL)
  dplyr::mutate(cl, scenario = label, .before = 1)
}
alt_baseline_clamped <- dplyr::bind_rows(
  clamp_summary(fc_tbl,      "fixed_capacity"),
  clamp_summary(mid_run$tbl, "half_pace_growth"),
  clamp_summary(sec_run$tbl, "secular_improvement"))
if (nrow(alt_baseline_clamped) == 0)
  alt_baseline_clamped <- data.frame(scenario = character(), cause_name = character(),
                                     cells = integer(), countries = integer(),
                                     share_of_2025_stock = numeric())
alt_baseline_mult <- dplyr::bind_rows(
  mult_summary(fc_tbl,      "fixed_capacity"),
  mult_summary(mid_run$tbl, "half_pace_growth"),
  mult_summary(sec_run$tbl, "secular_improvement"),
  mult_summary(region_tbl,  "region_trajectory"),
  mult_summary(income_tbl,  "income_trajectory"))

# =============================== 4. Consolidated table =======================

scenario_bcr <- tibble::tibble(
  scenario     = c("base", "excl_occ_prod", "excl_learning", "secure_only", "low_uptake_adherence",
                   "disc_3pct", "disc_5pct", "disc_8pct", "LIC_int_1to4", "LIC_all_six",
                   "fixed_capacity", "half_pace_growth", "secular_improvement",
                   "region_trajectory", "income_trajectory"),
  label        = c("Base case (all monetised benefits)",
                   "Exclude occupational productivity benefits",
                   "Exclude learning benefits",
                   "Causally secure benefit categories only",
                   "Lower uptake and adherence",
                   "Flat discount rate, 3% (benefits only)",
                   "Flat discount rate, 5% (benefits only)",
                   "Flat discount rate, 8% (benefits only)",
                   "Low-income countries add refraction and surgical capacity (interventions 3 and 4)",
                   "Low-income countries receive all six interventions",
                   "Fixed existing-service capacity (eroding-coverage baseline)",
                   "Baseline services grow at half the pace of need (midpoint of fixed capacity and base case)",
                   "Modest secular improvement in coverage (baseline services outpace need)",
                   "Region-specific coverage trajectories (World Bank region GBD prevalence trends)",
                   "Income-group-specific coverage trajectories (World Bank income-group GBD prevalence trends)"),
  benefits_usd = c(base_ben, base_ben - prod_total, base_ben - edu_total, secure_ben, d["benefits"],
                   e3["benefits"], e5["benefits"], e8["benefits"], i1["benefits"], i2["benefits"],
                   fixcap["benefits"], midpt["benefits"], secimp["benefits"],
                   region_traj["benefits"], income_traj["benefits"]),
  cost_usd     = c(cost_total, cost_total, cost_total, cost_total, d["cost"],
                   e3["cost"], e5["cost"], e8["cost"], i1["cost"], i2["cost"],
                   fixcap["cost"], midpt["cost"], secimp["cost"],
                   region_traj["cost"], income_traj["cost"])
) %>%
  mutate(
    benefits_bn     = benefits_usd / 1e9,
    cost_bn         = cost_usd / 1e9,
    BCR             = benefits_usd / cost_usd,
    pct_of_base_BCR = BCR / BCR[scenario == "base"] * 100
  ) %>%
  select(scenario, label, benefits_bn, cost_bn, BCR, pct_of_base_BCR)

results_dir <- if (dir.exists("../results")) {
  "../results"
} else {
  if (!dir.exists("results")) dir.create("results", recursive = TRUE)
  "results"
}

writexl::write_xlsx(list(scenarios             = scenario_bcr,
                         alternative_baselines = alt_baseline_diag,
                         baseline_multipliers  = alt_baseline_mult,
                         baseline_clamping     = alt_baseline_clamped,
                         prev_mult_fixed_capacity = fc_tbl,
                         prev_mult_secular_improvement = sec_run$tbl,
                         prev_mult_half_pace   = mid_run$tbl,
                         prev_mult_region      = region_tbl,
                         prev_mult_income      = income_tbl),
                    file.path(results_dir, "Structural_scenarios_benefits.xlsx"))

# ========== 5. Supplementary table: cataract-surgery supply/demand constraint ===

fc_tol <- 1e-9
fc_counts <- function(sc) {
  sc <- dplyr::ungroup(sc)
  do.call(rbind, lapply(25:30, function(yy) {
    v <- sc[[paste0("surg_doable_", yy)]]; v <- v[!is.na(v)]
    data.frame(year                = 2000L + yy,
               n_countries         = length(v),
               supply_constrained  = sum(v <  1 - fc_tol),
               demand_constrained  = sum(v >= 1 - fc_tol),
               mean_pct_demand_met = round(mean(v) * 100, 1))
  }))
}
fc_status <- function(sc, lab) {
  d <- dplyr::ungroup(sc) %>%
    dplyr::select(country_code, surg_doable_25:surg_doable_30) %>%
    tidyr::pivot_longer(-country_code, names_to = "yr", values_to = "doable") %>%
    dplyr::mutate(year   = 2000L + as.integer(sub("surg_doable_", "", yr)),
                  status = ifelse(doable < 1 - fc_tol, "supply", "demand")) %>%
    dplyr::select(country_code, year, status)
  names(d)[names(d) == "status"] <- lab
  d
}
constraint_summary <- dplyr::left_join(
  fc_counts(df_surg_constraint) %>%
    dplyr::rename(base_supply = supply_constrained, base_demand = demand_constrained,
                  base_pct_demand_met = mean_pct_demand_met),
  fc_counts(fc_surg) %>%
    dplyr::select(year, fixcap_supply = supply_constrained,
                  fixcap_demand = demand_constrained, fixcap_pct_demand_met = mean_pct_demand_met),
  by = "year")
constraint_detail <- dplyr::left_join(
  fc_status(df_surg_constraint,        "base_case"),
  fc_status(fc_surg, "fixed_capacity"),
  by = c("country_code", "year")) %>%
  dplyr::mutate(changed = base_case != fixed_capacity) %>%
  dplyr::arrange(country_code, year)

writexl::write_xlsx(
  list(summary_by_year = constraint_summary, country_detail = constraint_detail),
  file.path(results_dir, "Supp_surgical_constraint_by_baseline.xlsx"))

# ========= 6. Supplementary figure: LIC-only BCR by intervention package ======

lic_codes <- df_classification %>%
  dplyr::filter(country_code %in% df_IC$country_code,
                income_subgroup == "Low income") %>%
  dplyr::distinct(country_code) %>%
  dplyr::pull(country_code)
stopifnot(length(lic_codes) == 20L)

lic_detail <- function(env_) {
  g  <- function(x) get(x, envir = env_)
  bc <- g("df_country_curr_prod") %>% dplyr::ungroup() %>%
    dplyr::filter(country_code %in% lic_codes) %>%
    dplyr::summarise(emp  = sum(emp_gain,  na.rm = TRUE),
                     prod = sum(prod_gain, na.rm = TRUE),
                     care = sum(care_gain, na.rm = TRUE))
  edu <- g("df_model_school") %>% dplyr::ungroup() %>%
    dplyr::filter(country_code %in% lic_codes) %>%
    dplyr::summarise(edu = sum(total_1yr_26, total_1yr_27, total_1yr_28,
                               total_1yr_29, total_1yr_30, na.rm = TRUE))
  cst <- g("df_CD_full") %>% dplyr::ungroup() %>%
    dplyr::filter(country_code %in% lic_codes) %>%
    dplyr::summarise(cst = sum(total_cost_fin, na.rm = TRUE))
  vi  <- g("df_model_country") %>% dplyr::ungroup() %>%
    dplyr::filter(country_code %in% lic_codes) %>%
    dplyr::summarise(vi = sum(RE_n_30 + NVL_n_30 + cat_n_30 -
                              ICP_RE_30 - ICP_NVL_30 - ICP_cat_30, na.rm = TRUE))
  c(emp = bc$emp, prod = bc$prod, care = bc$care, edu = edu$edu,
    cost = cst$cst, vi_averted_2030 = vi$vi)
}

lic_base <- lic_detail(globalenv())
lic_i1   <- lic_detail(env_i1)
lic_i2   <- lic_detail(env_i2)

# reconcile against the independent section-3c income-group split
lic_row <- function(s) as.numeric(s[s$grp == "LIC", c("benefits", "cost")])
lic_chk <- function(l, s) isTRUE(all.equal(
  c(sum(l[c("emp", "prod", "care", "edu")]), l[["cost"]]),
  lic_row(s), tolerance = 1e-6))
stopifnot(lic_chk(lic_base, s_base), lic_chk(lic_i1, s_i1), lic_chk(lic_i2, s_i2),
          all(c(lic_base, lic_i1, lic_i2) > 0))

lic_pkg <- tibble::tibble(
  package            = c("int_1_2", "int_1_4", "all_six"),
  label              = c("Interventions 1-2 (base case)",
                         "Interventions 1-4 (add refraction and surgical capacity)",
                         "All six interventions"),
  n_interventions    = c(2L, 4L, 6L),
  employment_m       = c(lic_base[["emp"]],  lic_i1[["emp"]],  lic_i2[["emp"]])  / 1e6,
  occ_productivity_m = c(lic_base[["prod"]], lic_i1[["prod"]], lic_i2[["prod"]]) / 1e6,
  caregiver_m        = c(lic_base[["care"]], lic_i1[["care"]], lic_i2[["care"]]) / 1e6,
  learning_m         = c(lic_base[["edu"]],  lic_i1[["edu"]],  lic_i2[["edu"]])  / 1e6,
  cost_m             = c(lic_base[["cost"]], lic_i1[["cost"]], lic_i2[["cost"]]) / 1e6,
  vi_averted_2030_m  = c(lic_base[["vi_averted_2030"]], lic_i1[["vi_averted_2030"]],
                         lic_i2[["vi_averted_2030"]]) / 1e6,
  global_BCR         = scenario_bcr$BCR[match(c("base", "LIC_int_1to4", "LIC_all_six"),
                                              scenario_bcr$scenario)]
) %>%
  dplyr::mutate(
    benefits_m       = employment_m + occ_productivity_m + caregiver_m + learning_m,
    LIC_BCR          = benefits_m / cost_m,
    incr_BCR_vs_base = dplyr::if_else(package == "int_1_2", NA_real_,
                                      (benefits_m - benefits_m[1]) /
                                      (cost_m - cost_m[1]))
  ) %>%
  dplyr::select(package, label, n_interventions, employment_m, occ_productivity_m,
                caregiver_m, learning_m, benefits_m, cost_m, LIC_BCR,
                incr_BCR_vs_base, vi_averted_2030_m, global_BCR)

source("LIC_package_figure_CO.R")

# ========= 7. Supplementary figures: GBD prevalence trends by group ===========
# Two figures documenting the region- and income-group-specific coverage trajectories

gbd_hist <- gbd_grouped %>% dplyr::filter(year %in% 2019:2023) %>%
  dplyr::transmute(grouping, group, cause, year, val,
                   type = "historical", in_fit = year %in% gbd_fit_years)
gbd_anchor23 <- gbd_grouped %>% dplyr::filter(year == 2023L) %>%
  dplyr::select(grouping, group, cause, val23 = val)
gbd_projfig <- tidyr::crossing(
    dplyr::left_join(gbd_slope, gbd_anchor23, by = c("grouping", "group", "cause")),
    year = 2023:2030) %>%           # 2023 included so the dashed line meets 2023
  dplyr::transmute(grouping, group, cause, year = as.integer(year),
                   val = val23 * exp(b * (year - 2023L)),
                   type = "projected", in_fit = NA)
gbd_fig <- dplyr::bind_rows(gbd_hist, gbd_projfig)

present_regions <- sort(unique(cc_class$region))
present_incomes <- c("Low income", "Lower middle income", "Upper middle income")
present_incomes <- present_incomes[present_incomes %in% cc_class$income_subgroup]

cause_lv <- c("Refractive disorders", "Near vision loss", "Cataract")
okabe    <- c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", 
              "#D55E00", "#F0E442")

trend_fig <- function(d, group_levels, colour_lab, title) {
  d <- d %>%
    dplyr::filter(group %in% group_levels) %>%
    dplyr::mutate(cause = factor(cause, levels = cause_lv),
                  group = factor(group, levels = group_levels))
  ggplot(d, aes(year, val, colour = group)) +
    geom_vline(xintercept = 2023, linetype = "dotted", colour = "grey60") +
    geom_line(aes(linetype = type), linewidth = 0.8) +
    geom_point(data = dplyr::filter(d, type == "historical"),
               aes(shape = in_fit), size = 1.6) +
    facet_wrap(~ cause, scales = "free_y") +
    scale_colour_manual(values = okabe, name = colour_lab) +
    scale_linetype_manual(values = c(historical = "solid", projected = "22"),
                          guide = "none") +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1),
                       labels = c(`TRUE` = "used in fit", `FALSE` = "COVID (excluded)"),
                       name = NULL, na.translate = FALSE) +
    scale_x_continuous(breaks = seq(2019, 2030, 2)) +
    guides(colour = guide_legend(order = 1, nrow = 2, byrow = TRUE),
           shape  = guide_legend(order = 2)) +
    labs(title = title,
         subtitle = paste0("Age-standardised prevalence per 100,000. Solid = observed ",
                           "(2019-2023); dashed = projection to 2030 on the COVID-excluded ",
                           "log-linear trend."),
         x = NULL, y = "Prevalence per 100,000") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", legend.box = "vertical",
          legend.box.just = "left", panel.grid.minor = element_blank(),
          plot.subtitle = element_text(size = 8, colour = "grey35"),
          plot.title = element_text(face = "bold", size = 11))
}

fig_region <- trend_fig(dplyr::filter(gbd_fig, grouping == "region"), present_regions,
  "World Bank region",
  "Age-standardised vision-impairment prevalence trends by World Bank region")
fig_income <- trend_fig(dplyr::filter(gbd_fig, grouping == "income"), present_incomes,
  "World Bank income group",
  "Age-standardised vision-impairment prevalence trends by World Bank income group")

for (nm in c("region", "income")) {
  f    <- if (nm == "region") fig_region else fig_income
  base <- file.path(results_dir, paste0("Figure_prevalence_trend_", nm))
  ggsave(paste0(base, ".pdf"), f, width = 10, height = 4.1, device = pdf)
  ggsave(paste0(base, ".png"), f, width = 10, height = 4.1, dpi = 300, device = ragg::agg_png)
  ggsave(paste0(base, ".svg"), f, width = 10, height = 4.1, device = svglite::svglite)
}

# ================== 8. Screening sensitivity and specificity ==================

# Two variants: 
# V1 - applies one sensitivity/specificity pair per node
# V2 - applies condition-specific pairs

KID_TYPES <- c("5 to 9", "10 to 14")
CAUSES    <- c("Refractive disorders", "Cataract", "Near vision loss")
nm3 <- function(re, cat, nvl) setNames(c(re, cat, nvl), CAUSES)   # per-cause Se or Sp vector

# patch the two non-specialist yield lines; the vision-centre line is NOT patched
scr_lines <- patch(model_lines, "mean_prevalence * cf_m(country_code, cause_name, \"m_yield\") * CHW_n_exams",
                   "se_screen(country_code, cause_name, type) * mean_prevalence * cf_m(country_code, cause_name, \"m_yield\") * CHW_n_exams", 1)
scr_lines <- patch(scr_lines, "mean_prevalence * cf_m(country_code, cause_name, \"m_yield\") * CHW_NR_n_exams",
                   "se_screen(country_code, cause_name, type) * mean_prevalence * cf_m(country_code, cause_name, \"m_yield\") * CHW_NR_n_exams", 1)
scr_path  <- tempfile(fileext = ".R"); writeLines(scr_lines, scr_path)

# run the patched model for a sensitivity map of vectors
scr_cache <- new.env()
run_scr <- function(se_map) {
  key <- paste(se_map$child, se_map$adult, collapse = "_")
  if (!is.null(scr_cache[[key]])) return(scr_cache[[key]])
  env <- new.env(parent = globalenv())
  env$params <- baseline_params
  env$PSA_SKIP_DATA_LOADING <- TRUE
  env$se_screen <- local({ m <- se_map
    function(cc, cause, type)
      as.numeric(ifelse(type %in% KID_TYPES, m$child[cause], m$adult[cause])) })
  suppressWarnings(suppressMessages(source(scr_path, local = env)))
  bc  <- sec_extract(env)
  out <- list(benefits = unname(bc["benefits"]), cost = unname(bc["cost"]),
              chw = env$df_CHW_VC_results, cd = env$df_CD_full)
  scr_cache[[key]] <- out
  out
}

# false-positive over-referral cost for a specificity map
fp_scr <- function(chw, cd, sp_map) {
  chw <- chw %>%
    mutate(agegrp = ifelse(type %in% KID_TYPES, "child", "adult"),
           sp = as.numeric(ifelse(agegrp == "child",
                                  sp_map$child[cause_name], sp_map$adult[cause_name])))
  re_ratio <- chw %>% filter(cause_name == "Refractive disorders") %>%
    group_by(country_code, agegrp) %>%
    summarise(num = sum((1 - sp) * (1 - mean_prevalence) * CHW_n_exams, na.rm = TRUE),
              den = sum(CHW_n_diagnosed, na.rm = TRUE), .groups = "drop") %>%
    mutate(ratio = ifelse(den > 0, num / den, 0))
  nv_ratio <- chw %>% filter(cause_name == "Near vision loss") %>%
    group_by(country_code, agegrp) %>%
    summarise(num = sum((1 - sp) * (1 - mean_prevalence) * CHW_NR_n_exams, na.rm = TRUE),
              den = sum(CHW_NR_n_diagnosed, na.rm = TRUE), .groups = "drop") %>%
    mutate(ratio = ifelse(den > 0, num / den, 0))
  cd2 <- cd %>% transmute(country_code,
      comm_exam = rowSums(across(comm_exam_adlt_26:comm_exam_adlt_30), na.rm = TRUE),
      comm_rm   = rowSums(across(comm_RM_cost_26:comm_RM_cost_30),     na.rm = TRUE),
      school_ex = rowSums(across(school_exams_26:school_exams_30),     na.rm = TRUE))
  da <- re_ratio %>% filter(agegrp == "adult") %>% left_join(cd2, "country_code") %>%
    summarise(v = sum(ratio * comm_exam, na.rm = TRUE)) %>% pull(v)   # adult distance
  dk <- re_ratio %>% filter(agegrp == "child") %>% left_join(cd2, "country_code") %>%
    summarise(v = sum(ratio * school_ex, na.rm = TRUE)) %>% pull(v)   # school distance
  na <- nv_ratio %>% filter(agegrp == "adult") %>% left_join(cd2, "country_code") %>%
    summarise(v = sum(ratio * comm_rm, na.rm = TRUE)) %>% pull(v)     # adult near
  da + dk + na
}

scr_run <- function(se_map, sp_map) {
  r <- run_scr(se_map); fp <- fp_scr(r$chw, r$cd, sp_map)
  c(benefits = r$benefits, tp_cost = r$cost, fp_cost = fp,
    total_cost = r$cost + fp, BCR = r$benefits / (r$cost + fp))
}

# identity gate: perfect screening (Se = Sp = 1) reproduces the base case exactly
one <- nm3(1, 1, 1)
scr_id <- scr_run(list(child = one, adult = one), list(child = one, adult = one))
stopifnot(isTRUE(all.equal(unname(scr_id["benefits"]),   base_ben,   tolerance = 1e-6)),
          isTRUE(all.equal(unname(scr_id["total_cost"]), cost_total, tolerance = 1e-6)))

# node base pairs (children/school, adult/community)
cb_se <- nm3(0.70, 0.70, 0.70); cb_sp <- nm3(0.96, 0.96, 0.96)
ab_se <- nm3(0.87, 0.87, 0.87); ab_sp <- nm3(0.91, 0.91, 0.91)

# V1 condition-agnostic (one pair per node) + V2 per-stream (condition-specific)
scr_scen <- list(
  list(v="V1", id="base",              lab="Base (children 0.70/0.96, adults 0.87/0.91)",
       cse=cb_se, csp=cb_sp, ase=ab_se, asp=ab_sp),
  list(v="V1", id="child_strict",      lab="Children strict cut-off (0.55/0.98)",
       cse=nm3(.55,.55,.55), csp=nm3(.98,.98,.98), ase=ab_se, asp=ab_sp),
  list(v="V1", id="child_lenient",     lab="Children lenient cut-off (0.85/0.90)",
       cse=nm3(.85,.85,.85), csp=nm3(.90,.90,.90), ase=ab_se, asp=ab_sp),
  list(v="V1", id="child_worst_obs",   lab="Children worst observed (0.37/0.92)",
       cse=nm3(.37,.37,.37), csp=nm3(.92,.92,.92), ase=ab_se, asp=ab_sp),
  list(v="V1", id="child_extreme_fp",  lab="Children extreme over-referral (0.80/0.53)",
       cse=nm3(.80,.80,.80), csp=nm3(.53,.53,.53), ase=ab_se, asp=ab_sp),
  list(v="V1", id="adult_specific",    lab="Adults specific threshold (0.85/0.98)",
       cse=cb_se, csp=cb_sp, ase=nm3(.85,.85,.85), asp=nm3(.98,.98,.98)),
  list(v="V1", id="adult_broad_refer", lab="Adults broad referral (0.91/0.78)",
       cse=cb_se, csp=cb_sp, ase=nm3(.91,.91,.91), asp=nm3(.78,.78,.78)),
  list(v="V2", id="per_stream_base",   lab="Per-stream (adult RE 0.91/0.78, cataract 0.85/0.98, near 0.87/0.91)",
       cse=nm3(.70,.70,1), csp=nm3(.96,.96,1), ase=nm3(.91,.85,.87), asp=nm3(.78,.98,.91))
)

scr_tbl <- dplyr::bind_rows(lapply(scr_scen, function(s) {
  r <- scr_run(list(child=s$cse, adult=s$ase), list(child=s$csp, adult=s$asp))
  tibble::tibble(variant = s$v, scenario = s$id, label = s$lab,
                 benefits_bn = unname(r["benefits"])/1e9, tp_cost_bn = unname(r["tp_cost"])/1e9,
                 fp_cost_bn = unname(r["fp_cost"])/1e9, total_cost_bn = unname(r["total_cost"])/1e9,
                 BCR = unname(r["BCR"]),
                 pct_of_base_BCR = unname(r["BCR"]) / (base_ben/cost_total) * 100)
}))

# one-at-a-time channel isolation (sensitivity-only: Sp = 1; specificity-only: Se = 1)
iso <- function(lab, cse, ase, csp, asp) {
  r <- scr_run(list(child=cse, adult=ase), list(child=csp, adult=asp))
  tibble::tibble(effect = lab, benefits_bn = unname(r["benefits"])/1e9,
                 fp_cost_bn = unname(r["fp_cost"])/1e9, BCR = unname(r["BCR"]))
}
scr_iso <- dplyr::bind_rows(
  iso("Sensitivity-only: children Se 0.55", nm3(.55,.55,.55), ab_se, one, one),
  iso("Sensitivity-only: children Se 0.85", nm3(.85,.85,.85), ab_se, one, one),
  iso("Sensitivity-only: adults Se 0.85",   cb_se, nm3(.85,.85,.85), one, one),
  iso("Sensitivity-only: adults Se 0.91",   cb_se, nm3(.91,.91,.91), one, one),
  iso("Specificity-only: children Sp 0.90", one, one, nm3(.90,.90,.90), one),
  iso("Specificity-only: adults Sp 0.98",   one, one, one, nm3(.98,.98,.98)),
  iso("Specificity-only: adults Sp 0.78",   one, one, one, nm3(.78,.78,.78))
)

scr_tbl <- scr_tbl %>%
  mutate(benefits_bn = round(benefits_bn, 3), tp_cost_bn = round(tp_cost_bn, 3),
         fp_cost_bn = round(fp_cost_bn, 4), total_cost_bn = round(total_cost_bn, 3),
         BCR = round(BCR, 3), pct_of_base_BCR = round(pct_of_base_BCR, 1))

writexl::write_xlsx(list(scenarios = scr_tbl, channel_isolation = scr_iso),
                    file.path(results_dir, "Screening_sensitivity_scenarios.xlsx"))
