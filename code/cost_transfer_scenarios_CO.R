# =============================================================================
# Alternative cost-transfer methods
# =============================================================================

CAPSULE <- getwd()                    # run from the code folder

if (!exists("DATA_DIR")) {
  DATA_DIR <- if (dir.exists("../data")) normalizePath("../data") else getwd()
}
dp <- function(f) file.path(DATA_DIR, f)
results_dir <- if (dir.exists("../results")) "../results" else {
  if (!dir.exists("results")) dir.create("results", recursive = TRUE)
  "results"
}
CACHE   <- file.path(results_dir, "ctf_cache"); dir.create(CACHE, showWarnings = FALSE)
MERGE_MEX_PROVIDERS <- FALSE          
B_REPS  <- 1000                       # bootstrap replicates
SEED    <- 12345

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readxl); library(writexl) })

`%||%` <- function(a, b) if (is.null(a)) b else a
run_stage <- function(name, expr) {
  f <- file.path(CACHE, paste0(name, ".rds"))
  if (file.exists(f)) return(readRDS(f))
  v <- expr(); saveRDS(v, f); v
}

# ============================ STAGE A ========================================
A <- run_stage("stageA", function() {
  suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))
  baseline_params <<- params
  df_UC_master <- readxl::read_excel(dp("master_UC.xlsx"))
  df_UC_raw <<- df_UC_master
  base <- list(
    emp = sum(df_country_curr_prod$emp_gain, na.rm = TRUE),
    prod = sum(df_country_curr_prod$prod_gain, na.rm = TRUE),
    care = sum(df_country_curr_prod$care_gain, na.rm = TRUE),
    edu  = sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
               df_model_school$total_1yr_28, df_model_school$total_1yr_29,
               df_model_school$total_1yr_30, na.rm = TRUE),
    cost_by_country = df_CD_full[, c("country_code", "total_cost_fin")],
    cost = sum(df_CD_full$total_cost_fin, na.rm = TRUE))
  base$ben <- base$emp + base$prod + base$care + base$edu
  stopifnot(abs(base$ben/base$cost - 28.2) < 0.15)
  run_uc <- function(uc) {
    env <- new.env(parent = globalenv())
    env$params <- baseline_params; env$PSA_SKIP_DATA_LOADING <- TRUE; env$df_UC_raw <- uc
    suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", local = env)))
    with(env, list(ben = sum(df_country_curr_prod$emp_gain, df_country_curr_prod$prod_gain,
                             df_country_curr_prod$care_gain, na.rm = TRUE) +
                         sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
                             df_model_school$total_1yr_28, df_model_school$total_1yr_29,
                             df_model_school$total_1yr_30, na.rm = TRUE),
                   cbc = df_CD_full[, c("country_code", "total_cost_fin")],
                   cost = sum(df_CD_full$total_cost_fin, na.rm = TRUE)))
  }
  chk <- run_uc(df_UC_master)
  stopifnot(abs(chk$cost - base$cost) < 1e-6 * base$cost)     # reproduction gate
  services <- sort(unique(df_UC_master$service)); stopifnot(length(services) == 15)
  q_list <- list()
  for (s in services) {
    uc <- df_UC_master
    uc$total_UC_NO <- uc$total_UC_NO + ifelse(uc$service == s, 1, 0)
    r <- run_uc(uc)
    stopifnot(abs(r$ben - base$ben) < 1e-9 * base$ben)
    dq <- merge(base$cost_by_country, r$cbc, by = "country_code", suffixes = c("_b", "_x"))
    dq$q <- dq$total_cost_fin_x - dq$total_cost_fin_b
    q_list[[s]] <- dq[, c("country_code", "q")]
  }
  list(base = base, q_list = q_list, services = services, df_UC_master = df_UC_master)
})

# ============================ STAGE B ========================================
# Reconstruction, scenario tables, regressions, LOOCV, bootstrap
B <- run_stage("stageB", function() {
  source(file.path(CAPSULE, "cost_transfer_scenarios_stageB_body_CO.R"), local = TRUE)
  stageB_result
})

# ============================ STAGE C ========================================
C <- run_stage("stageC", function() {
  if (!exists("baseline_params")) {
    suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))
    baseline_params <<- params; df_UC_raw <<- A$df_UC_master
  }
  run_uc <- function(uc) {
    env <- new.env(parent = globalenv())
    env$params <- baseline_params; env$PSA_SKIP_DATA_LOADING <- TRUE; env$df_UC_raw <- uc
    suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", local = env)))
    with(env, list(ben = sum(df_country_curr_prod$emp_gain, df_country_curr_prod$prod_gain,
                             df_country_curr_prod$care_gain, na.rm = TRUE) +
                         sum(df_model_school$total_1yr_26, df_model_school$total_1yr_27,
                             df_model_school$total_1yr_28, df_model_school$total_1yr_29,
                             df_model_school$total_1yr_30, na.rm = TRUE),
                   cost = sum(df_CD_full$total_cost_fin, na.rm = TRUE)))
  }
  res <- list()
  for (nm in names(B$scenarios)) {
    r <- run_uc(B$scenarios[[nm]])
    stopifnot(abs(r$ben - A$base$ben) < 1e-9 * A$base$ben)
    res[[nm]] <- data.frame(scenario = nm, benefits = r$ben, cost = r$cost,
                            BCR = r$ben / r$cost, lin_pred_cost = B$lin_pred[[nm]],
                            lin_rel_err = abs(B$lin_pred[[nm]] - r$cost) / r$cost)
  }
  out <- rbind(data.frame(scenario = "base", benefits = A$base$ben, cost = A$base$cost,
                          BCR = A$base$ben / A$base$cost, lin_pred_cost = A$base$cost,
                          lin_rel_err = 0),
               do.call(rbind, res))
  stopifnot(max(out$lin_rel_err) < 1e-4)                       # linearity gate
  out
})

# ============================ STAGE D ========================================
source(file.path(CAPSULE, "cost_transfer_scenarios_stageD_body_CO.R"), local = TRUE)
