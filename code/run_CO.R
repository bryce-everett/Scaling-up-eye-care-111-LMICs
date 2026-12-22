# =============================================================================
# Replication package: main entry point
# =============================================================================

# 1. Deterministic model — all point estimates in the manuscript and
#    SI Appendix. Writes IC_Model_results.xlsx to results/.
source("IC_Model_final_CO.R", echo = FALSE)

# 2. Probabilistic sensitivity analysis (95% uncertainty intervals).
#
#    The manuscript PSA (10,000 iterations, seed 12345) takes approximately
#    17-20 hours on a 10-core machine, so its complete output is bundled in the
#    data folder as data/PSA_Results_Comprehensive_10k.xlsx (+ _10k_Summary.xlsx).
#    Every published uncertainty interval, and Figure S5, can be checked against that
#    file without re-running the PSA; supplementary_tables_figures_CO.R reads it
#    directly.
#
#    This script therefore runs a short demonstration PSA only. Its output
#    (results/PSA_Results_Comprehensive.xlsx) uses too few iterations to match
#    the published intervals. To regenerate the manuscript PSA yourself, set
#    PSA_ITERATIONS to 10000 (and raise PSA_CORES to the cores available); set
#    PSA_ITERATIONS to 0 to skip the PSA altogether.
PSA_ITERATIONS <- 10
PSA_CORES      <- 2

if (PSA_ITERATIONS > 0) {
  source("PSA_IC_FullRerun_CO.R", echo = FALSE)
  run_full_psa_parallel(n_iterations = PSA_ITERATIONS, n_cores = PSA_CORES)
}

# 3. Full suite of sensitivity, scenario and supplementary analyses.
#
#    Set RUN_FULL_SUITE to TRUE to regenerate every remaining table and figure
#    in the manuscript and SI Appendix after the model run above:
#    one-way sensitivity analysis (OWSA_CO.R, ~30-40 min), structural scenarios
#    (structural_scenarios_CO.R, ~75-90 min), cost-transfer validation and
#    scenarios (cost_transfer_scenarios_CO.R, ~60-75 min), supplementary tables
#    and figures (supplementary_tables_figures_CO.R, ~5 min) and the BCR
#    decomposition figure (BCR_decomposition_figure_CO.R, ~3 min); roughly 3-4
#    hours in total on a 10-core machine. Each script is run in its own R
#    process, exactly as if launched with "Rscript <script>", so the scripts
#    can also be run individually. Outputs are listed in
#    "Information and Instructions.md".
RUN_FULL_SUITE <- FALSE

if (RUN_FULL_SUITE) {
  full_suite <- c("OWSA_CO.R",
                  "structural_scenarios_CO.R",
                  "cost_transfer_scenarios_CO.R",
                  "supplementary_tables_figures_CO.R",
                  "BCR_decomposition_figure_CO.R")
  for (script in full_suite) {
    status <- system2("Rscript", script)
    if (status != 0) stop(script, " exited with status ", status)
  }
}
