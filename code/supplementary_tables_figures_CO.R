
# Generates the supplementary tables and figures that are not written by the
# four main analysis scripts:

#   Section 1  Country-level tables S29-S34
#              (prevalence reduction by cause and by severity; benefits, costs
#              and BCR by country; costs by intervention; monetised benefits
#              by category; non-monetised benefits)
#   Section 2  Figure S5  - CDF of benefit-cost ratios from the PSA
#   Section 3  Figure S12 - BCR heatmap
#   Section 4  Figure S2  - productivity/income meta-analysis (forest plot)
#              Figure S3  - learning-outcome RCT meta-analysis (forest plot)
#   Section 5  Persistence_check.xlsx - reproduces the persistence-relaxation
#              result in SI Appendix, section 1.3.4
#   Section 6  DW_demonstration.xlsx - disability-weight demonstration
#              (SI Appendix, section 2.11)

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
})

# ------------------------------- Setup ---------------------------------------

results_dir <- if (dir.exists("../results")) "../results" else "results"
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

# Input data directory: the data/ folder next to code/ (the working
# directory), or the working directory itself (flat layout).
if (!exists("DATA_DIR")) {
  DATA_DIR <- if (dir.exists("../data")) normalizePath("../data") else getwd()
}
dp <- function(f) file.path(DATA_DIR, f)

# Source the deterministic model (provides df_model_country,
# df_country_severity, full_BCA_results and friends). ~70 s.
if (!exists("full_BCA_results")) {
  suppressWarnings(suppressMessages(source("IC_Model_final_CO.R", echo = FALSE)))
}

# =============================================================================
# SECTION 1: Country-level tables S29-S34
# =============================================================================

add_total <- function(df, label_col = "country") {
  tot <- df %>% summarise(across(where(is.numeric), ~ sum(.x, na.rm = TRUE)))
  tot[[label_col]] <- "Total"
  bind_rows(df, tot)
}

# ---- Table S29: prevalence reduction in 2030 by cause (thousands) -----------
tab_S5_1 <- df_model_country %>%
  ungroup() %>%
  transmute(country,
            `Refractive Error`       = (RE_n_30  - ICP_RE_30)  / 1e3,
            `Cataract`               = (cat_n_30 - ICP_cat_30) / 1e3,
            `Near Vision Impairment` = (NVL_n_30 - ICP_NVL_30) / 1e3) %>%
  mutate(Total = `Refractive Error` + `Cataract` + `Near Vision Impairment`) %>%
  arrange(country) %>%
  add_total()

# ---- Table S30: prevalence reduction in 2030 by severity (thousands) --------
tab_S5_2 <- df_country_severity %>%
  ungroup() %>%
  mutate(reduction = case_when(
    severity == "near vision loss" ~ (NVL_n_30 - ICP_NVL_30) / 1e3,
    TRUE ~ (RE_n_30 + cat_n_30 - ICP_RE_30 - ICP_cat_30) / 1e3)) %>%
  select(country, severity, reduction) %>%
  pivot_wider(names_from = severity, values_from = reduction) %>%
  transmute(country,
            Mild = mild, Moderate = moderate, Severe = severe,
            Blindness = blindness,
            `Near Vision Impairment` = `near vision loss`) %>%
  mutate(Total = Mild + Moderate + Severe + Blindness +
                 `Near Vision Impairment`) %>%
  arrange(country) %>%
  add_total()

# ---- Table S31: benefits, costs and BCR by country --------------------------
tab_S5_3 <- full_BCA_results %>%
  ungroup() %>%
  transmute(country,
            `Total Benefits (USD, millions)` = total_benefit / 1e6,
            `Total Costs (USD, millions)`    = total_cost / 1e6,
            BCR = BCR) %>%
  arrange(country) %>%
  add_total() %>%
  mutate(BCR = ifelse(country == "Total",
                      sum(full_BCA_results$total_benefit, na.rm = TRUE) /
                        sum(full_BCA_results$total_cost, na.rm = TRUE), BCR))

# ---- Table S32: costs by intervention and country (USD, thousands) ----------
tab_S5_4 <- full_BCA_results %>%
  ungroup() %>%
  transmute(country,
            intervention_1 = intervention_1 / 1e3,
            intervention_2 = intervention_2 / 1e3,
            intervention_3 = intervention_3 / 1e3,
            intervention_4 = intervention_4 / 1e3,
            intervention_5 = intervention_5 / 1e3,
            intervention_6 = intervention_6 / 1e3) %>%
  arrange(country) %>%
  add_total()

# ---- Table S33: monetised benefits by country (USD, millions) ---------------
tab_S5_5 <- full_BCA_results %>%
  ungroup() %>%
  transmute(country,
            emp_gain  = emp_gain  / 1e6,
            prod_gain = prod_gain / 1e6,
            care_gain = care_gain / 1e6,
            edu_gain  = edu_gain  / 1e6) %>%
  arrange(country) %>%
  add_total()

# ---- Table S34: non-monetised benefits by country ---------------------------
tab_S5_6 <- full_BCA_results %>%
  ungroup() %>%
  transmute(country,
            EYOS_gain   = EYOS_gain,      # equivalent years of schooling
            att_tot     = att_tot,        # traffic deaths averted
            att_inj_tot = att_inj_tot,    # traffic injuries averted
            total_mort  = total_mort,     # longevity: deaths averted
            total_years = total_years,    # longevity: life-years gained
            VI_dep_30   = VI_dep_30) %>%  # depression cases averted (2030)
  arrange(country) %>%
  add_total()

country_tables_path <- file.path(results_dir, "SM_country_tables_S5.xlsx")
writexl::write_xlsx(
  list(Table_S5_1 = tab_S5_1, Table_S5_2 = tab_S5_2, Table_S5_3 = tab_S5_3,
       Table_S5_4 = tab_S5_4, Table_S5_5 = tab_S5_5, Table_S5_6 = tab_S5_6),
  country_tables_path)

# =============================================================================
# SECTION 2: Figure S5 - CDF of benefit-cost ratios from the PSA
# =============================================================================

psa_10k_path     <- dp("PSA_Results_Comprehensive_10k.xlsx")
psa_results_path <- if (file.exists(psa_10k_path)) psa_10k_path else
                    file.path(results_dir, "PSA_Results_Comprehensive.xlsx")

if (file.exists(psa_results_path)) {

  data <- read_excel(psa_results_path, sheet = "Results") %>%
    select(BCR) %>% filter(!is.na(BCR))

  # Also write the flat CDF input (BCR_CDF.xlsx)
  writexl::write_xlsx(
    data.frame(iteration = seq_len(nrow(data)), BCR = data$BCR),
    file.path(results_dir, "BCR_CDF.xlsx"))

  thresholds       <- c(1, 15, 28)
  threshold_colors <- c("#C0392B", "#27AE60", "#2980B9")
  x_axis_max       <- 70

  cdf_data <- data %>% arrange(BCR) %>% mutate(cum_prob = row_number() / n())
  if (min(cdf_data$BCR) > 0) {
    cdf_data <- bind_rows(data.frame(BCR = 0, cum_prob = 0), cdf_data)
  }
  cdf_data <- cdf_data %>% filter(BCR <= x_axis_max)

  threshold_probs <- sapply(thresholds, function(t) mean(data$BCR <= t))
  threshold_df <- data.frame(xintercept = thresholds, color = threshold_colors)

  p_cdf <- ggplot(cdf_data, aes(x = BCR, y = cum_prob)) +
    geom_line(color = "black", linewidth = 1.1) +
    geom_vline(data = threshold_df,
               aes(xintercept = xintercept, color = color),
               linetype = "dashed", linewidth = 0.8, show.legend = FALSE) +
    scale_color_identity() +
    annotate("text", x = thresholds, y = 0.97,
             label = sprintf("P(BCR < %d) = %.0f%%",
                             thresholds, threshold_probs * 100),
             hjust = -0.1, vjust = 1, size = 3.2,
             color = threshold_colors, fontface = "plain") +
    labs(x = "Benefit-Cost Ratio", y = "Cumulative Probability") +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2),
                       labels = scales::number_format(accuracy = 0.1),
                       expand = c(0.01, 0.01)) +
    scale_x_continuous(limits = c(0, x_axis_max), expand = c(0.01, 0)) +
    theme_classic(base_size = 12) +
    theme(axis.title = element_text(size = 12),
          axis.text = element_text(size = 10, color = "black"),
          axis.line = element_line(color = "black", linewidth = 0.5),
          axis.ticks = element_line(color = "black", linewidth = 0.5),
          panel.grid.major = element_blank(),
          panel.grid.minor = element_blank(),
          plot.margin = margin(t = 15, r = 20, b = 10, l = 10, unit = "pt"),
          panel.background = element_rect(fill = "white"),
          plot.background = element_rect(fill = "white", color = NA))

  ggsave(file.path(results_dir, "Figure_BCR_CDF.png"), p_cdf,
         width = 8, height = 6, dpi = 300, bg = "white")

} else {
  warning(paste0("PSA results not found (", psa_results_path,
                 ") - skipping Figure S5. Run PSA_IC_FullRerun_CO.R first."))
}

# =============================================================================
# SECTION 3: Figure S12 - BCR heatmap by country
# =============================================================================

suppressPackageStartupMessages({
  library(rnaturalearth)
  library(rnaturalearthdata)
  library(sf)
  library(countrycode)
})

df_bcr <- full_BCA_results %>%
  ungroup() %>%
  select(country, BCR) %>%
  arrange(desc(BCR))

writexl::write_xlsx(df_bcr, file.path(results_dir, "heatmap_BCR.xlsx"))

df_bcr <- df_bcr %>%
  mutate(iso_a3 = countrycode(country, origin = "country.name",
                              destination = "iso3c"))

unmatched <- df_bcr %>% filter(is.na(iso_a3))
if (nrow(unmatched) > 0) {
  warning(paste("Countries with no ISO-code match:",
                paste(unmatched$country, collapse = ", ")))
}

df_world <- ne_countries(scale = "medium", returnclass = "sf")
df_heat_bcr <- df_world %>% left_join(df_bcr, by = "iso_a3")

# PT Serif is fetched from Google Fonts when online; offline the default
# serif family is used instead.
title_family <- "serif"
font_ok <- tryCatch({
  suppressPackageStartupMessages(library(showtext))
  font_add_google("PT Serif", "ptserif")
  showtext_auto()
  title_family <- "ptserif"
  TRUE
}, error = function(e) FALSE)

p_heat <- ggplot(df_heat_bcr) +
  geom_sf(aes(fill = BCR)) +
  scale_fill_stepsn(
    colors = c("#ffffcc", "#fed976", "#fd8d3c", "#e31a1c", "#b10026"),
    breaks = c(10, 20, 30, 40),
    limits = c(1, 50),
    labels = function(x) ifelse(x == 50, ">40", as.character(x)),
    oob = scales::squish,
    name = "BCR",
    na.value = "grey85",
    guide = guide_colorsteps(show.limits = TRUE)
  ) +
  theme_minimal() +
  labs(title = "Benefit-Cost Ratio by Country") +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(hjust = 0.5, family = title_family,
                              size = 16, face = "bold"),
    plot.title.position = "plot",
    legend.position = "inside",
    legend.position.inside = c(0.05, 0.5),
    legend.title = element_text(size = 11, face = "bold",
                                family = title_family),
    legend.text = element_text(size = 9, family = title_family)
  )

ggsave(file.path(results_dir, "Figure_BCR_heatmap.png"), p_heat,
       width = 12, height = 8, dpi = 300, bg = "white")

# =============================================================================
# SECTION 4: Meta-analysis forest plots (Figures S2 and S3)
# =============================================================================

suppressPackageStartupMessages({
  library(forestplot)
  library(meta)
  library(grid)
})

# Shared plotting routine for both forest plots
make_forest <- function(df_forest, xlab, title, xticks, out_png,
                        fig_width = 14, fig_height = NULL) {

  df_forest$SE <- (df_forest$Upper - df_forest$Lower) / (2 * 1.96)

  MA <- metagen(
    TE = df_forest$Effect,
    seTE = df_forest$SE,
    studlab = df_forest$Paper,
    data = df_forest,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
  )

  tot_effect  <- round(summary(MA)$random$TE, 3)
  tot_lower   <- round(summary(MA)$random$lower, 3)
  tot_upper   <- round(summary(MA)$random$upper, 3)
  tot_treat   <- sum(df_forest$Treatment, na.rm = TRUE)
  tot_control <- sum(df_forest$Control, na.rm = TRUE)

  I2     <- round(summary(MA)$I2, 3)
  tau2   <- round(summary(MA)$tau^2, 3)
  chi2   <- round(summary(MA)$Q, 2)
  df_het <- MA$k - 1
  p_valQ <- round(summary(MA)$pval.Q, 3)

  weights <- MA$w.random
  df_forest$Weight <- round(weights / sum(weights) * 100, 2)

  df_forest <- rbind(
    df_forest,
    data.frame(Paper = "Total", Effect = tot_effect, Lower = tot_lower,
               Upper = tot_upper, Treatment = tot_treat,
               Control = tot_control, SE = NA, Weight = NA)
  )
  df_forest$CI <- paste0("[", df_forest$Lower, ", ", df_forest$Upper, "]")

  tabletext <- rbind(
    c("Study", "Treatment (n)", "Control (n)", "Weight (%)", "Effect [95% CI]"),
    cbind(df_forest$Paper,
          as.character(df_forest$Treatment),
          as.character(df_forest$Control),
          as.character(df_forest$Weight),
          paste0(df_forest$Effect, " ", df_forest$CI))
  )

  min_size <- 0.01
  pointsize <- sqrt((weights / max(weights)) / 25)
  pointsize <- ifelse(pointsize < min_size, min_size, pointsize)
  pointsize <- c(pointsize, .1)

  eff       <- c(NA, df_forest$Effect)
  low       <- c(NA, df_forest$Lower)
  upp       <- c(NA, df_forest$Upper)
  pointsize <- c(NA, pointsize)

  n_rows <- length(eff)
  hrzl_lines <- list(
    "1" = gpar(col = "black", lty = 1, lwd = 2),
    "2" = gpar(col = "black", lty = 2))
  hrzl_lines[[as.character(n_rows)]] <- gpar(col = "black", lty = 1, lwd = 2)

  is_summary <- c(rep(FALSE, n_rows - 1), TRUE)

  if (is.null(fig_height)) fig_height <- 2 + 0.9 * n_rows

  png(out_png, width = fig_width, height = fig_height, units = "in", res = 300)
  print(forestplot(
    labeltext = tabletext,
    mean = eff, lower = low, upper = upp,
    xlab = xlab, title = title,
    txt_gp = fpTxtGp(label = gpar(fontface = "bold", cex = 0.8),
                     ticks = gpar(cex = 0.8), xlab = gpar(cex = 0.8)),
    xticks = xticks,
    hrzl_lines = hrzl_lines,
    col = fpColors(box = "blue", line = "darkblue"),
    boxsize = pointsize,
    align = "l", new_page = FALSE, graph.pos = 4,
    is.summary = is_summary,
    shape_gp = fpShapesGp(
      default = gpar(fill = "blue", col = "darkblue"),
      summary = gpar(fill = NULL, col = "black", lwd = 100,
                     vertices = unit(c(0.5, 0.5), "npc")))
  ))
  grid.text(
    label = paste0("Heterogeneity: Tau² = ", tau2, ", Chi² = ", chi2,
                   " (df = ", df_het, "), p = ", p_valQ, ", I² = ", I2),
    x = unit(0.5, "npc"), y = unit(0.03, "npc"), just = "center",
    gp = gpar(fontsize = 10, fontface = "bold"))
  dev.off()

  invisible(MA)
}

# ---- Figure S2: productivity / income meta-analysis -------------------------
MA_prod <- make_forest(
  df_forest = data.frame(
    Paper = c("Naidoo et al. (2016)",
              "Reddy et al. (2018)",
              "Sagemüller et al. (2022)",
              "Sehrin et al. (2024)",
              "Everett et al. (2026)",
              "Pant et al. (2025)"),
    Effect    = c(0.064, 0.217,  0.68,  0.33, 0.079, 0.057),
    Lower     = c(0.052,  0.19,  0.07,  0.03,  0.01, 0.0104),
    Upper     = c(0.077,  0.24,  1.28,  0.75,  0.15,  0.104),
    Treatment = c(268  ,   376,   176,   423,   134,   344),
    Control   = c(NA   ,   375,    79,   401,   188,   338)),
  xlab   = "% Increase in Productivity / Income",
  title  = "Impacts of Refractive Error Correction on Productivity / Income Outcomes ",
  xticks = c(-0.2, 0, 0.2, 0.4, 0.6, 0.8, 1, 1.2, 1.4),
  out_png = file.path(results_dir, "Figure_MA_productivity.png"))

# ---- Figure S3: learning-outcome RCT meta-analysis --------------------------
MA_learn <- make_forest(
  df_forest = data.frame(
    Paper = c("Ma et al. (2014)", "Ma et al. (2014)", "Glewwe et al. (2016)",
              "Ma et al. (2018)", "Nie et al. (2020)"),
    Effect    = c(0.11,  0.04, 0.158, 0.25,  0.142),
    Lower     = c(0.01, -0.05, 0.005, 0.01, -0.003),
    Upper     = c(0.21,  0.14, 0.311, 0.48,  0.287),
    Treatment = c(1153,   988,  1528,  433,    476),
    Control   = c(1036,  1036,  1001,  516,    434)),
  xlab   = "Effect Size",
  title  = "Providing children with glasses increases learning by 0.11 standard deviations of test score improvement (intent-to-treat)",
  xticks = c(-0.1, 0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7),
  out_png = file.path(results_dir, "Figure_MA_learning.png"))

# =============================================================================
# SECTION 5: persistence-relaxation check (SI Appendix, section 1.3.4)
# =============================================================================

# Reproduces the quantitative result in SI Appendix, section 1.3.4.
kids_re <- df_model_benefits %>%
  filter(type %in% c("5 to 9", "10 to 14"),
         cause_name == "Refractive disorders")
kids_by_year <- sapply(26:30, function(y)
  sum(kids_re[[paste0("success_RE_opto_",   y)]], na.rm = TRUE) +
  sum(kids_re[[paste0("success_mobref_RE_", y)]], na.rm = TRUE))
names(kids_by_year) <- paste0("20", 26:30)

base_averted <- vi_averted$Averted_2030[vi_averted$Cause == "Total"]
bau_2030     <- vi_averted$Baseline_2030[vi_averted$Cause == "Total"]
kids_26_29   <- sum(kids_by_year[1:4])
relaxed_averted <- base_averted - kids_26_29

persistence_check <- data.frame(
  Quantity = c(paste0("Children successfully treated for distance RE, ",
                      names(kids_by_year)),
               "Children treated 2026-2029 (re-entering pool under 1-year reading)",
               "Cases averted 2030 - base case (persistence maintained)",
               "Cases averted 2030 - strict 1-year spectacle-life reading",
               "Percent reduction - base case (%)",
               "Percent reduction - strict reading (%)"),
  Value = c(kids_by_year, kids_26_29, base_averted, relaxed_averted,
            100 * base_averted / bau_2030, 100 * relaxed_averted / bau_2030))

writexl::write_xlsx(persistence_check,
                    file.path(results_dir, "Persistence_check.xlsx"))

# =============================================================================
# SECTION 6: disability-weight demonstration (SI Appendix, section 2.11)
# =============================================================================

# Revalues the model's monetised benefits with the productivity loss for each
# condition set equal to its GBD 2013 disability weight (Salomon et al. 2015,
# Table 2). Costs, cases averted and non-monetised outcomes are unchanged.
#   - Employment (30.2%) and occupational productivity (10%): each row is
#     rescaled by weight / effect.
#   - Learning: the annual earnings gain from one corrected school year is set
#     to the weight of the child's distance-vision severity, using the model's
#     lifetime-earnings calculation and the severity mix of treated children.
#   - Caregiver productivity: kept at 5% and 10%. A variant drops it.

# ---- 6.1 Parameters ---------------------------------------------------------

# GBD 2013 disability weights (Salomon et al. 2015, Table 2)
base_params_dw <- list(
  dw = tribble(
    ~severity,          ~dw,
    "mild",             0.003,   # mild distance vision impairment
    "moderate",         0.031,   # moderate distance vision impairment
    "severe",           0.184,   # severe distance vision impairment
    "blindness",        0.187,   # blindness
    "near vision loss", 0.011    # presbyopia
  ),
  emp_inc  = params$benefits$emp_inc,    # 0.302 in the paper
  prod_inc = params$benefits$prod_inc    # 0.10 in the paper
)
params_dw <- base_params_dw

# ---- 6.2 Employment and occupational productivity ---------------------------

# Rescale each treated-case row by its disability weight
df_dw_adult <- df_benefits_USD %>%
  filter(year %in% 2026:2030) %>%
  left_join(params_dw$dw, by = "severity") %>%
  mutate(
    emp_dw_USD  = emp_gain_USD  * dw / params_dw$emp_inc,
    prod_dw_USD = prod_gain_USD * dw / params_dw$prod_inc,
    care_USD    = coalesce(care_msvi_gain_USD, 0) + coalesce(care_blind_gain_USD, 0)
  )

df_dw_adult_cty <- df_dw_adult %>%
  group_by(country_code) %>%
  summarise(
    emp_base  = sum(emp_gain_USD,  na.rm = TRUE),
    prod_base = sum(prod_gain_USD, na.rm = TRUE),
    care_base = sum(care_USD,      na.rm = TRUE),
    emp_dw    = sum(emp_dw_USD,    na.rm = TRUE),
    prod_dw   = sum(prod_dw_USD,   na.rm = TRUE),
    .groups   = "drop"
  )

# ---- 6.3 Learning -----------------------------------------------------------

# Severity mix of treated children (distance refractive error)
df_child_sev <- df_model_benefits %>%
  filter(type %in% c("5 to 9", "10 to 14"),
         cause_name == "Refractive disorders") %>%
  mutate(age_range = if_else(type == "5 to 9", "5_9", "10_14")) %>%
  group_by(country_code, age_range, severity) %>%
  summarise(n = sum(total_success, na.rm = TRUE), .groups = "drop_last") %>%
  mutate(share = n / sum(n),
         share = if_else(is.finite(share), share, 0)) %>%
  ungroup() %>%
  left_join(params_dw$dw, by = "severity")

# Annual earnings gain for one corrected school year: same steps as the model
# (Section 5, Future Productivity Benefits), with the annual gain year_increase
# set to the disability weight instead of EYOS x return to schooling
dw_learning_value <- function(df, year_increase) {
  df %>%
    ungroup() %>%
    mutate(
      benefit    = (1 + year_increase)^(14 - age + 1),
      URE_income = expected_income / benefit,
      REC_gain   = if_else(age <= 11,
                           (expected_income - URE_income) * (recent_rate_prim_enr / 100),
                           (expected_income - URE_income) * (recent_rate_sec_enr  / 100)),
      value      = (REC_gain / benefit_years) * interpolated_number
    ) %>%
    pull(value)
}

df_edu_dw <- df_full_edu %>%
  ungroup() %>%
  mutate(age_range = if_else(age <= 9, "5_9", "10_14")) %>%
  select(country_code, age, age_range, expected_income, benefit_years,
         interpolated_number, recent_rate_prim_enr, recent_rate_sec_enr,
         URE_cost, LL_impact, edu_return) %>%
  left_join(df_child_sev %>% select(country_code, age_range, severity, share, dw),
            by = c("country_code", "age_range"), relationship = "many-to-many") %>%
  mutate(value_dw = dw_learning_value(., dw) * share)

# The model credits the full one-year value across 2026-2030 (2025 share is 0)
df_edu_dw_cty <- df_edu_dw %>%
  group_by(country_code) %>%
  summarise(edu_dw = sum(value_dw, na.rm = TRUE), .groups = "drop") %>%
  left_join(df_full_edu %>% group_by(country_code) %>%
              summarise(edu_base = sum(URE_cost, na.rm = TRUE), .groups = "drop"),
            by = "country_code")

# ---- 6.4 Combine by country -------------------------------------------------

df_dw_cty <- df_CD_full %>%
  group_by(country_code) %>%
  summarise(cost = sum(total_cost_fin, na.rm = TRUE), .groups = "drop") %>%
  left_join(df_dw_adult_cty, by = "country_code") %>%
  left_join(df_edu_dw_cty,   by = "country_code") %>%
  mutate(across(c(emp_base:edu_base), ~ replace_na(.x, 0)),
         ben_base      = emp_base + prod_base + care_base + edu_base,
         ben_dw        = emp_dw   + prod_dw   + care_base + edu_dw,
         ben_dw_nocare = emp_dw   + prod_dw   + edu_dw,
         BCR_base      = ben_base      / cost,
         BCR_dw        = ben_dw        / cost,
         BCR_dw_nocare = ben_dw_nocare / cost)

dw_tot <- df_dw_cty %>%
  summarise(across(c(cost, emp_base:edu_base, edu_dw, ben_base, ben_dw,
                     ben_dw_nocare), sum))

dw_share_above <- function(x, k) 100 * mean(x > k, na.rm = TRUE)

# ---- 6.5 Checks -------------------------------------------------------------

# The base recomputation must reproduce the published model totals exactly
stopifnot(
  isTRUE(all.equal(dw_tot$emp_base,  emp_total)),
  isTRUE(all.equal(dw_tot$prod_base, prod_total)),
  isTRUE(all.equal(dw_tot$care_base, care_total)),
  isTRUE(all.equal(dw_tot$edu_base,  edu_total)),
  isTRUE(all.equal(dw_tot$cost,      cost_total)),
  # every country's base BCR matches the model's own country BCR
  isTRUE(all.equal(df_dw_cty$BCR_base[match(full_BCA_results$country_code, df_dw_cty$country_code)],
                   full_BCA_results$BCR)),
  # every row carrying an employment or productivity gain found its weight
  !any(is.na(df_dw_adult$dw) & (!is.na(df_dw_adult$emp_gain_USD) | !is.na(df_dw_adult$prod_gain_USD))),
  # every treated child's severity found its weight
  !anyNA(df_edu_dw$dw[df_edu_dw$share > 0]),
  # the learning step, given the paper's effect, reproduces the paper's total
  isTRUE(all.equal(sum(dw_learning_value(df_full_edu, df_full_edu$LL_impact * df_full_edu$edu_return / 100),
                       na.rm = TRUE), edu_total)),
  isTRUE(all.equal(sum(dw_learning_value(df_edu_dw, df_edu_dw$LL_impact * df_edu_dw$edu_return / 100) *
                       df_edu_dw$share, na.rm = TRUE), edu_total))
)

# ---- 6.6 Save ---------------------------------------------------------------

dw_summary <- tibble(
  category = c("Employment", "Occupational productivity", "Caregiver productivity",
               "Learning", "Total benefits", "Total costs", "BCR",
               "Countries with BCR > 15 (%)", "Countries with BCR > 5 (%)",
               "Countries with BCR > 1 (%)"),
  paper = with(dw_tot, c(emp_base, prod_base, care_base, edu_base, ben_base,
                         cost, ben_base / cost,
                         dw_share_above(df_dw_cty$BCR_base, 15),
                         dw_share_above(df_dw_cty$BCR_base, 5),
                         dw_share_above(df_dw_cty$BCR_base, 1))),
  disability_weights = with(dw_tot, c(emp_dw, prod_dw, care_base, edu_dw, ben_dw,
                                      cost, ben_dw / cost,
                                      dw_share_above(df_dw_cty$BCR_dw, 15),
                                      dw_share_above(df_dw_cty$BCR_dw, 5),
                                      dw_share_above(df_dw_cty$BCR_dw, 1))),
  dw_without_caregiving = with(dw_tot, c(emp_dw, prod_dw, 0, edu_dw, ben_dw_nocare,
                                         cost, ben_dw_nocare / cost,
                                         dw_share_above(df_dw_cty$BCR_dw_nocare, 15),
                                         dw_share_above(df_dw_cty$BCR_dw_nocare, 5),
                                         dw_share_above(df_dw_cty$BCR_dw_nocare, 1)))
)

dw_child_mix <- df_child_sev %>%
  group_by(severity, dw) %>%
  summarise(treated_children = sum(n), .groups = "drop") %>%
  mutate(share = treated_children / sum(treated_children))

writexl::write_xlsx(
  list(summary            = dw_summary,
       disability_weights = params_dw$dw,
       child_severity_mix = dw_child_mix,
       by_country         = df_dw_cty),
  file.path(results_dir, "DW_demonstration.xlsx"))
