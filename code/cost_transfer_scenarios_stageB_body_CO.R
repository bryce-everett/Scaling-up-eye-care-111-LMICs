# Stage B — reconstruct the cost-transfer pipeline, build alternative-transfer
# unit-cost tables, and run the validation analytics

# Master unit costs
MU <- A$df_UC_master

# =====================================================================
# 1. Pipeline reconstruction gates
# =====================================================================
cat_mult <- function(svc) ifelse(grepl("cat_surg", svc), 2, 1)

MU <- MU %>%
  mutate(mult      = cat_mult(service),
         clin_base = clin_WF_costs_doubled / mult,           # undoubled final clinWF
         base4     = equip_cost_WA + medcons_costs_WA +
                     transport_costs_median + NC_WF_costs_median)

# Gate 1: component identity
stopifnot(max(abs(MU$base4 + MU$clin_WF_costs_doubled - MU$total_UC_NO)) < 1e-5)

# Gate 2: anchoring ratio (clin_base / WHOC) constant within region x service
rat <- MU %>%
  mutate(r = clin_base / outpatient_cost_by_service) %>%
  group_by(`WHO Region`, service) %>%
  summarise(ratio = median(r), rel_spread = (max(r) - min(r)) / median(r), .groups = "drop")
stopifnot(nrow(rat) == 90, max(rat$rel_spread) < 5e-3)
MU <- MU %>% left_join(rat %>% select(`WHO Region`, service, ratio),
                       by = c("WHO Region", "service"))

# Hierarchical-anchor detection
OBS_REGIONS <- c("Africa", "Americas", "South-East Asia",
                 "Western Pacific", "Eastern Mediterranean")
donor_of <- rat %>%
  rename(region = `WHO Region`) %>%
  group_by(service) %>%
  group_modify(function(g, key) {
    obs_g <- g %>% filter(region %in% OBS_REGIONS)
    g$donor <- vapply(seq_len(nrow(g)), function(i) {
      if (g$region[i] %in% OBS_REGIONS) return(g$region[i])
      hit <- obs_g$region[abs(obs_g$ratio - g$ratio[i]) < 1e-6 * abs(g$ratio[i])]
      if (length(hit) >= 1) hit[1] else NA_character_
    }, character(1))
    g
  }) %>% ungroup() %>% select(region, service, donor)

rebuild_total <- function(tab, clin_new) {
  # returns a master-UC table with new (undoubled) clinWF vector
  tab$clin_WF_costs_doubled <- clin_new * tab$mult
  tab$total_UC_NO           <- tab$base4 + tab$clin_WF_costs_doubled
  tab
}
strip_cols <- function(tab) tab[, names(A$df_UC_master)]   # drop helper cols for model

# =====================================================================
# 2. Auxiliary data
# =====================================================================
# ---- WHO-CHOICE 2021 published tables (with 95% UIs), extracted earlier ----
WC <- read.csv(file.path(DATA_DIR, "WHOCHOICE_2021_unit_costs_with_95UI.csv"),
               check.names = FALSE, stringsAsFactors = FALSE)

# name map: model country -> WHO-CHOICE entity
wc_entities <- unique(WC$entity)
manual_map <- c("Bolivia"        = "Bolivia Plurinational States of",
                "Eswatini"       = "Swaziland",
                "Lao PDR"        = "Lao People's Democratic Republic",
                "North Macedonia"= "The former Yugoslav Republic of Macedonia",
                "Vietnam"        = "Viet Nam",
                "Viet Nam"       = "Viet Nam",
                "Tanzania"       = "United Republic of Tanzania",
                "Moldova"        = "Republic of Moldova",
                "Iran"           = "Iran (Islamic Republic of)",
                "Congo, Dem. Rep." = "Democratic Republic of the Congo",
                "Congo, Rep."    = "Congo",
                "Egypt, Arab Rep." = "Egypt",
                "Yemen, Rep."    = "Yemen",
                "Gambia, The"    = "Gambia",
                "Kyrgyz Republic"= "Kyrgyzstan",
                "St. Lucia"      = "Saint Lucia",
                "St. Vincent and the Grenadines" = "Saint Vincent and the Grenadines",
                "Micronesia, Fed. Sts." = "Micronesia (Federated States of)",
                "Turkiye"        = "Turkey", "Türkiye" = "Turkey",
                "Cote d'Ivoire"  = "C?te d'Ivoire",
                "Cabo Verde"     = "Cabo Verde Republic of",
                "Venezuela, RB"  = "Venezuela (Bolivarian Republic of)",
                "Korea, Dem. People's Rep." = "Democratic People's Republic of Korea",
                "Syrian Arab Republic" = "Syrian Arab Republic",
                "Sao Tome and Principe" = "Sao Tome and Principe")
model_countries <- unique(MU$country)
map_one <- function(cn) {
  if (cn %in% wc_entities) return(cn)
  if (cn %in% names(manual_map) && manual_map[[cn]] %in% wc_entities)
    return(manual_map[[cn]])
  norm <- function(x) gsub("[^a-z]", "", tolower(gsub("\\(.*\\)", "", x)))
  hit <- wc_entities[norm(wc_entities) == norm(cn)]
  if (length(hit) == 1) return(hit)
  NA_character_
}
name_map <- vapply(model_countries, map_one, character(1))
unmatched <- model_countries[is.na(name_map)]
stopifnot(all(unmatched %in% c("Somalia", "Zimbabwe")))   # expected absentees

# facility level per Outpatient_cost_type
lvl_of_type <- c(`1` = "Health Centre (no beds)", `2` = "Health Centre (with beds)",
                 `3` = "Primary Hospital",        `4` = "Tertiary Hospital")

WC$key <- paste(WC$series, WC$facility_level, WC$entity, sep = "|")
wc_val <- function(series, level, entity, col) {
  v <- WC[WC$key == paste(series, level, entity, sep = "|"), col]
  if (length(v) == 1) v else NA_real_
}

MU$wc_entity <- name_map[MU$country]
MU$fac_level <- lvl_of_type[as.character(MU$Outpatient_cost_type)]
MU$wc_mid  <- mapply(function(e, l) if (is.na(e)) NA_real_ 
                     else wc_val("outpatient", l, e, "model_prediction"), MU$wc_entity, MU$fac_level)
MU$wc_low  <- mapply(function(e, l) if (is.na(e)) NA_real_ 
                     else wc_val("outpatient", l, e, "low_95UI"),  MU$wc_entity, MU$fac_level)
MU$wc_high <- mapply(function(e, l) if (is.na(e)) NA_real_ 
                     else wc_val("outpatient", l, e, "high_95UI"), MU$wc_entity, MU$fac_level)

# Gate 3: for matched countries the published model prediction must equal the
# WHOC value already inside master_UC (same document, same column)
chk <- MU %>% filter(!is.na(wc_mid))
stopifnot(max(abs(chk$wc_mid - chk$outpatient_cost_by_service)) < 0.011)  # 2dp rounding in PDF

# inpatient values for the cataract-anchor scenario
inp_level <- function(svc) ifelse(svc == "community_cat_surg", "Primary Hospital", "Tertiary Hospital")
cat_rows  <- grepl("cat_surg", MU$service)
MU$wc_inp <- NA_real_
MU$wc_inp[cat_rows] <- mapply(function(e, l) if (is.na(e)) NA_real_ else wc_val("inpatient", l, e, "model_prediction"),
                              MU$wc_entity[cat_rows], inp_level(MU$service[cat_rows]))

# ---- observed primary data: country x service clinWF WAs + volumes ----
svc_map <- c("Community-based (outreach) Vision screening"                          = "community_screening",
             "Community-based (outreach) Vision exam"                               = "community_exam",
             "Community-based (outreach) Provision of readymade glasses"            = "community_RM_glasses",
             "Community-based (outreach) Provision of custom-made glasses"          = "community_CM_glasses",
             "Community-based (outreach) Cataract surgery "                         = "community_cat_surg",
             "School-based (outreach) Vision screening"                             = "school_screening",
             "School-based (outreach) Vision exam"                                  = "school_exam",
             "School-based (outreach) Provision of custom-made glasses"             = "school_CM_glasses",
             "Facility-based (primary) Vision exam"                                 = "prim_fac_exam",
             "Facility-based (primary) Provision of readymade glasses"              = "prim_fac_RM_glasses",
             "Facility-based (primary) Provision of custom-made glasses"            = "prim_fac_CM_glasses",
             "Facility-based (secondary/tertiary) Vision exam"                      = "sectert_exam",
             "Facility-based (secondary/tertiary) Provision of readymade glasses"   = "sectert_fac_RM_glasses",
             "Facility-based (secondary/tertiary) Provision of custom-made glasses" = "sectert_fac_CM_glasses",
             "Facility-based (secondary/tertiary) Cataract surgery "                = "sectert_fac_cat_surg")

names(svc_map) <- trimws(names(svc_map))   # read_excel trims trailing spaces in cells
wapc <- read_excel(file.path(DATA_DIR, "costing_country_weighted_averages.xlsx"),
                   sheet = "Weighted Average_Prov Country") %>%
  filter(Country != "Grand Total", !is.na(Country)) %>%
  transmute(country_v32 = Country, service = svc_map[trimws(Service)],
            vol = `Average of Service volume`) %>%
  filter(!is.na(service))
wapc$country <- wapc$country_v32  

OBS <- MU %>%
  filter(!is.na(clin_WF_costs_WA)) %>%
  select(country, country_code, service, `WHO Region`, income_subgroup,
         wa = clin_WF_costs_WA, whoc = outpatient_cost_by_service,
         wc_entity, fac_level) %>%
  left_join(wapc %>% select(country, service, vol), by = c("country", "service"))
stopifnot(nrow(OBS) == 147)
OBS$vol[is.na(OBS$vol)] <- median(OBS$vol, na.rm = TRUE)

# ---- GDP per capita (most recent, WDI file in data/) ----
gdp <- read_excel(file.path(DATA_DIR, "GDPpc_USD_WDI.xlsx"))
yr  <- grep("^YR", names(gdp), value = TRUE)
gdp_long <- gdp %>%
  pivot_longer(all_of(yr), names_to = "year", values_to = "gdppc") %>%
  mutate(gdppc = suppressWarnings(as.numeric(gdppc))) %>%
  filter(!is.na(gdppc)) %>%
  group_by(country_code) %>%
  slice_max(year, n = 1, with_ties = FALSE) %>% ungroup() %>%
  select(country_code, gdppc)
MU  <- MU  %>% left_join(gdp_long, by = "country_code")
OBS <- OBS %>% left_join(gdp_long, by = "country_code")
stopifnot(sum(is.na(MU$gdppc)) == 0)

# =====================================================================
# 3. Anchor constructions 
# =====================================================================
vw <- function(x, w) sum(x * w) / sum(w)
anchor_tab <- function(obs, groupvar) {
  obs %>% group_by(.data[[groupvar]], service) %>%
    summarise(n = n(),
              a_clin = vw(wa, vol),
              a_whoc = vw(whoc, vol), .groups = "drop") %>%
    rename(grp = 1) %>%
    mutate(ratio_new = a_clin / a_whoc)
}
glob <- OBS %>% group_by(service) %>%
  summarise(g_clin = vw(wa, vol), g_whoc = vw(whoc, vol), .groups = "drop") %>%
  mutate(ratio_glob = g_clin / g_whoc)

apply_anchor <- function(tab, groupvar, anch) {
  x <- tab %>%
    left_join(anch %>% select(grp, service, ratio_new),
              by = setNames(c("grp", "service"), c(groupvar, "service"))) %>%
    left_join(glob %>% select(service, ratio_glob), by = "service") %>%
    mutate(clin_new = coalesce(ratio_new, ratio_glob) * outpatient_cost_by_service)
  rebuild_total(tab, x$clin_new)
}

anch_reg <- anchor_tab(OBS, "WHO Region")
anch_inc <- anchor_tab(OBS, "income_subgroup")
uc_f0r <- apply_anchor(MU, "WHO Region",      anch_reg)   # regional
uc_f1  <- apply_anchor(MU, "income_subgroup", anch_inc)   # income-group 

# f1b: + EMC by income group (country-level obs WAs from v32 country sheet)
wapc_emc <- read_excel(file.path(DATA_DIR, "costing_country_weighted_averages.xlsx"),
                       sheet = "Weighted Average_Prov Country") %>%
  filter(Country != "Grand Total", !is.na(Country)) %>%
  transmute(country_v32 = Country, service = svc_map[trimws(Service)],
            equip = `Sum of Weighted Equipment`, cm = `Sum of Weighted CM`,
            vol = `Average of Service volume`) %>%
  filter(!is.na(service)) %>%
  mutate(country = country_v32) %>%
  left_join(MU %>% distinct(country, income_subgroup), by = "country")
emc_inc <- wapc_emc %>% group_by(income_subgroup, service) %>%
  summarise(equip_g = vw(equip, vol), cm_g = vw(cm, vol), .groups = "drop")
emc_glob <- wapc_emc %>% group_by(service) %>%
  summarise(equip_gl = vw(equip, vol), cm_gl = vw(cm, vol), .groups = "drop")
uc_f1b <- uc_f1 %>%
  left_join(emc_inc,  by = c("income_subgroup", "service")) %>%
  left_join(emc_glob, by = "service") %>%
  mutate(equip_cost_WA    = coalesce(equip_g, equip_gl),
         medcons_costs_WA = coalesce(cm_g,   cm_gl),
         base4 = equip_cost_WA + medcons_costs_WA +
                 transport_costs_median + NC_WF_costs_median,
         total_UC_NO = base4 + clin_WF_costs_doubled)

# =====================================================================
# 4. Regression transfers (with Duan smearing)
# =====================================================================
fit_transfer <- function(form, obs) {
  f <- lm(form, data = obs)
  smear <- mean(exp(residuals(f)))
  list(fit = f, smear = smear)
}
reg_gdp  <- fit_transfer(log(wa) ~ log(gdppc) + service, OBS)
reg_whoc <- fit_transfer(log(wa) ~ log(whoc)  + service, OBS)
pred_all <- function(m, tab, xvar) {
  nd <- data.frame(service = tab$service)
  nd$gdppc <- tab$gdppc; nd$whoc <- tab$outpatient_cost_by_service
  exp(predict(m$fit, newdata = nd)) * m$smear
}
uc_f2 <- rebuild_total(MU, pred_all(reg_gdp,  MU))
uc_f3 <- rebuild_total(MU, pred_all(reg_whoc, MU))

# =====================================================================
# 5. WHO-CHOICE published-bound scenarios + inpatient anchor
# =====================================================================
# anchors of the published series over each region's observed countries
obs_anch <- OBS %>%
  mutate(mid  = mapply(function(e,l) wc_val("outpatient", l, e, "model_prediction"), wc_entity, fac_level),
         low  = mapply(function(e,l) wc_val("outpatient", l, e, "low_95UI"),  wc_entity, fac_level),
         high = mapply(function(e,l) wc_val("outpatient", l, e, "high_95UI"), wc_entity, fac_level)) %>%
  group_by(`WHO Region`, service) %>%
  summarise(a_mid = vw(mid, vol), a_low = vw(low, vol), a_high = vw(high, vol), 
            .groups = "drop")

swap_series <- function(tab, colname, anchcol) {
  x <- tab %>%
    left_join(donor_of, by = c("WHO Region" = "region", "service")) %>%
    left_join(obs_anch %>% rename(donor = `WHO Region`), by = c("donor", "service")) %>%
    mutate(fac  = ifelse(is.na(.data[[colname]]) | is.na(.data[[anchcol]]) | is.na(a_mid),
                         1, (.data[[colname]] / wc_mid) * (a_mid / .data[[anchcol]])),
           clin_new = clin_base * fac)
  rebuild_total(tab, x$clin_new)
}
uc_f4a <- swap_series(MU, "wc_low",  "a_low")    # consistent swap, low series
uc_f5a <- swap_series(MU, "wc_high", "a_high")   # consistent swap, high series

bound_only <- function(tab, colname) {
  fac <- ifelse(is.na(tab[[colname]]) | is.na(tab$wc_mid), 1, tab[[colname]] / tab$wc_mid)
  rebuild_total(tab, tab$clin_base * fac)
}
uc_f4b <- bound_only(MU, "wc_low")               # bounding, low
uc_f5b <- bound_only(MU, "wc_high")              # bounding, high

# f6: inpatient bed-day variation for the two cataract services
inp_anch <- OBS %>% filter(grepl("cat_surg", service)) %>%
  mutate(inp = mapply(function(e,s) if (is.na(e)) NA_real_ else
                        wc_val("inpatient", inp_level(s), e, "model_prediction"),
                      wc_entity, service),
         mid = mapply(function(e,l) wc_val("outpatient", l, e, "model_prediction"),
                      wc_entity, fac_level)) %>%
  group_by(`WHO Region`, service) %>%
  summarise(a_inp = vw(inp, vol), a_out = vw(mid, vol), .groups = "drop")
f6tab <- MU %>%
  left_join(donor_of, by = c("WHO Region" = "region", "service")) %>%
  left_join(inp_anch %>% rename(donor = `WHO Region`), by = c("donor", "service")) %>%
  mutate(fac = ifelse(grepl("cat_surg", service) & !is.na(wc_inp) & !is.na(a_inp),
                      (wc_inp / a_inp) / (outpatient_cost_by_service / a_out), 1),
         clin_new = clin_base * fac)
uc_f6 <- rebuild_total(MU, f6tab$clin_new)

# f7: surveyed countries keep their own primary WAs (no smoothing for them)
own <- MU %>% left_join(OBS %>% select(country_code, service, wa),
                        by = c("country_code", "service")) %>%
  mutate(clin_new = coalesce(wa, clin_base))
uc_f7 <- rebuild_total(MU, own$clin_new)

scenarios <- list(f0r = uc_f0r, f1 = uc_f1, f1b = uc_f1b, f2 = uc_f2, f3 = uc_f3,
                  f4a = uc_f4a, f5a = uc_f5a, f4b = uc_f4b, f5b = uc_f5b,
                  f6 = uc_f6, f7 = uc_f7)
scenarios <- lapply(scenarios, strip_cols)
for (nm in names(scenarios)) stopifnot(!any(is.na(scenarios[[nm]]$total_UC_NO)),
                                       all(scenarios[[nm]]$total_UC_NO >= 0))

# =====================================================================
# 6. Linear cost predictor from stage-A quantity coefficients
# =====================================================================
Q <- bind_rows(lapply(names(A$q_list), function(s)
  A$q_list[[s]] %>% mutate(service = s)))       # q = dCost/dTotalUC_NO (incl 1.3 OH)
predict_cost <- function(uc_tab) {
  d <- uc_tab %>% select(country_code, service, total_UC_NO) %>%
    left_join(A$df_UC_master %>% select(country_code, service, base_NO = total_UC_NO),
              by = c("country_code", "service")) %>%
    left_join(Q, by = c("country_code", "service"))
  A$base$cost + sum(d$q * (d$total_UC_NO - d$base_NO), na.rm = TRUE)
}
lin_pred <- vapply(scenarios, predict_cost, numeric(1))

# =====================================================================
# 7. Validation analytics
# =====================================================================
# ---- 7.1 regression diagnostics ----
diag_tab <- function(m, label) {
  f <- m$fit; s <- summary(f)
  pi95 <- predict(f, interval = "prediction", level = 0.95)
  cover <- mean(log(OBS$wa) >= pi95[, "lwr"] & log(OBS$wa) <= pi95[, "upr"])
  sh <- shapiro.test(residuals(f))
  data.frame(model = label, n = nobs(f), r2 = s$r.squared, adj_r2 = s$adj.r.squared,
             sigma = s$sigma, smear = m$smear,
             beta_x = coef(f)[2], se_x = s$coefficients[2, 2], p_x = s$coefficients[2, 4],
             pi95_coverage = cover, shapiro_W = sh$statistic, shapiro_p = sh$p.value,
             resid_skew = mean(scale(residuals(f))^3),
             resid_kurt = mean(scale(residuals(f))^4))
}
reg_diag  <- rbind(diag_tab(reg_gdp, "log clinWF ~ log GDPpc + service FE"),
                   diag_tab(reg_whoc, "log clinWF ~ log WHO-CHOICE + service FE"))
coef_gdp  <- as.data.frame(summary(reg_gdp$fit)$coefficients)  %>% mutate(term = rownames(.), model = "GDPpc")
coef_whoc <- as.data.frame(summary(reg_whoc$fit)$coefficients) %>% mutate(term = rownames(.), model = "WHO-CHOICE")

# ---- 7.2 LOOCV by country, four transfer methods ----
loo_rows <- list()
for (cc in unique(OBS$country)) {
  tr <- OBS %>% filter(country != cc)
  te <- OBS %>% filter(country == cc)
  ar <- anchor_tab(tr, "WHO Region");  ai <- anchor_tab(tr, "income_subgroup")
  gl <- tr %>% group_by(service) %>%
    summarise(rg = vw(wa, vol) / vw(whoc, vol), .groups = "drop")
  pick <- function(anch, gvar) {
    te %>% left_join(anch %>% select(grp, service, ratio_new),
                     by = setNames(c("grp", "service"), c(gvar, "service"))) %>%
      left_join(gl, by = "service") %>%
      mutate(p = coalesce(ratio_new, rg) * whoc) %>% pull(p)
  }
  p_reg <- pick(ar, "WHO Region"); p_inc <- pick(ai, "income_subgroup")
  fg <- lm(log(wa) ~ log(gdppc) + service, data = tr)
  fw <- lm(log(wa) ~ log(whoc)  + service, data = tr)
  sm_g <- mean(exp(residuals(fg))); sm_w <- mean(exp(residuals(fw)))
  loo_rows[[cc]] <- te %>%
    mutate(pred_regional = p_reg, pred_income = p_inc,
           pred_gdp  = ifelse(service %in% tr$service,
                              exp(predict(fg, newdata = te)) * sm_g, NA),
           pred_whoc = ifelse(service %in% tr$service,
                              exp(predict(fw, newdata = te)) * sm_w, NA))
}
LOO <- bind_rows(loo_rows)
loo_metrics <- function(pred, obs = LOO$wa, vol = LOO$vol) {
  ok <- !is.na(pred) & pred > 0 & obs > 0
  data.frame(n = sum(ok),
             rmse_log = sqrt(mean((log(pred[ok]) - log(obs[ok]))^2)),
             median_abs_pct_err = median(abs(pred[ok] / obs[ok] - 1)),
             within_2x = mean(pred[ok] / obs[ok] < 2 & pred[ok] / obs[ok] > .5),
             vw_aggregate_bias = sum(pred[ok] * vol[ok]) / sum(obs[ok] * vol[ok]) - 1)
}
loo_tab <- rbind(cbind(method = "Regional WHO-CHOICE anchoring (current)", loo_metrics(LOO$pred_regional)),
                 cbind(method = "Income-group WHO-CHOICE anchoring",       loo_metrics(LOO$pred_income)),
                 cbind(method = "OLS log GDPpc + service FE (smeared)",    loo_metrics(LOO$pred_gdp)),
                 cbind(method = "OLS log WHO-CHOICE + service FE (smeared)", loo_metrics(LOO$pred_whoc)))

# ---- 7.3 provider-level bootstrap (B = 1000, ALL primary-data components) ----
# Providers are resampled with replacement WITHIN region

# NOTE ON DATA AVAILABILITY: the resampling step below requires the
# provider-level cost file, which was collected under assurances of 
# confidentiality and is not distributed with this replication package
# (see the manuscript's Data Availability statement). When that file
# is present the resampling runs and saves its 1,000 replicate statistics to 
# bootstrap_draws_precomputed.rds; otherwise the precomputed replicates shipped 
# with the package are loaded, and every downstream computation reproduces 
# identically (the resampling is seeded, so the shipped replicates are exactly 
# what the confidential file produces).

PROVIDER_FILE <- file.path(DATA_DIR, "Data Summary Master.xlsm")
BOOT_PRE      <- file.path(DATA_DIR, "bootstrap_draws_precomputed.rds")
if (file.exists(PROVIDER_FILE)) {
ds <- read_excel(PROVIDER_FILE, sheet = "data in USD")
names(ds)[c(1,2,3,4,5,6,7,8,9,10,11,16,17,22)] <-
  c("site","location","svc_raw","offered","equip","cm","clin_uc","ncwf",
    "transport","accom","perdiem","vol","country_ds","region_ds")
ds$service <- svc_map[trimws(paste0(ds$location, " ", ds$svc_raw))]
prov <- ds %>%
  filter(tolower(trimws(as.character(offered))) == "yes",
         !is.na(service), is.finite(vol), vol > 0) %>%
  mutate(across(c(equip, cm, ncwf, transport, accom, perdiem, clin_uc),
                ~ coalesce(suppressWarnings(as.numeric(.)), 0)),
         travel3 = transport + accom + perdiem) %>%
  select(site, region_ds, country_ds, service, clin_uc, equip, cm, ncwf, travel3, vol)
if (MERGE_MEX_PROVIDERS)
  prov$site[prov$site %in% c("MEX01", "MEX03")] <- "MEX01_03"

# country-level WHOC for provider rows (join through master by country name)
prov$country_ds[prov$country_ds == "Vietnam"]  <- "Viet Nam"
prov$country_ds[prov$country_ds == "Tanzania"] <- "United Republic of Tanzania"
whoc_lu <- MU %>% distinct(country, service, whoc = outpatient_cost_by_service)
prov <- prov %>% left_join(whoc_lu, by = c("country_ds" = "country", "service"))
stopifnot(sum(is.na(prov$whoc)) == 0)

reg_map <- c("African Region" = "Africa", "Region of the Americas" = "Americas",
             "South-East Asia Region" = "South-East Asia",
             "Western Pacific Region" = "Western Pacific",
             "Eastern Mediterranean Region" = "Eastern Mediterranean")
prov$region <- reg_map[prov$region_ds]
stopifnot(!any(is.na(prov$region)))
MEDIAN_REGIONS <- c("Africa", "Americas", "South-East Asia")  # v32 median sheets
nzmed <- function(x) { x <- x[x > 0]; if (!length(x)) 0 else median(x) }

chan_stats <- function(bs) {
  clin <- bs %>% filter(!is.na(whoc)) %>% group_by(region, service) %>%
    summarise(r = vw(clin_uc, vol) / vw(whoc, vol), .groups = "drop")
  ecm <- bs %>% group_by(region, service) %>%
    summarise(eq = vw(equip, vol), cm = vw(cm, vol),
              tr = vw(travel3, vol), nc = vw(ncwf, vol), .groups = "drop")
  med <- ecm %>% filter(region %in% MEDIAN_REGIONS) %>% group_by(service) %>%
    summarise(tr_med = nzmed(tr), nc_med = nzmed(nc), .groups = "drop")
  list(clin = clin, ecm = ecm %>% select(region, service, eq, cm), med = med)
}

B <- B_REPS; set.seed(SEED)
draws <- vector("list", B)
for (b in 1:B) {
  bs <- do.call(rbind, lapply(split(prov, prov$region), function(g) {
    ss <- unique(g$site)
    take <- sample(ss, length(ss), replace = TRUE)
    do.call(rbind, lapply(take, function(s) g[g$site == s, ]))
  }))
  draws[[b]] <- chan_stats(bs)
}
prov_regions <- unique(prov$region)
saveRDS(list(draws = draws, prov_regions = prov_regions,
             n_providers = length(unique(prov$site)),
             B = B, seed = SEED, merge_mex = MERGE_MEX_PROVIDERS),
        file.path(results_dir, "bootstrap_draws_precomputed.rds"))  # written to results/; data/ is never modified
} else {
pre <- readRDS(BOOT_PRE)
stopifnot(pre$B == B_REPS, pre$seed == SEED,
          identical(pre$merge_mex, MERGE_MEX_PROVIDERS))
draws <- pre$draws
prov_regions <- pre$prov_regions
B <- pre$B
}

# per-cell bootstrap summaries + degeneracy flags
degen_rule <- function(med, spread) med <= 0 | spread <= 1e-12 * pmax(abs(med), 1e-12)
CL <- bind_rows(lapply(draws, `[[`, "clin"), .id = "b")
bs_sum <- CL %>% group_by(region, service) %>%
  summarise(med = median(r), lo = quantile(r, .025), hi = quantile(r, .975),
            n_b = n(), spread = max(r) - min(r), .groups = "drop") %>%
  mutate(degenerate = degen_rule(med, spread),
         rel_lo = ifelse(degenerate, NA, lo / med),
         rel_hi = ifelse(degenerate, NA, hi / med),
         note = ifelse(degenerate,
                       "degenerate cell (single provider or zero median) — service-level fallback used in intervals", ""))

EC <- bind_rows(lapply(draws, `[[`, "ecm"), .id = "b")
ecm_sum <- EC %>% pivot_longer(c(eq, cm), names_to = "chan", values_to = "v") %>%
  group_by(chan, region, service) %>%
  summarise(med = median(v), lo = quantile(v, .025), hi = quantile(v, .975),
            n_b = n(), spread = max(v) - min(v), .groups = "drop") %>%
  mutate(degenerate = degen_rule(med, spread))
MD <- bind_rows(lapply(draws, `[[`, "med"), .id = "b")
med_sum <- MD %>% pivot_longer(c(tr_med, nc_med), names_to = "chan", values_to = "v") %>%
  group_by(chan, service) %>%
  summarise(med = median(v), lo = quantile(v, .025), hi = quantile(v, .975),
            n_b = n(), spread = max(v) - min(v), .groups = "drop") %>%
  mutate(degenerate = degen_rule(med, spread))

comp_ci <- bind_rows(
  bs_sum %>% transmute(component = "clinWF anchor ratio (regional)", region, 
                       service, med, lo, hi, n_b, degenerate),
  ecm_sum %>% mutate(component = ifelse(chan == "eq",
                       "equipment regional weighted average",
                       "medicines/consumables regional weighted average")) %>%
    select(component, region, service, med, lo, hi, n_b, degenerate),
  med_sum %>% mutate(component = ifelse(chan == "tr_med",
                       "transport & accommodation non-zero median (global)",
                       "non-clinical workforce non-zero median (global)"),
                     region = NA_character_) %>%
    select(component, region, service, med, lo, hi, n_b, degenerate))

# joint re-pricing through the linear cost predictor; one column of unit-cost
# draws per replicate (TNO) for country x service interval construction
mu_slim <- MU %>%
  select(country, country_code, service, `WHO Region`, income_subgroup,
         equip_cost_WA, medcons_costs_WA, transport_costs_median,
         NC_WF_costs_median, clin_base, mult, base_NO = total_UC_NO) %>%
  left_join(donor_of, by = c("WHO Region" = "region", "service")) %>%
  left_join(Q, by = c("country_code", "service"))
mu_slim$ecm_region <- ifelse(mu_slim$`WHO Region` %in% prov_regions,
                             mu_slim$`WHO Region`, NA_character_)

clin_med_lu <- bs_sum %>% select(region, service, med_clin = med, deg_clin = degenerate)
ecm_med_lu <- ecm_sum %>% select(chan, region, service, med, degenerate) %>%
  pivot_wider(names_from = chan, values_from = c(med, degenerate))
med_med_lu <- med_sum %>% select(chan, service, med, degenerate) %>%
  pivot_wider(names_from = chan, values_from = c(med, degenerate))

cost_full <- cost_clin <- numeric(B)
TNO <- matrix(NA_real_, nrow(mu_slim), B)
for (b in 1:B) {
  d <- draws[[b]]
  rel_clin_b <- d$clin %>% left_join(clin_med_lu, by = c("region", "service")) %>%
    mutate(rel = ifelse(deg_clin, NA, r / med_clin)) %>% select(region, service, rel)
  fb_clin_b <- rel_clin_b %>% group_by(service) %>%
    summarise(fbr = mean(rel, na.rm = TRUE), .groups = "drop") %>%
    mutate(fbr = ifelse(is.nan(fbr), 1, fbr))
  rel_ecm_b <- d$ecm %>% left_join(ecm_med_lu, by = c("region", "service")) %>%
    mutate(rel_eq = ifelse(degenerate_eq, NA, eq / med_eq),
           rel_cm = ifelse(degenerate_cm, NA, cm / med_cm)) %>%
    select(region, service, rel_eq, rel_cm)
  fb_ecm_b <- rel_ecm_b %>% group_by(service) %>%
    summarise(fb_eq = mean(rel_eq, na.rm = TRUE),
              fb_cm = mean(rel_cm, na.rm = TRUE), .groups = "drop") %>%
    mutate(across(c(fb_eq, fb_cm), ~ ifelse(is.nan(.), 1, .)))
  rel_med_b <- d$med %>% left_join(med_med_lu, by = "service") %>%
    mutate(rel_tr = ifelse(degenerate_tr_med, 1, tr_med / med_tr_med),
           rel_nc = ifelse(degenerate_nc_med, 1, nc_med / med_nc_med)) %>%
    select(service, rel_tr, rel_nc)
  t2 <- mu_slim %>%
    left_join(rel_clin_b %>% rename(donor = region), by = c("donor", "service")) %>%
    left_join(fb_clin_b, by = "service") %>%
    left_join(rel_ecm_b %>% rename(ecm_region = region), by = c("ecm_region", "service")) %>%
    left_join(fb_ecm_b, by = "service") %>%
    left_join(rel_med_b, by = "service") %>%
    mutate(rel = coalesce(rel, fbr, 1),
           rel_eq = coalesce(rel_eq, fb_eq, 1), rel_cm = coalesce(rel_cm, fb_cm, 1),
           rel_tr = coalesce(rel_tr, 1), rel_nc = coalesce(rel_nc, 1),
           tno_full = equip_cost_WA * rel_eq + medcons_costs_WA * rel_cm +
                      transport_costs_median * rel_tr + NC_WF_costs_median * rel_nc +
                      clin_base * rel * mult,
           tno_clin = equip_cost_WA + medcons_costs_WA + transport_costs_median +
                      NC_WF_costs_median + clin_base * rel * mult)
  stopifnot(nrow(t2) == nrow(mu_slim))
  cost_full[b] <- A$base$cost + sum(t2$q * (t2$tno_full - t2$base_NO), na.rm = TRUE)
  cost_clin[b] <- A$base$cost + sum(t2$q * (t2$tno_clin - t2$base_NO), na.rm = TRUE)
  TNO[, b] <- t2$tno_full
}
bcr_full <- A$base$ben / cost_full
bcr_clin <- A$base$ben / cost_clin
qtl <- function(x) unname(quantile(x, c(.025, .5, .975)))
boot_bcr <- rbind(
  data.frame(design = "all primary-data components resampled (headline)",
             stat = c("cost_2.5", "cost_50", "cost_97.5", "BCR_2.5", "BCR_50", "BCR_97.5"),
             value = c(qtl(cost_full), qtl(bcr_full))),
  data.frame(design = "clinical-workforce channel only (comparison)",
             stat = c("cost_2.5", "cost_50", "cost_97.5", "BCR_2.5", "BCR_50", "BCR_97.5"),
             value = c(qtl(cost_clin), qtl(bcr_clin))))
# gate: the all-components interval must contain the workforce-only interval
stopifnot(quantile(cost_full, .975) >= quantile(cost_clin, .975) - 1e-6 * A$base$cost,
          quantile(cost_full, .025) <= quantile(cost_clin, .025) + 1e-6 * A$base$cost)

# share of clinWF cells relying on the service-level fallback
cov_tab <- mu_slim %>%
  left_join(bs_sum %>% select(region, service, deg = degenerate),
            by = c("donor" = "region", "service"))
frac_missing_ci <- mean(is.na(cov_tab$deg) | cov_tab$deg)

# ---- 7.4 unit-cost summary tables (regional / income / country) ----
# intervals = per-cell 2.5th/97.5th percentiles of the jointly re-priced
# unit-cost draws; clipped (rarely binding) to contain the central estimate
uc_lo_raw <- apply(TNO, 1, quantile, .025)
uc_hi_raw <- apply(TNO, 1, quantile, .975)
n_clip <- sum(uc_lo_raw > mu_slim$base_NO + 1e-12) +
          sum(uc_hi_raw < mu_slim$base_NO - 1e-12)
uc_country <- mu_slim %>%
  transmute(country, country_code, region = `WHO Region`, income = income_subgroup,
            service, total_UC_NO_central = base_NO,
            total_UC_NO_lo = pmin(uc_lo_raw, base_NO),
            total_UC_NO_hi = pmax(uc_hi_raw, base_NO))
zero_w <- with(uc_country, sum(total_UC_NO_hi - total_UC_NO_lo <=
                               1e-9 * pmax(total_UC_NO_central, 1e-9) &
                               total_UC_NO_central > 0))
stopifnot(zero_w == 0)
uc_regional <- uc_country %>% group_by(region, service) %>%
  summarise(mean_central = mean(total_UC_NO_central),
            mean_lo = mean(total_UC_NO_lo), mean_hi = mean(total_UC_NO_hi),
            n_countries = n(), .groups = "drop")
uc_income <- uc_country %>% group_by(income, service) %>%
  summarise(mean_central = mean(total_UC_NO_central),
            mean_lo = mean(total_UC_NO_lo), mean_hi = mean(total_UC_NO_hi),
            n_countries = n(), .groups = "drop")

# ---- 7.5 source-category decomposition of total modelled cost ----
src <- MU %>% select(country_code, service, mult, equip_cost_WA, medcons_costs_WA,
                     transport_costs_median, NC_WF_costs_median, clin_base) %>%
  left_join(Q, by = c("country_code", "service")) %>%
  mutate(q = coalesce(q, 0))                   # q already includes the 1.3 OH factor
is_glasses <- grepl("RM_glasses|CM_glasses", src$service)
is_catsurg <- grepl("cat_surg", src$service)
medcons_spectacles <- sum(src$q[is_glasses]  * src$medcons_costs_WA[is_glasses])
medcons_other      <- sum(src$q[!is_glasses] * src$medcons_costs_WA[!is_glasses])
medcons_cataract   <- sum(src$q[is_catsurg]  * src$medcons_costs_WA[is_catsurg])
src_tot <- data.frame(
  component = c("Equipment (regional weighted avg of primary data)",
                "Medicines/consumables (regional weighted avg of primary data)",
                "Spectacles (ready- and custom-made glasses; regional weighted avg of primary data)",
                "Transport & accommodation (non-zero median across the three regional weighted averages of primary data)",
                "Non-clinical workforce (non-zero median across the three regional weighted averages of primary data)",
                "Clinical workforce (WHO-CHOICE-anchored transfer of primary data)"),
  cost_usd = c(sum(src$q * src$equip_cost_WA), medcons_other, medcons_spectacles,
               sum(src$q * src$transport_costs_median), sum(src$q * src$NC_WF_costs_median),
               sum(src$q * src$clin_base * src$mult)))
src_tot$share_of_UC_driven_cost <- src_tot$cost_usd / sum(src_tot$cost_usd)
uc_driven <- sum(src_tot$cost_usd)
src_tot <- rbind(src_tot,
  data.frame(component = "  of which cataract surgery consumables (memo; included in medicines/consumables above)",
             cost_usd = medcons_cataract, share_of_UC_driven_cost = NA),
  data.frame(component = "Non-unit-cost items (training, counselling, travel — GDP-scaled/literature)",
             cost_usd = A$base$cost - uc_driven, share_of_UC_driven_cost = NA))

stageB_result <- list(scenarios = scenarios, lin_pred = lin_pred, rat = rat,
             anch_reg = anch_reg, anch_inc = anch_inc, reg_diag = reg_diag,
             coef_gdp = coef_gdp, coef_whoc = coef_whoc, loo_tab = loo_tab,
             bs_sum = bs_sum %>% select(-spread), comp_ci = comp_ci,
             boot_bcr = boot_bcr, cost_b_full = cost_full, cost_b_clin = cost_clin,
             uc_country = uc_country, uc_regional = uc_regional, uc_income = uc_income,
             donor_of = donor_of,
             src_tot = src_tot, unmatched_wc = unmatched, OBS = OBS,
             frac_missing_ci = frac_missing_ci, n_clip = n_clip,
             MERGE_MEX_PROVIDERS = MERGE_MEX_PROVIDERS)
