# ============================================================================
# REPLICATION SCRIPT — ARAGUAIA RIVER RECREATIONAL VALUATION
# ============================================================================
# Title: Visitor Heterogeneity in Recreational Ecosystem Service Valuation
#        at the Araguaia River: Foundations for Tiered Conservation Finance
# 
# Authors: [Author names withheld for blind review]
# Journal: Environmental Impact Assessment Review (Elsevier)
# Submission Date: August 2026
# 
# Script Version: 2.0 (English, Bilingual Data Support)
# Created: 2026-08-09
# ============================================================================
#
# NOTE ON LANGUAGE:
# Raw data (db_modelo_novo_paper.csv) uses Portuguese variable names.
# This script immediately renames to English for code clarity and consistency
# with the English-language paper. See VARIABLE_DICTIONARY_PT_EN.md for mapping.
#
# ============================================================================

cat("\n")
cat(paste(rep("=", 80), collapse = ""))
cat("\n")
cat("REPLICATION SCRIPT — ARAGUAIA RIVER VALUATION STUDY\n")
cat(paste(rep("=", 80), collapse = ""))
cat("\n\n")

# ============================================================================
# 0. INSTALL REQUIRED PACKAGES
# ============================================================================

cat("Step 0: Installing required packages...\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

packages_needed <- c("tidyverse", "MASS", "VGAM", "modelsummary", "readr",
                     "texreg", "openxlsx")

for (pkg in packages_needed) {
  if (!require(pkg, character.only = TRUE)) {
    cat(sprintf("  Installing %s...\n", pkg))
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}

cat("\n✓ All packages loaded successfully\n\n")

# ============================================================================
# 1. LOAD DATA (Portuguese variable names)
# ============================================================================

cat("Step 1: Loading survey data...\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

data_path <- "db_paper.csv"   # local of database

if (!file.exists(data_path)) {
  stop(sprintf("File not found: %s\nPlease check the path and try again.", data_path))
}

db_raw <- read_csv(data_path, show_col_types = FALSE)

cat(sprintf("✓ Data loaded: %d rows, %d columns\n", nrow(db_raw), ncol(db_raw)))
cat("\n")

# ============================================================================
# 2. RENAME VARIABLES TO ENGLISH
# ============================================================================

cat("Step 2: Renaming Portuguese variables to English...\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

# VARIABLE MAPPING: Portuguese → English
# See VARIABLE_DICTIONARY_PT_EN.md for full documentation

db <- db_raw %>%
  rename(
    # Core variables for analysis
    visits = visit,
    travel_cost = pv,
    access_point = local,
    income = media_renda,
    permanence = permanencia,
    fishing = pesca_recreativa,
    marriage = est_civil,
    n_persons = n_pessoas,
    sex = sexo,
    education = escolar,
    camping = acampamento
  )

cat("Variable renaming complete:\n")
cat("  visit → visits\n")
cat("  pv → travel_cost\n")
cat("  local → access_point\n")
cat("  media_renda → income\n")
cat("  permanencia → permanence\n")
cat("  pesca_recreativa → fishing\n")
cat("  est_civil → marriage\n")
cat("  n_pessoas → n_persons\n")
cat("  sexo → sex\n")
cat("  escolar → education\n")
cat("  acampamento → camping\n\n")

# ============================================================================
# 3. DATA SUMMARY & VARIABLE CODIFICATION
# ============================================================================

cat("Step 3: Data summary\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

cat("Dependent Variable: visits (number of trips in previous 12 months)\n")
cat(sprintf("  Mean: %.2f\n", mean(db$visits, na.rm = TRUE)))
cat(sprintf("  SD: %.2f\n", sd(db$visits, na.rm = TRUE)))
cat(sprintf("  Range: %d to %d\n", min(db$visits, na.rm = TRUE), 
            max(db$visits, na.rm = TRUE)))
cat(sprintf("  Median: %d\n\n", median(db$visits, na.rm = TRUE)))

cat("Key Variables Codification:\n")
cat("  • travel_cost: Travel cost (R$ per trip)\n")
cat("  • access_point: Access point (Aruanã, Bandeirantes, Luiz Alves, São Félix)\n")
cat("  • income: Household monthly income (R$)\n")
cat("  • permanence: Length of stay (days)\n")
cat("  • fishing: Fishing motivation (1=yes, 0=no)\n")
cat("  • marriage: Marital status (1=married/partnered, 0=otherwise)\n")
cat("  • n_persons: Group size (number of people)\n")
cat("  • sex: Sex (1=male, 0=female)\n")
cat("  • education: Education (1=college+, 0=otherwise)\n")
cat("  • camping: Camping status (1=camper, 0=day-tripper)\n\n")

# ============================================================================
# 4. PREPARE ANALYTICAL SAMPLES
# ============================================================================

cat("Step 4: Preparing analytical samples\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

# Full sample: complete cases on key variables
sample_full <- db %>%
  filter(!is.na(visits) & !is.na(travel_cost) & !is.na(income) & 
         !is.na(permanence) & !is.na(fishing) & !is.na(education)) %>%
  mutate(access_point = relevel(factor(access_point), ref = "Aruanã"))

n_full <- nrow(sample_full)

# Campers-only sample
sample_campers <- sample_full %>%
  filter(camping == 1)

n_campers <- nrow(sample_campers)

cat(sprintf("✓ FULL SAMPLE: n = %d\n", n_full))
cat(sprintf("✓ CAMPERS: n = %d (subset of full sample)\n", n_campers))
cat(sprintf("✓ DAY-TRIPPERS: n = %d\n\n", n_full - n_campers))

# ============================================================================
# 5. MODEL ESTIMATION — FULL SAMPLE
# ============================================================================

cat("Step 5: Estimating models (FULL SAMPLE)\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

# Model specification (ENGLISH VARIABLES)
formula_spec <- visits ~ travel_cost + access_point + income + permanence + 
                         fishing + marriage + n_persons + sex + education

# Model 1: Poisson
cat("  Estimating Poisson model...\n")
mod_pois_full <- glm(formula_spec,
                     family = poisson(link = "log"),
                     data = sample_full)

# Model 2: Negative Binomial
cat("  Estimating Negative Binomial model...\n")
mod_nb_full <- MASS::glm.nb(formula_spec,
                            data = sample_full,
                            na.action = na.omit)

# Model 3: Zero-Truncated Negative Binomial
cat("  Estimating Zero-Truncated Negative Binomial model...\n")
mod_ztnb_full <- VGAM::vglm(formula_spec,
                            family = VGAM::posnegbinomial(),
                            data = sample_full)

# Model 4: Endogenous-Correction Negative Binomial
cat("  Estimating Endogenous-Correction model...\n")
sample_full <- sample_full %>% mutate(visits_adjusted = visits - 1)
mod_endog_full <- VGAM::vglm(visits_adjusted ~ travel_cost + access_point + 
                             income + permanence + fishing + marriage + 
                             n_persons + sex + education,
                             family = VGAM::negbinomial(),
                             data = sample_full)

cat("✓ All FULL SAMPLE models estimated\n\n")

# ============================================================================
# 6. MODEL ESTIMATION — CAMPERS ONLY
# ============================================================================

cat("Step 6: Estimating models (CAMPERS ONLY)\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

# Model 1: Poisson
cat("  Estimating Poisson model...\n")
mod_pois_camp <- glm(formula_spec,
                     family = poisson(link = "log"),
                     data = sample_campers)

# Model 2: Negative Binomial
cat("  Estimating Negative Binomial model...\n")
mod_nb_camp <- MASS::glm.nb(formula_spec,
                            data = sample_campers,
                            na.action = na.omit)

# Model 3: Zero-Truncated Negative Binomial
cat("  Estimating Zero-Truncated Negative Binomial model...\n")
mod_ztnb_camp <- VGAM::vglm(formula_spec,
                            family = VGAM::posnegbinomial(),
                            data = sample_campers)

# Model 4: Endogenous-Correction Negative Binomial
cat("  Estimating Endogenous-Correction model...\n")
sample_campers <- sample_campers %>% mutate(visits_adjusted = visits - 1)
mod_endog_camp <- VGAM::vglm(visits_adjusted ~ travel_cost + access_point + 
                             income + permanence + fishing + marriage + 
                             n_persons + sex + education,
                             family = VGAM::negbinomial(),
                             data = sample_campers)

cat("✓ All CAMPERS models estimated\n\n")

# ============================================================================
# 7. MODEL COMPARISON
# ============================================================================

cat("Step 7: Model comparison (AIC, BIC, Log-likelihood)\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

extract_fit_stats <- function(model, model_name) {
  if (class(model)[1] %in% c("glm", "negbin")) {
    aic_val <- AIC(model)
    bic_val <- BIC(model)
    loglik_val <- logLik(model)[1]
  } else if (class(model)[1] == "vglm") {
    aic_val <- AIC(model)
    bic_val <- BIC(model)
    loglik_val <- logLik(model)[1]
  }
  data.frame(
    Model = model_name,
    AIC = aic_val,
    BIC = bic_val,
    LogLik = loglik_val
  )
}

# Full sample comparison
comp_full <- bind_rows(
  extract_fit_stats(mod_pois_full, "Poisson"),
  extract_fit_stats(mod_nb_full, "NegBin"),
  extract_fit_stats(mod_ztnb_full, "ZT-NB"),
  extract_fit_stats(mod_endog_full, "Endog")
)

cat(sprintf("FULL SAMPLE (n = %d)\n", n_full))
cat(sprintf("%-15s %12s %12s %12s\n", "Model", "AIC", "BIC", "Log-Lik"))
for (i in 1:nrow(comp_full)) {
  cat(sprintf("%-15s %12.2f %12.2f %12.2f\n",
              comp_full$Model[i], comp_full$AIC[i], comp_full$BIC[i], comp_full$LogLik[i]))
}

# Campers comparison
comp_campers <- bind_rows(
  extract_fit_stats(mod_pois_camp, "Poisson"),
  extract_fit_stats(mod_nb_camp, "NegBin"),
  extract_fit_stats(mod_ztnb_camp, "ZT-NB"),
  extract_fit_stats(mod_endog_camp, "Endog")
)

cat(sprintf("\nCAMPERS (n = %d)\n", n_campers))
cat(sprintf("%-15s %12s %12s %12s\n", "Model", "AIC", "BIC", "Log-Lik"))
for (i in 1:nrow(comp_campers)) {
  cat(sprintf("%-15s %12.2f %12.2f %12.2f\n",
              comp_campers$Model[i], comp_campers$AIC[i], comp_campers$BIC[i], comp_campers$LogLik[i]))
}

# Export comparison tables (ENGLISH names)
comp_full_export <- comp_full %>% rename(ModelName = Model)
comp_campers_export <- comp_campers %>% rename(ModelName = Model)

write_csv(comp_full_export, "RESULTADO_01_AIC_COMPLETA.csv")
write_csv(comp_campers_export, "RESULTADO_02_AIC_ACAMPANTES.csv")

cat("\n✓ Comparison tables saved to CSV\n\n")

# ============================================================================
# 8. PREFERRED MODEL COEFFICIENTS
# ============================================================================

cat("Step 8: Preferred model (Endogenous-Correction NB) coefficients\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

extract_coef <- function(model, sample_name) {
  coefs <- coef(model)
  coef_df <- data.frame(
    Variable = names(coefs),
    Coefficient = as.numeric(coefs),
    Sample = sample_name,
    row.names = NULL
  )
  return(coef_df)
}

coef_full <- extract_coef(mod_endog_full, "Full")
coef_camp <- extract_coef(mod_endog_camp, "Campers")

coef_combined <- bind_rows(coef_full, coef_camp)

cat("Coefficients summary:\n\n")
print(as_tibble(coef_combined), n = Inf)

write_csv(coef_combined, "RESULTADO_04_COEFICIENTES_ENDOG.csv")

cat("\n✓ Coefficients saved to CSV\n\n")

# ============================================================================
# 9. CONSUMER SURPLUS ESTIMATION
# ============================================================================

cat("Step 9: Consumer surplus estimation\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

beta_cost_full <- coef(mod_endog_full)["travel_cost"]
beta_cost_camp <- coef(mod_endog_camp)["travel_cost"]

cs_per_trip_full <- -1 / beta_cost_full
cs_per_trip_camp <- -1 / beta_cost_camp

mean_visits_full <- mean(sample_full$visits, na.rm = TRUE)
mean_visits_camp <- mean(sample_campers$visits, na.rm = TRUE)

cs_person_full <- cs_per_trip_full * mean_visits_full
cs_person_camp <- cs_per_trip_camp * mean_visits_camp

cs_agg_full <- cs_per_trip_full * nrow(sample_full)
cs_agg_camp <- cs_per_trip_camp * nrow(sample_campers)

exch_rate <- 5.20

cat("CS PER TRIP (point estimate):\n")
cat(sprintf("  FULL SAMPLE:  R$ %.2f (USD %.2f)\n", cs_per_trip_full, 
            cs_per_trip_full / exch_rate))
cat(sprintf("  CAMPERS:      R$ %.2f (USD %.2f)\n\n", cs_per_trip_camp, 
            cs_per_trip_camp / exch_rate))

cat("SAMPLE-LEVEL CONSUMER SURPLUS (aggregate):\n")
cat(sprintf("  FULL SAMPLE:  R$ %.0f (USD %.0f)\n", cs_agg_full, 
            cs_agg_full / exch_rate))
cat(sprintf("  CAMPERS:      R$ %.0f (USD %.0f)\n\n", cs_agg_camp, 
            cs_agg_camp / exch_rate))

cat("✓ Consumer surplus estimates calculated\n\n")

# ============================================================================
# 10. HETEROGENEITY ANALYSIS
# ============================================================================

cat("Step 10: Heterogeneity analysis (Campers vs. Day-trippers)\n")
cat(paste(rep("-", 80), collapse = ""))
cat("\n")

beta_fishing_full <- coef(mod_endog_full)["fishing"]
beta_fishing_camp <- coef(mod_endog_camp)["fishing"]
fishing_amp <- ((beta_fishing_camp - beta_fishing_full) / beta_fishing_full) * 100

premium_pct <- ((cs_per_trip_camp - cs_per_trip_full) / cs_per_trip_full) * 100

cat(sprintf("WTP PREMIUM (Campers vs Day-trippers):\n"))
cat(sprintf("  Full sample avg:     R$ %.2f per trip\n", cs_per_trip_full))
cat(sprintf("  Campers avg:         R$ %.2f per trip\n", cs_per_trip_camp))
cat(sprintf("  Premium:             %.1f%%\n\n", premium_pct))

cat(sprintf("FISHING MOTIVATION AMPLIFICATION:\n"))
cat(sprintf("  β (Full):            %.4f\n", beta_fishing_full))
cat(sprintf("  β (Campers):         %.4f\n", beta_fishing_camp))
cat(sprintf("  Amplification:       %.1f%%\n\n", fishing_amp))

cat("✓ Heterogeneity analysis complete\n\n")

# ============================================================================
# FINAL SUMMARY
# ============================================================================

cat(paste(rep("=", 80), collapse = ""))
cat("\n")
cat("REPLICATION SCRIPT COMPLETE\n")
cat(paste(rep("=", 80), collapse = ""))
cat("\n\n")

cat("Generated files:\n")
cat("  1. RESULTADO_01_AIC_COMPLETA.csv ............. Full sample model comparison\n")
cat("  2. RESULTADO_02_AIC_ACAMPANTES.csv .......... Campers model comparison\n")
cat("  3. RESULTADO_04_COEFICIENTES_ENDOG.csv ..... Final model coefficients\n\n")

cat("Data flow:\n")
cat("  Raw data (Portuguese) → Loaded\n")
cat("  Variables → Renamed to English (Step 2)\n")
cat("  Analysis → Conducted in English (Steps 3-10)\n")
cat("  See VARIABLE_DICTIONARY_PT_EN.md for mapping\n\n")

# ============================================================================
# END OF SCRIPT
# ============================================================================

