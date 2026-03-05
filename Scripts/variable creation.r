# ==============================================================================
# 03_variable_creation.R
# Purpose: Create all analysis variables
# ==============================================================================

source("scripts/01_setup.R")
data_raw <- readRDS("data/processed/00_raw_data.rds")


# Create analysis dataset
data_ari <- data_raw %>%
  mutate(
    # ===== SURVEY DESIGN VARIABLES =====
    weight_norm = v005 / 1000000,
    cluster = v021,
    strata = v023,
    
    # ===== OUTCOME: ARI (THREE DEFINITIONS) =====
    
    # Definition 1: ARI STRICT (cough + rapid breathing + fever) - PRIMARY
    ari_strict = case_when(
      h31 == 2 & h31b == 1 & h22 == 1 ~ "Yes ARI",
      h31 %in% c(0, 8) | h31b %in% c(0, 8) | h22 %in% c(0, 8) ~ "No ARI",
      TRUE ~ NA_character_
    ),
    ari_strict = factor(ari_strict, levels = c("No ARI", "Yes ARI")),
    
    # Definition 2: ARI SENSITIVE (cough + [rapid breathing OR fever])
    ari_sensitive = case_when(
      h31 == 2 & (h31b == 1 | h22 == 1) ~ "Yes",
      h31 %in% c(0, 8) ~ "No",
      TRUE ~ NA_character_
    ),
    ari_sensitive = factor(ari_sensitive, levels = c("No", "Yes")),
    
    # Definition 3: NON-FEBRILE SYMPTOMS (cough + rapid breathing, NO fever)
    ari_symptoms = case_when(
      h31 == 2 & h31b == 1 ~ "Yes",
      h31 %in% c(0, 8) | h31b %in% c(0, 8) ~ "No",
      TRUE ~ NA_character_
    ),
    ari_symptoms = factor(ari_symptoms, levels = c("No", "Yes")),
    
    # Individual symptoms (for Table 1)
    cough_re = case_when(
      h31 == 0 ~ "No",
      h31 %in% c(1, 2) ~ "Yes",
      h31 == 8 ~ "Don't know",
      TRUE ~ NA_character_
    ),
    
    fever_re = case_when(
      h22 == 0 ~ "No",
      h22 == 1 ~ "Yes",
      h22 == 8 ~ "Don't know",
      TRUE ~ NA_character_
    ),
    
    rapid_breath_re = case_when(
      h31b == 0 ~ "No",
      h31b == 1 ~ "Yes",
      h31b == 8 ~ "Don't know",
      TRUE ~ NA_character_
    ),
    
    # ===== EXPOSURE: COOKING FUEL =====
    fuel_category = case_when(
      v161 %in% c(1, 2, 3, 4, 5, 6) ~ "Clean",
      v161 %in% c(9, 10, 11, 12, 13, 14, 15, 16, 17) ~ "Solid biomass",
      v161 %in% c(7, 8) ~ "Kerosene/other petroleum",
      v161 %in% c(95, 96, 97) ~ "Other/no cooking",
      TRUE ~ NA_character_
    ),
    fuel_category = factor(fuel_category, 
                           levels = c("Clean", "Solid biomass", 
                                      "Kerosene/other petroleum", "Other/no cooking")),
    
    # ===== CHILD CHARACTERISTICS =====
    
    # Age in months (calculated from dates, NOT hw1)
    child_age_months = v008 - b3,
    
    # Age categories
    child_age_cat = case_when(
      child_age_months < 12 ~ "<12 mo",
      child_age_months >= 12 & child_age_months < 24 ~ "12-23 mo",
      child_age_months >= 24 & child_age_months < 60 ~ "24-59 mo",
      child_age_months >= 60 ~ NA_character_,
      TRUE ~ NA_character_
    ),
    child_age_cat = factor(child_age_cat, 
                           levels = c("<12 mo", "12-23 mo", "24-59 mo")),
    
    # Sex
    child_sex = case_when(
      b4 == 1 ~ "Male",
      b4 == 2 ~ "Female",
      TRUE ~ NA_character_
    ),
    child_sex = factor(child_sex, levels = c("Male", "Female")),
    
    # ===== NUTRITIONAL STATUS (using hw72) =====
    
    # Convert hw72 to Z-score (DHS stores as integer * 100)
    whz = hw72 / 100,
    
    # Flag implausible values
    whz = ifelse(whz < -5 | whz > 5, NA, whz),
    
    # Create wasting categories
    wasting = case_when(
      whz < -3 ~ "Severe wasting",
      whz >= -3 & whz < -2 ~ "Moderate wasting",
      whz >= -2 ~ "Not wasted",
      TRUE ~ NA_character_
    ),
    wasting = factor(wasting, levels = c("Not wasted", "Moderate wasting", "Severe wasting")),
    
    # Binary wasting (for regression)
    wasted_binary = case_when(
      whz < -2 ~ "Wasted",
      whz >= -2 ~ "Not wasted",
      TRUE ~ NA_character_
    ),
    wasted_binary = factor(wasted_binary, levels = c("Not wasted", "Wasted")),
    
    # ===== HOUSEHOLD CHARACTERISTICS =====
    
    # Wealth quintile
    wealth_quintile = case_when(
      v190 == 1 ~ "Poorest",
      v190 == 2 ~ "Poorer",
      v190 == 3 ~ "Middle",
      v190 == 4 ~ "Richer",
      v190 == 5 ~ "Richest",
      TRUE ~ NA_character_
    ),
    wealth_quintile = factor(wealth_quintile, 
                             levels = c("Poorest", "Poorer", "Middle", "Richer", "Richest")),
    
    # Residence
    residence = case_when(
      v025 == 1 ~ "Urban",
      v025 == 2 ~ "Rural",
      TRUE ~ NA_character_
    ),
    residence = factor(residence, levels = c("Urban", "Rural")),
    
    # Geopolitical zone
    zone = case_when(
      v024 == 1 ~ "North Central",
      v024 == 2 ~ "North East",
      v024 == 3 ~ "North West",
      v024 == 4 ~ "South East",
      v024 == 5 ~ "South South",
      v024 == 6 ~ "South West",
      TRUE ~ NA_character_
    ),
    zone = factor(zone, 
                  levels = c("North Central", "North East", "North West",
                             "South East", "South South", "South West")),
    
    # ===== PARENTAL EDUCATION =====
    
    # Mother's education
    mother_education = case_when(
      v106 == 0 ~ "No education",
      v106 == 1 ~ "Primary",
      v106 == 2 ~ "Secondary",
      v106 == 3 ~ "Higher",
      TRUE ~ NA_character_
    ),
    mother_education = factor(mother_education, 
                              levels = c("No education", "Primary", "Secondary", "Higher")),
    
    # Father's education
    father_education = case_when(
      v701 == 0 ~ "No education",
      v701 == 1 ~ "Primary",
      v701 == 2 ~ "Secondary",
      v701 == 3 ~ "Higher",
      v701 == 8 ~ "Don't know",
      TRUE ~ NA_character_
    ),
    father_education = factor(father_education, 
                              levels = c("No education", "Primary", "Secondary", 
                                         "Higher", "Don't know")),
    
    # ===== INTERSECTIONAL STRATA (for MAIHDA) =====
    intersection_strata = interaction(
      fuel_category,
      wealth_quintile,
      residence,
      zone,
      drop = TRUE
    )
  )

# Verification
cat("\n=== VARIABLE CREATION SUMMARY ===\n")
cat("Total observations:", nrow(data_ari), "\n\n")

cat("ARI Strict (primary):\n")
print(table(data_ari$ari_strict, useNA = "always"))

cat("\nARI Sensitive:\n")
print(table(data_ari$ari_sensitive, useNA = "always"))

cat("\nARI Symptoms (non-febrile):\n")
print(table(data_ari$ari_symptoms, useNA = "always"))

cat("\nFuel categories:\n")
print(table(data_ari$fuel_category, useNA = "always"))

cat("\nWasting categories:\n")
print(table(data_ari$wasting, useNA = "always"))

cat("\nIntersection strata created:", nlevels(data_ari$intersection_strata), "\n")

# Save processed data
saveRDS(data_ari, "data/processed/01_analysis_data.rds")

cat("\n=== Variable creation complete ===\n")