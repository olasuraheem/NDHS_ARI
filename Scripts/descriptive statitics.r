# ==============================================================================
# 04_descriptive_stats.R
# Purpose: Create Table 1 - Descriptive statistics
# ==============================================================================

source("scripts/01_setup.R")
data_ari <- readRDS("data/processed/01_analysis_data.rds")

# Create survey design
design <- svydesign(
  ids = ~cluster,
  strata = ~strata,
  weights = ~weight_norm,
  data = data_ari,
  nest = TRUE
)


# Table 1: Descriptive statistics
table_1 <- tbl_svysummary(
  design,
  include = c(
    # Individual symptoms
    cough_re, fever_re, rapid_breath_re,
    
    # Composite outcomes
    ari_strict, ari_sensitive, ari_symptoms,
    
    # Exposure
    fuel_category,
    
    # Child characteristics
    child_age_cat, child_sex,
    
    # Household characteristics
    wealth_quintile, residence, zone,
    
    # Parental education
    father_education, mother_education,
    
    # Nutritional status
    wasting
  ),
  statistic = list(
    all_continuous() ~ "{mean} ({sd})",
    all_categorical() ~ "{n} ({p}%)"
  ),
  missing = "ifany",
  digits = list(all_continuous() ~ 2, all_categorical() ~ c(0, 1)),
  label = list(
    cough_re ~ "Cough (last 2 weeks)",
    fever_re ~ "Fever (last 2 weeks)",
    rapid_breath_re ~ "Rapid/difficult breathing",
    ari_strict ~ "ARI - strict definition (cough + rapid breathing + fever)",
    ari_sensitive ~ "ARI - sensitive definition (cough + [rapid breathing OR fever])",
    ari_symptoms ~ "Non-febrile respiratory symptoms (cough + rapid breathing)",
    fuel_category ~ "Cooking fuel type",
    child_age_cat ~ "Child age",
    child_sex ~ "Child sex",
    wealth_quintile ~ "Wealth quintile",
    residence ~ "Residence type",
    zone ~ "Geopolitical zone",
    father_education ~ "Father's education",
    mother_education ~ "Mother's education",
    wasting ~ "Nutritional status (wasting)ᵃ"
  )
) %>%
  modify_header(label = "**Characteristic**") %>%
  modify_spanning_header(all_stat_cols() ~ "**Overall Sample (N = {N})**") %>%
  bold_labels() %>%
  add_n() %>%
  modify_footnote(~ " *Anthropometry measured for subsample (33% of children); percentages calculated among measured children only")
  

# Display
table_1

# Export to Word
table_1 %>%
  as_flex_table() %>%
  save_as_docx(path = "outputs/tables/table1_descriptive.docx")

# or

table_1 %>%
  gtsummary::as_flex_table() %>%          # ← qualify it
  flextable::save_as_docx(path = "outputs/tables/table1_descriptive.docx")

cat("\n=== Table 1 created: outputs/tables/table1_descriptive.docx ===\n")