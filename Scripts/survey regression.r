# ==============================================================================
# 05_survey_regression.R
# Purpose: Survey-weighted regression models (Tables 2 & 3)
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

# ===== TABLE 2: UNADJUSTED ASSOCIATIONS =====

table_2 <- tbl_uvregression(
  design,
  method = svyglm,
  y = ari_strict,
  include = c(child_age_cat, fuel_category, child_sex, wealth_quintile, 
              residence, zone, father_education, mother_education),
  method.args = list(family = quasibinomial()),
  exponentiate = TRUE,
  label = list(
    fuel_category ~ "Cooking fuel type",
    child_age_cat ~ "Child's age (in months)",
    child_sex ~ "Child sex",
    wealth_quintile ~ "Wealth quintile",
    residence ~ "Residence type",
    zone ~ "Geopolitical zone",
    father_education ~ "Father's education level",
    mother_education ~ "Mother's education"
  )
) %>%
  add_global_p(keep = TRUE) %>%
  bold_p() %>%
  bold_labels() 

# Display and export
table_2
table2 %>%
  as_flex_table() %>%
  save_as_docx(path = "outputs/tables/table2_unadjusted.docx")

# unadjusted for respiratory symptoms

table_3 <- tbl_uvregression(
  design,
  method = svyglm,
  y = ari_sensitive,
  include = c(child_age_cat, fuel_category, child_sex, wealth_quintile, 
              residence, zone, father_education, mother_education),
  method.args = list(family = quasibinomial()),
  exponentiate = TRUE,
  label = list(
    fuel_category ~ "Cooking fuel type",
    child_age_cat ~ "Child's age (in months)",
    child_sex ~ "Child sex",
    wealth_quintile ~ "Wealth quintile",
    residence ~ "Residence type",
    zone ~ "Geopolitical zone",
    father_education ~ "Father's education level",
    mother_education ~ "Mother's education"
  )
) %>%
  add_global_p(keep = TRUE) %>%
  bold_p() %>%
  bold_labels() 


table_7 <- tbl_merge(
  tbls = list(table_2, table_3),
  tab_spanner = c("**ARI (Strict)**", "**ARI (Sensitive)**")
) %>%
  modify_caption("**Table 3: unadjusted associations with ARI (survey-weighted)**")

table_7
table_7 %>%
  as_flex_table() %>%
  save_as_docx(path = "outputs/tables/table3_adjusted.docx")


# ===== TABLE 3: ADJUSTED ASSOCIATIONS =====

# Model for ARI strict
model_ari_strict <- svyglm(
  ari_strict ~ fuel_category + child_age_cat + child_sex + 
    wealth_quintile + residence + zone + mother_education,
  design = design,
  family = quasibinomial()
)

# Model for ARI sensitive
model_ari_sensitive <- svyglm(
  ari_sensitive ~ fuel_category + child_age_cat + child_sex + 
    wealth_quintile + residence + zone + mother_education,
  design = design,
  family = quasibinomial()
)

# Create combined table
table5_strict <- tbl_regression(
  model_ari_strict,
  exponentiate = TRUE,
  label = list(
    fuel_category ~ "Cooking fuel type",
    child_age_cat ~ "Child's Age (in months)",
    child_sex ~ "Child sex",
    wealth_quintile ~ "Wealth quintile",
    residence ~ "Residence type",
    zone ~ "Geopolitical zone",
    mother_education ~ "Mother's education"
  )
) %>%
  add_global_p(keep = TRUE) %>%
  bold_p() %>%
  bold_labels()

table6_sensitive <- tbl_regression(
  model_ari_sensitive,
  exponentiate = TRUE,
  label = list(
    fuel_category ~ "Cooking fuel type",
    child_age_cat ~ "Child's Age (in months)",
    child_sex ~ "Child sex",
    wealth_quintile ~ "Wealth quintile",
    residence ~ "Residence type",
    zone ~ "Geopolitical zone",
    mother_education ~ "Mother's education"
  )
) %>%
  add_global_p(keep = TRUE) %>%
  bold_p() %>%
  bold_labels()

# Merge tables
table_8 <- tbl_merge(
  tbls = list(table5_strict, table6_sensitive),
  tab_spanner = c("**ARI (Strict)**", "**ARI (Sensitive)**")
) %>%
  modify_caption("**Table 3: Adjusted associations with ARI (survey-weighted)**")

# Display and export
table_8
table_8 %>%
  as_flex_table() %>%
  save_as_docx(path = "outputs/tables/table3_adjusted.docx")

# Save models
saveRDS(model_ari_strict, "outputs/models/model_ari_strict.rds")
saveRDS(model_ari_sensitive, "outputs/models/model_ari_sensitive.rds")

cat("\n=== Regression tables created ===\n")
cat("Table 2: outputs/tables/table2_unadjusted.docx\n")
cat("Table 3: outputs/tables/table3_adjusted.docx\n")