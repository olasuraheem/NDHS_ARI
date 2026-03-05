# ==============================================================================
# 06_maihda_analysis.R
# Purpose: MAIHDA models and Table 5
# ==============================================================================

source("scripts/01_setup.R")
data_ari <- readRDS("data/processed/01_analysis_data.rds")

# Check strata structure
strata_sizes <- data_ari %>%
  group_by(intersection_strata) %>%
  summarise(
    n = n(),
    n_ari = sum(ari_strict == "Yes ARI", na.rm = TRUE)
  ) %>%
  arrange(n)

cat("=== STRATA DIAGNOSTIC ===\n")
cat("Observed strata:", nlevels(data_ari$intersection_strata), "\n")
cat("Strata with <30 children:", sum(strata_sizes$n < 30), "\n")
cat("Strata with 0 ARI cases:", sum(strata_sizes$n_ari == 0), "\n\n")

# ===== MODEL 1: NULL =====
maihda_null <- glmer(
  ari_strict ~ 1 + (1 | intersection_strata),
  data = data_ari,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa"),
  nAGQ = 1
)

# ===== MODEL 2: ADJUSTED =====
maihda_adjusted <- glmer(
  ari_strict ~ child_age_cat + child_sex + (1 | intersection_strata),
  data = data_ari,
  family = binomial(link = "logit"),
  control = glmerControl(optimizer = "bobyqa"),
  nAGQ = 1
)

# Extract variance components
var_null <- as.data.frame(VarCorr(maihda_null))$vcov[1]
var_adjusted <- as.data.frame(VarCorr(maihda_adjusted))$vcov[1]
pcv <- ((var_null - var_adjusted) / var_null) * 100

# ICC
icc_null <- icc(maihda_null)$ICC_adjusted
icc_adjusted <- icc(maihda_adjusted)$ICC_adjusted

# R²
r2_null <- performance::r2_nakagawa(maihda_null)
r2_adjusted <- performance::r2_nakagawa(maihda_adjusted)

# Summary
cat("=== MAIHDA RESULTS ===\n")
cat("Between-strata variance (null):", round(var_null, 3), "\n")
cat("Between-strata variance (adjusted):", round(var_adjusted, 3), "\n")
cat("PCV:", round(pcv, 1), "%\n")
cat("ICC (null):", round(icc_null, 3), "\n")
cat("ICC (adjusted):", round(icc_adjusted, 3), "\n\n")

# ===== CREATE TABLE 5 =====
library(sjPlot)

tab_model(
  maihda_null,
  maihda_adjusted,
  show.icc = TRUE,
  show.re.var = TRUE,
  show.r2 = TRUE,
  pred.labels = c(
    "(Intercept)" = "Intercept",
    "child_age_cat12-23 mo" = "12-23 months",
    "child_age_cat24-59 mo" = "24-59 months",
    "child_sexFemale" = "Female"
  ),
  dv.labels = c("Null Model", "Adjusted Model"),
  title = "Table 5: MAIHDA Results - Acute Respiratory Infection in Nigerian Children",
  string.pred = "Predictors",
  string.ci = "CI",
  string.p = "p",
  file = "outputs/tables/table5_maihda.html"
)

# Save models
saveRDS(
  list(
    maihda_null = maihda_null,
    maihda_adjusted = maihda_adjusted,
    var_null = var_null,
    var_adjusted = var_adjusted,
    icc_null = icc_null,
    icc_adjusted = icc_adjusted,
    r2_null = r2_null,
    r2_adjusted = r2_adjusted
  ),
  file = "outputs/models/maihda_models.rds"
)

cat("=== MAIHDA complete ===\n")
cat("Table 5: outputs/tables/table5_maihda.html (open in browser, copy to Word)\n")