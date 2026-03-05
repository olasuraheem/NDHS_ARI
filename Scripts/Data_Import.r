# ==============================================================================
# 02_data_import.R
# Purpose: Import DHS data and initial cleaning
# ==============================================================================

source("scripts/01_setup.R")

# Import data
# UPDATE THIS PATH to your actual data file location
data_raw <- read_dta("nigeria_dhs_2024_child_ari_fuel.dta")

# OR if you have original DHS file:
# data_raw <- read_dta("data/raw/NGKR...DTA")

# Initial inspection
cat("\n=== DATA IMPORT SUMMARY ===\n")
cat("Total observations:", nrow(data_raw), "\n")
cat("Total variables:", ncol(data_raw), "\n")

# Check key variables exist
required_vars <- c("v005", "v021", "v023", "v024", "v025", "v106", "v190", 
                   "b3", "b4", "v008", "v161", 
                   "h31", "h31b", "h22", "hw72")

missing_vars <- setdiff(required_vars, names(data_raw))
if (length(missing_vars) > 0) {
  cat("\nWARNING: Missing variables:", paste(missing_vars, collapse = ", "), "\n")
} else {
  cat("\nAll required variables present!\n")
}

# Save imported data
saveRDS(data_raw, "data/processed/00_raw_data.rds")

cat("\n=== Data import complete ===\n")