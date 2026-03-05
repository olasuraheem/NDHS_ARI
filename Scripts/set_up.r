# ==============================================================================
# 01_setup.R
# Project: ARI and Cooking Fuel - Nigeria DHS 2024
# Purpose: Load packages and create project structure
# ==============================================================================

# Install pacman if needed
if (!require("pacman")) install.packages("pacman")

# Load all required packages
pacman::p_load(
  # Data manipulation
  haven, tidyverse, janitor,
  
  # Survey analysis
  survey, srvyr,
  
  # Tables and output
  gtsummary, flextable, broom, broom.mixed,
  
  # Mixed models (MAIHDA)
  lme4, performance,
  
  # Visualization
  ggplot2, scales, patchwork
)

# Set working directory
setwd("~/Documents/Working directory/DHS/ARI/NDHS_ARI")

# Create output directories
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

# Set options
options(scipen = 999)  # Disable scientific notation
options(survey.lonely.psu = "adjust")  # Handle single PSU strata

cat("========================================\n")
cat("Setup complete!\n")
cat("Working directory:", getwd(), "\n")
cat("Packages loaded successfully\n")
cat("========================================\n")