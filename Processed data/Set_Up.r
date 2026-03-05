# ==============================================================================
# 01_setup.R
# Project: Cooking Fuel and ARI in Nigerian Children (DHS 2024)
# Purpose: Load packages and set working directory
# ==============================================================================

# Set working directory
setwd("~/Documents/Working directory/DHS/ARI/NDHS_ARI")
# Load required packages
if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  # Data import & manipulation
  haven, tidyverse, janitor,
  
  # Survey analysis
  survey, srvyr,
  
  # Tables & model output
  gtsummary, flextable, broom, jtools, sjPlot,
  
  # Mixed models (MAIHDA)
  lme4, performance, broom.mixed,
  
  # Visualization
  ggplot2, patchwork
)

# Create output directories if they don't exist
dir.create("outputs/tables", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs/models", recursive = TRUE, showWarnings = FALSE)

cat("Setup complete!\n")
cat("Working directory:", getwd(), "\n")