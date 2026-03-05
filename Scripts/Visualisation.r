# ==============================================================================
# 07_visualizations.R
# Purpose: Create all figures for manuscript
# ==============================================================================

source("scripts/01_setup.R")

# Load data and models
data_ari <- readRDS("data/processed/01_analysis_data.rds")
maihda_results <- readRDS("outputs/models/maihda_models.rds")

# Extract components
maihda_adjusted <- maihda_results$maihda_adjusted

# Calculate strata sizes
strata_sizes <- data_ari %>%
  group_by(intersection_strata) %>%
  summarise(
    n = n(),
    n_ari = sum(ari_strict == "Yes ARI", na.rm = TRUE),
    ari_prev = mean(ari_strict == "Yes ARI", na.rm = TRUE)
  )

# Extract strata effects
strata_effects <- ranef(maihda_adjusted)$intersection_strata %>%
  as.data.frame() %>%
  mutate(
    strata = rownames(.),
    log_or = `(Intercept)`,
    OR = exp(`(Intercept)`)
  ) %>%
  left_join(strata_sizes, by = c("strata" = "intersection_strata")) %>%
  arrange(desc(log_or))

# Get confidence intervals for strata effects
strata_se <- as.data.frame(ranef(maihda_adjusted, condVar = TRUE))
strata_effects <- strata_effects %>%
  left_join(
    strata_se %>% 
      select(grp, condsd) %>%
      rename(strata = grp, se = condsd),
    by = "strata"
  ) %>%
  mutate(
    lower = log_or - 1.96 * se,
    upper = log_or + 1.96 * se,
    OR_lower = exp(lower),
    OR_upper = exp(upper)
  )

# Discriminatory accuracy data
strata_summary <- data_ari %>%
  left_join(
    strata_effects %>% select(strata, log_or),
    by = c("intersection_strata" = "strata")
  ) %>%
  group_by(intersection_strata) %>%
  summarise(
    strata_effect = first(log_or),
    ari_prev = mean(ari_strict == "Yes ARI", na.rm = TRUE),
    n = n()
  ) %>%
  filter(n >= 10, !is.na(strata_effect), !is.na(ari_prev))

# Calculate correlation
cor_test <- cor.test(strata_summary$strata_effect, strata_summary$ari_prev)

cat("=== VISUALIZATION SUMMARY ===\n")
cat("Discriminatory accuracy R²:", round(cor_test$estimate^2, 3), "\n")
cat("P-value:", format.pval(cor_test$p.value), "\n\n")

# ==============================================================================
# FIGURE 1: CATERPILLAR PLOT (All strata with n >= 30)
# ==============================================================================

# Filter to strata with adequate sample size
caterpillar_data <- strata_effects %>%
  filter(n >= 30) %>%
  arrange(OR) %>%
  mutate(
    rank = row_number(),
    strata_clean = str_replace_all(strata, "\\.", " × "),
    risk_category = case_when(
      OR > 1.5 ~ "High risk",
      OR < 0.67 ~ "Low risk",
      TRUE ~ "Average risk"
    ),
    risk_category = factor(risk_category, 
                           levels = c("Low risk", "Average risk", "High risk"))
  )

fig1 <- ggplot(caterpillar_data, aes(x = OR, y = reorder(strata_clean, OR), 
                                     color = risk_category)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", size = 0.8) +
  geom_point(aes(size = n), alpha = 0.7) +
  geom_errorbarh(aes(xmin = OR_lower, xmax = OR_upper), 
                 height = 0, alpha = 0.5, size = 0.5) +
  scale_color_manual(
    values = c("Low risk" = "#1a9850", 
               "Average risk" = "#fee08b", 
               "High risk" = "#d73027"),
    name = "Risk Level"
  ) +
  scale_size_continuous(name = "Sample Size", range = c(2, 5)) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4)) +
  labs(
    title = "Figure 1: Intersectional Strata Effects on ARI Risk",
    subtitle = paste0("Strata with n ≥ 30 children (", nrow(caterpillar_data), 
                      " strata shown)"),
    x = "Odds Ratio (log scale)",
    y = "",
    caption = "Strata = Cooking fuel × Wealth quintile × Residence × Geopolitical zone\nError bars show 95% confidence intervals; reference line at OR = 1"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 7),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

# Save high resolution
ggsave("outputs/figures/figure1_caterpillar_plot.png", 
       fig1, width = 14, height = 18, dpi = 300)

ggsave("outputs/figures/figure1_caterpillar_plot.pdf", 
       fig1, width = 14, height = 18)

cat("Figure 1 saved: outputs/figures/figure1_caterpillar_plot.png\n")

# ==============================================================================
# FIGURE 2: FOREST PLOT - TOP 15 HIGHEST AND LOWEST RISK STRATA
# ==============================================================================

# Select top and bottom 15
forest_data <- bind_rows(
  strata_effects %>% 
    arrange(desc(OR)) %>% 
    head(15) %>% 
    mutate(
      group = "Highest Risk (Top 15)",
      rank = row_number()
    ),
  strata_effects %>% 
    arrange(OR) %>% 
    head(15) %>% 
    mutate(
      group = "Lowest Risk (Bottom 15)",
      rank = row_number()
    )
) %>%
  mutate(
    strata_clean = str_replace_all(strata, "\\.", " × "),
    strata_clean = str_wrap(strata_clean, width = 50)
  )

fig2 <- ggplot(forest_data, aes(x = OR, y = reorder(strata_clean, OR), 
                                color = group)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50", size = 0.8) +
  geom_point(aes(size = n), alpha = 0.8) +
  geom_errorbarh(aes(xmin = OR_lower, xmax = OR_upper), 
                 height = 0, alpha = 0.6, size = 0.6) +
  scale_color_manual(
    values = c("Highest Risk (Top 15)" = "#d73027", 
               "Lowest Risk (Bottom 15)" = "#1a9850"),
    name = ""
  ) +
  scale_size_continuous(name = "Sample Size", range = c(3, 7)) +
  scale_x_log10(breaks = c(0.25, 0.5, 1, 2, 4, 8)) +
  facet_wrap(~group, scales = "free_y", ncol = 1) +
  labs(
    title = "Figure 2: Extreme Risk Intersectional Strata for ARI",
    subtitle = "15 highest and 15 lowest risk combinations",
    x = "Odds Ratio (log scale)",
    y = "",
    caption = "Reference line at OR = 1 (average risk across all strata)\nError bars show 95% confidence intervals"
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 9),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    legend.position = "none",
    strip.background = element_rect(fill = "gray90", color = NA),
    strip.text = element_text(face = "bold", size = 12),
    panel.grid.minor = element_blank()
  )
fig2

# Save
ggsave("outputs/figures/figure2_forest_plot.png", 
       fig2, width = 12, height = 12, dpi = 300)

ggsave("outputs/figures/figure2_forest_plot.pdf", 
       fig2, width = 12, height = 12)

ggsave("outputs/figures/figure2_forest_plot.tiff", 
       fig2, width = 12, height = 12)

cat("Figure 2 saved: outputs/figures/figure2_forest_plot.png\n")

# ==============================================================================
# FIGURE 3: DISCRIMINATORY ACCURACY
# ==============================================================================

fig3 <- ggplot(strata_summary, aes(x = strata_effect, y = ari_prev, size = n)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "darkred", 
              fill = "pink", alpha = 0.3, size = 1.2) +
  annotate("text", 
           x = min(strata_summary$strata_effect) + 0.5,
           y = max(strata_summary$ari_prev) * 0.95,
           label = paste0("R² = ", round(cor_test$estimate^2, 3), 
                          "\np < 0.001"),
           size = 5, hjust = 0, fontface = "bold") +
  labs(
    title = "Figure 3: MAIHDA Discriminatory Accuracy",
    subtitle = "Correlation between strata-specific effects and observed ARI prevalence",
    x = "Strata-specific random effect (log-odds)",
    y = "Observed ARI prevalence",
    size = "Sample Size",
    caption = paste0("Each point represents an intersectional stratum (n ≥ 10)\n",
                     nrow(strata_summary), " strata shown\n",
                     "Strata defined by: Cooking fuel × Wealth quintile × Residence × Geopolitical zone")
  ) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_size_continuous(range = c(2, 8)) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    legend.position = "right",
    panel.grid.minor = element_blank()
  )

# Save
ggsave("outputs/figures/figure3_discriminatory_accuracy.png", 
       fig3, width = 10, height = 7, dpi = 300)

ggsave("outputs/figures/figure3_discriminatory_accuracy.pdf", 
       fig3, width = 10, height = 7)

cat("Figure 3 saved: outputs/figures/figure3_discriminatory_accuracy.png\n")

# ==============================================================================
# BONUS: FIGURE 4 - COMBINED 4-PANEL SUMMARY
# ==============================================================================

library(patchwork)

# Panel A: Discriminatory accuracy (compact version)
pA <- ggplot(strata_summary, aes(x = strata_effect, y = ari_prev, size = n)) +
  geom_point(alpha = 0.6, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "darkred", size = 0.8) +
  annotate("text", x = -Inf, y = Inf, 
           label = paste0("R² = ", round(cor_test$estimate^2, 3)),
           hjust = -0.1, vjust = 1.5, size = 4, fontface = "bold") +
  labs(
    title = "A. Discriminatory Accuracy",
    x = "Strata effect (log-odds)",
    y = "ARI prevalence"
  ) +
  scale_y_continuous(labels = scales::percent) +
  theme_minimal() +
  theme(legend.position = "none", plot.title = element_text(face = "bold"))

# Panel B: Top 10 highest risk
top10_data <- strata_effects %>% 
  arrange(desc(OR)) %>% 
  head(10) %>%
  mutate(strata_clean = str_replace_all(strata, "\\.", "\n"))

pB <- ggplot(top10_data, aes(x = OR, y = reorder(strata_clean, OR))) +
  geom_col(fill = "#d73027", alpha = 0.7) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(
    title = "B. Highest Risk (Top 10)",
    x = "Odds Ratio",
    y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 7),
    plot.title = element_text(face = "bold")
  )

# Panel C: Bottom 10 lowest risk
bottom10_data <- strata_effects %>% 
  arrange(OR) %>% 
  head(10) %>%
  mutate(strata_clean = str_replace_all(strata, "\\.", "\n"))

pC <- ggplot(bottom10_data, aes(x = OR, y = reorder(strata_clean, OR))) +
  geom_col(fill = "#1a9850", alpha = 0.7) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  labs(
    title = "C. Lowest Risk (Bottom 10)",
    x = "Odds Ratio",
    y = ""
  ) +
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 7),
    plot.title = element_text(face = "bold")
  )

# Panel D: Distribution by zone
zone_data <- strata_effects %>%
  separate(strata, into = c("fuel", "wealth", "residence", "zone"), 
           sep = "\\.", remove = FALSE) %>%
  filter(!is.na(zone))

pD <- ggplot(zone_data, aes(x = zone, y = OR, fill = zone)) +
  geom_boxplot(alpha = 0.7) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  scale_fill_brewer(palette = "Set3", guide = "none") +
  scale_y_log10() +
  labs(
    title = "D. Risk Distribution by Zone",
    x = "",
    y = "Odds Ratio (log scale)"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    plot.title = element_text(face = "bold")
  )

# Combine all panels
combined <- (pA | pB) / (pC | pD) +
  plot_annotation(
    title = "Figure 4: MAIHDA Summary - Intersectional Analysis of ARI in Nigerian Children",
    caption = "Strata defined by: Cooking fuel × Wealth quintile × Residence × Geopolitical zone",
    theme = theme(plot.title = element_text(face = "bold", size = 16))
  )

# Save
ggsave("outputs/figures/figure4_combined_summary.png", 
       combined, width = 16, height = 12, dpi = 300)

ggsave("outputs/figures/figure4_combined_summary.pdf", 
       combined, width = 16, height = 12)

ggsave("outputs/figures/figure4_combined_summary.tiff", 
       combined, width = 16, height = 12)

cat("Figure 4 saved: outputs/figures/figure4_combined_summary.png\n")

# ==============================================================================
# EXPORT STRATA TABLE FOR SUPPLEMENT
# ==============================================================================

# Create table of all strata for supplement
strata_table <- strata_effects %>%
  select(strata, OR, OR_lower, OR_upper, n, n_ari, ari_prev) %>%
  arrange(desc(OR)) %>%
  mutate(
    OR = round(OR, 2),
    OR_lower = round(OR_lower, 2),
    OR_upper = round(OR_upper, 2),
    `95% CI` = paste0(OR_lower, " - ", OR_upper),
    `ARI %` = round(ari_prev * 100, 1)
  ) %>%
  select(Strata = strata, OR, `95% CI`, N = n, `ARI cases` = n_ari, `ARI %`)

# Save as CSV
write.csv(strata_table, "outputs/tables/supplementary_all_strata.csv", 
          row.names = FALSE)

# Create formatted Word table for top/bottom 15
extreme_strata <- bind_rows(
  strata_effects %>% 
    arrange(desc(OR)) %>% 
    head(15) %>% 
    mutate(Group = "Highest Risk"),
  strata_effects %>% 
    arrange(OR) %>% 
    head(15) %>% 
    mutate(Group = "Lowest Risk")
) %>%
  select(Group, strata, OR, OR_lower, OR_upper, n, n_ari, ari_prev) %>%
  mutate(
    OR = round(OR, 2),
    `95% CI` = paste0(round(OR_lower, 2), " - ", round(OR_upper, 2)),
    `ARI %` = round(ari_prev * 100, 1)
  ) %>%
  select(Group, Strata = strata, OR, `95% CI`, N = n, 
         `ARI cases` = n_ari, `ARI %`)

library(flextable)

extreme_strata %>%
  flextable() %>%
  merge_v(j = "Group") %>%
  bold(j = "Group") %>%
  color(i = ~ Group == "Highest Risk", j = "OR", color = "#d73027") %>%
  color(i = ~ Group == "Lowest Risk", j = "OR", color = "#1a9850") %>%
  set_caption("Table 4: Extreme Risk Intersectional Strata") %>%
  autofit() %>%
  save_as_docx(path = "outputs/tables/table4_extreme_strata.docx")

cat("\nTable 4 saved: outputs/tables/table4_extreme_strata.docx\n")

# ==============================================================================
# SUMMARY
# ==============================================================================

cat("\n========================================\n")
cat("VISUALIZATION COMPLETE!\n")
cat("========================================\n")
cat("\nFigures created:\n")
cat("1. Figure 1: Caterpillar plot (all strata n≥30)\n")
cat("2. Figure 2: Forest plot (top/bottom 15)\n")
cat("3. Figure 3: Discriminatory accuracy\n")
cat("4. Figure 4: Combined 4-panel summary\n")
cat("\nTables created:\n")
cat("- Table 4: Extreme strata (Word)\n")
cat("- Supplementary: All strata (CSV)\n")
cat("\nAll outputs in: outputs/figures/ and outputs/tables/\n")
cat("========================================\n")