# ============================================================================
# 02_statistical_analysis.R - Statistical Analysis
# ============================================================================
# This script performs ART ANOVA, PERMANOVA, and Rank ANCOVA analyses.
#
# Prerequisites:
#   - Run 00_setup.R and 01_load_data.R first
#
# Outputs:
#   - ART ANOVA results
#   - PERMANOVA results
#   - Rank ANCOVA summary
#
# Usage:
#   source("scripts/02_statistical_analysis.R")
# ============================================================================

message("=== Statistical Analysis ===\n")

# ============================================================================
# 1. ART ANOVA - Basic (Pathology x Frequency)
# ============================================================================

message("\n--- ART ANOVA (Pathology x Frequency) ---\n")

art_result <- run_art_anova(database_long, measure_type = "intra_out_ratio")

message("\nART ANOVA Results:")
print(art_result$anova)

# Post-hoc for Pathology
message("\nPost-hoc comparisons for Pathology:")
posthoc_pathology <- run_art_posthoc(art_result$model, "Pathology")
print(posthoc_pathology)

# ============================================================================
# 2. ART ANOVA with Conditions (Pathology x Condition x Frequency)
# ============================================================================

message("\n--- ART ANOVA (Pathology x Condition x Frequency) ---\n")

art_cond_result <- run_art_anova_with_conditions(df_long2, measure_type = "intra_out_ratio")

message("\nART ANOVA with Conditions Results:")
print(art_cond_result$anova)

# Post-hoc for interaction
message("\nPost-hoc for Pathology:condition interaction:")
posthoc_interaction <- run_art_posthoc(art_cond_result$model, "Pathology:condition")
print(posthoc_interaction)

# ============================================================================
# 3. PERMANOVA
# ============================================================================

message("\n--- PERMANOVA ---\n")

permanova_result <- run_permanova(database_long, measure_type = "intra_out_ratio")
message("\nPERMANOVA Results:")
print(permanova_result)

# ============================================================================
# 4. Rank ANCOVA (controlling for clinical covariates)
# ============================================================================

message("\n--- Rank ANCOVA ---\n")

# Prepare data with clinical covariates
ratio_with_cov <- df_long2 %>%
  filter(measure_type == "intra_out_ratio") %>%
  dplyr::select(patient, Pathology, measure_type, condition, frequency, value) %>%
  left_join(
    database_final %>% dplyr::select(patient, Age, Duration, Sex, Temporal, Sz_type, Sz_frequency),
    by = "patient"
  )

# Run Rank ANCOVA for all combinations
summary_rank_df <- run_all_rank_ancova(ratio_with_cov)

message("\n=== Rank ANCOVA Summary ===")
print(summary_rank_df %>%
        dplyr::select(Frequency, Condition, N, Pathology_F, Pathology_p, Pathology_sig))

# Save results
saveRDS(art_result, file.path(OUTPUT_PATH, "art_anova_result.rds"))
saveRDS(art_cond_result, file.path(OUTPUT_PATH, "art_anova_cond_result.rds"))
saveRDS(permanova_result, file.path(OUTPUT_PATH, "permanova_result.rds"))
saveRDS(summary_rank_df, file.path(OUTPUT_PATH, "rank_ancova_summary.rds"))

message("\n=== Statistical Analysis Complete ===\n")
