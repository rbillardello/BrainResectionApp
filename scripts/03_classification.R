# ============================================================================
# 03_classification.R - Classification Analysis
# ============================================================================
# This script performs LOPO cross-validation for pathology classification.
#
# Prerequisites:
#   - Run 00_setup.R, 01_load_data.R, and 02_statistical_analysis.R first
#
# Outputs:
#   - Pairwise classification results with CI
#   - ROC curves and AUC values
#   - Fisher's exact test results
#
# Usage:
#   source("scripts/03_classification.R")
# ============================================================================

message("=== Classification Analysis ===\n")

# --- Selected Features ---
# Based on Rank ANCOVA results
SELECTED_FEATURES <- c("intra_out_ratio__theta", "intra_out_ratio_silent__beta")

# Verify features exist
if (!all(SELECTED_FEATURES %in% names(database_final))) {
  stop("Selected features not found in data. Available features:\n",
       paste(head(ALL_CONNECTIVITY_FEATURES, 20), collapse = "\n"))
}

message("Selected features:")
message("  1. ", SELECTED_FEATURES[1])
message("  2. ", SELECTED_FEATURES[2])

# ============================================================================
# 1. Pairwise Classification with Bootstrap CI
# ============================================================================

message("\n--- Pairwise LOPO Classification (with Bootstrap CI) ---")
message("This may take several minutes due to bootstrap iterations...\n")

pairwise_results_ci <- run_all_pairwise_with_ci(
  data = database_final,
  features = SELECTED_FEATURES,
  n_boot = 2000
)

message("\nTop 5 Pairs by Accuracy:")
print(pairwise_results_ci %>%
        head(5) %>%
        dplyr::select(Pair, N, Accuracy, Sensitivity, Specificity, AUC))

# ============================================================================
# 2. ROC Analysis
# ============================================================================

message("\n--- ROC Analysis ---\n")

lopo_roc_results <- run_all_lopo_roc(
  data = database_final,
  features = SELECTED_FEATURES
)

# Summary
roc_summary <- data.frame(
  Pair = names(lopo_roc_results),
  AUC = sapply(lopo_roc_results, function(x) round(x$auc, 3))
) %>%
  dplyr::arrange(desc(AUC))

message("\nROC AUC Summary:")
print(roc_summary)

# ============================================================================
# 3. Fisher's Exact Tests
# ============================================================================

message("\n--- Fisher's Exact Tests ---\n")

fisher_test_results <- run_all_fisher_tests(lopo_roc_results)

if (!is.null(fisher_test_results$summary)) {
  message("\nSignificant Fisher Test Results (p < 0.05):")
  sig_results <- fisher_test_results$summary %>%
    dplyr::filter(Significant == TRUE)
  if (nrow(sig_results) > 0) {
    print(sig_results)
  } else {
    message("No significant results at p < 0.05")
  }
}

# ============================================================================
# Save Results
# ============================================================================

message("\n--- Saving Results ---\n")

saveRDS(pairwise_results_ci, file.path(OUTPUT_PATH, "pairwise_results_ci.rds"))
saveRDS(lopo_roc_results, file.path(OUTPUT_PATH, "lopo_roc_results.rds"))
saveRDS(fisher_test_results, file.path(OUTPUT_PATH, "fisher_test_results.rds"))

# Export formatted results
results_formatted <- format_results_for_publication(pairwise_results_ci)
write.csv(results_formatted, file.path(OUTPUT_PATH, "pairwise_results_formatted.csv"), row.names = FALSE)

if (!is.null(fisher_test_results$summary)) {
  write.csv(fisher_test_results$summary, file.path(OUTPUT_PATH, "fisher_summary.csv"), row.names = FALSE)
}

message("\n=== Classification Analysis Complete ===\n")
