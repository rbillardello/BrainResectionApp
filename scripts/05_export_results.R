# ============================================================================
# 05_export_results.R - Export Final Results
# ============================================================================
# This script exports all analysis results to Excel format.
#
# Prerequisites:
#   - Run 00_setup.R through 04_visualization.R first
#
# Outputs:
#   - Complete_Analysis_Results.xlsx with multiple sheets
#
# Usage:
#   source("scripts/05_export_results.R")
# ============================================================================

message("=== Exporting Results ===\n")

# --- Load Results ---
message("Loading saved results...")

if (!exists("pairwise_results_ci")) {
  pairwise_results_ci <- readRDS(file.path(OUTPUT_PATH, "pairwise_results_ci.rds"))
}
if (!exists("summary_rank_df")) {
  summary_rank_df <- readRDS(file.path(OUTPUT_PATH, "rank_ancova_summary.rds"))
}
if (!exists("fisher_test_results")) {
  fisher_test_results <- readRDS(file.path(OUTPUT_PATH, "fisher_test_results.rds"))
}
if (!exists("DATA_METADATA")) {
  DATA_METADATA <- readRDS(file.path(OUTPUT_PATH, "metadata.rds"))
}

# --- Prepare Sheets ---

# Sheet 1: Metadata
metadata_df <- create_analysis_metadata(
  n_patients = DATA_METADATA$n_patients,
  pathologies = DATA_METADATA$pathologies,
  features = c("intra_out_ratio__theta", "intra_out_ratio_silent__beta"),
  cv_method = "Leave-One-Patient-Out (LOPO)"
)

# Sheet 2: Formatted Results
results_formatted <- format_results_for_publication(pairwise_results_ci)

# Sheet 3: Raw Results
results_raw <- pairwise_results_ci

# Sheet 4: Rank ANCOVA Summary
ancova_export <- summary_rank_df %>%
  dplyr::select(Frequency, Condition, N, Pathology_F, Pathology_p, Pathology_sig,
                Age_p, Duration_p, Sex_p, Temporal_p, Sz_type_p, Sz_frequency_p) %>%
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~round(., 4)))

# Sheet 5: Fisher Test Results
fisher_export <- if (!is.null(fisher_test_results$summary)) {
  fisher_test_results$summary
} else {
  data.frame(Note = "No valid Fisher test results")
}

# --- Create Excel ---
excel_list <- list(
  "Metadata" = metadata_df,
  "Pairwise_Results_Formatted" = results_formatted,
  "Pairwise_Results_Raw" = results_raw,
  "Rank_ANCOVA_Summary" = ancova_export,
  "Fisher_Tests" = fisher_export
)

output_file <- file.path(OUTPUT_PATH, "Complete_Analysis_Results.xlsx")
export_results_to_excel(excel_list, output_file)

# --- Summary ---
message("\n=== Export Summary ===")
message("Excel file saved: ", output_file)
message("Sheets included:")
for (sheet_name in names(excel_list)) {
  message("  - ", sheet_name, " (", nrow(excel_list[[sheet_name]]), " rows)")
}

message("\n=== Export Complete ===\n")
