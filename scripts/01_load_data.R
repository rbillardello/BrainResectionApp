# ============================================================================
# 01_load_data.R - Data Loading and Preparation
# ============================================================================
# This script loads and prepares the brain resection data for analysis.
#
# Prerequisites:
#   - Run 00_setup.R first
#   - Place your data file (database_final.xlsx) in data-raw/
#
# Outputs:
#   - database_final: Wide format data
#   - database_long: Long format data
#   - df_long2: Long format with conditions
#   - DATA_METADATA: Data metadata
#
# Usage:
#   source("scripts/01_load_data.R")
# ============================================================================

message("=== Loading and Preparing Data ===\n")

# --- Configuration ---
# Set your data path here
DATA_PATH <- "data-raw/"
DATA_FILE <- "database_final.xlsx"

file_path <- file.path(DATA_PATH, DATA_FILE)

# Check if file exists
if (!file.exists(file_path)) {
  stop(
    "Data file not found: ", file_path, "\n",
    "Please place your 'database_final.xlsx' file in the data-raw/ directory.\n",
    "If your data is in a different location, update the DATA_PATH variable."
  )
}

# --- Load Data ---
data_list <- load_and_prepare_data(file_path)
database_final <- data_list$data
DATA_METADATA <- data_list$metadata

# --- Store Global Variables ---
PATHOLOGIES <- DATA_METADATA$pathologies
FREQ_BANDS <- DATA_METADATA$frequencies
ALL_CONNECTIVITY_FEATURES <- DATA_METADATA$connectivity_features

# --- Create Long Formats ---
message("\nCreating long format datasets...")

# Basic long format
database_long <- create_long_format(database_final, DATA_METADATA)

# Long format with spike/silent conditions
df_long2 <- create_long_format_with_conditions(database_final, DATA_METADATA)

# --- Save Processed Data ---
message("\nSaving processed data...")
saveRDS(database_long, file.path(OUTPUT_PATH, "database_long.rds"))
saveRDS(df_long2, file.path(OUTPUT_PATH, "df_long2.rds"))
saveRDS(DATA_METADATA, file.path(OUTPUT_PATH, "metadata.rds"))

# --- Summary ---
message("\n=== Data Loading Summary ===")
message("  Patients: ", DATA_METADATA$n_patients)
message("  Samples: ", DATA_METADATA$n_samples)
message("  Pathologies: ", paste(PATHOLOGIES, collapse = ", "))
message("  Frequency bands: ", paste(FREQ_BANDS, collapse = ", "))
message("  Connectivity features: ", length(ALL_CONNECTIVITY_FEATURES))
message("\n=== Data Loading Complete ===\n")
