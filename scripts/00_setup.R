# ============================================================================
# 00_setup.R - Setup and Configuration
# ============================================================================
# This script loads the package functions and sets up the analysis environment.
#
# Usage:
#   source("scripts/00_setup.R")
# ============================================================================

message("=== Brain Resection Analysis Setup ===\n")

# --- Load Package Functions ---
# Source all R functions from the R/ directory
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
for (f in r_files) {
  source(f)
}
message("Loaded ", length(r_files), " R source files")

# --- Install and Load Packages ---
message("\nChecking required packages...")
install_missing_packages()
load_required_packages()

# --- Set Random Seed ---
set.seed(DEFAULT_RANDOM_SEED)

# --- Create Output Directory ---
OUTPUT_PATH <- create_output_dir("./results/")

# --- Configuration ---
message("\n=== Analysis Configuration ===")
message("  Significance level: ", DEFAULT_SIGNIFICANCE_LEVEL)
message("  CV method: ", DEFAULT_CV_METHOD)
message("  Random seed: ", DEFAULT_RANDOM_SEED)
message("  Output path: ", OUTPUT_PATH)

message("\n=== Setup Complete ===\n")
