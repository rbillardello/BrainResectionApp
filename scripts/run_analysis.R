# ============================================================================
# run_analysis.R - Master Script for Complete Analysis
# ============================================================================
# This is the main entry point for running the complete brain resection
# connectivity analysis pipeline.
#
# Prerequisites:
#   - Place your data file (database_final.xlsx) in the data-raw/ directory
#
# Usage:
#   From the project root directory:
#   source("scripts/run_analysis.R")
#
#   Or from command line:
#   Rscript scripts/run_analysis.R
# ============================================================================

message("\n")
message("============================================================")
message("  BRAIN RESECTION CONNECTIVITY ANALYSIS PIPELINE")
message("============================================================")
message("\n")

# Set working directory to project root if running from command line
if (!file.exists("scripts/00_setup.R")) {
  stop("Please run this script from the project root directory.")
}

# Record start time
start_time <- Sys.time()

# --- Step 1: Setup ---
message("STEP 1/5: Setting up environment...")
source("scripts/00_setup.R")

# --- Step 2: Load Data ---
message("STEP 2/5: Loading and preparing data...")
source("scripts/01_load_data.R")

# --- Step 3: Statistical Analysis ---
message("STEP 3/5: Running statistical analyses...")
source("scripts/02_statistical_analysis.R")

# --- Step 4: Classification ---
message("STEP 4/5: Running classification analyses...")
source("scripts/03_classification.R")

# --- Step 5: Visualization ---
message("STEP 5/5: Generating figures...")
source("scripts/04_visualization.R")

# --- Export Results ---
message("Exporting final results...")
source("scripts/05_export_results.R")

# --- Summary ---
end_time <- Sys.time()
duration <- difftime(end_time, start_time, units = "mins")

message("\n")
message("============================================================")
message("  ANALYSIS COMPLETE")
message("============================================================")
message("\n")
message("Duration: ", round(as.numeric(duration), 1), " minutes")
message("Results saved in: ", OUTPUT_PATH)
message("\n")
message("Output files:")
message("  - Figures: Figure2-5_*.png/pdf")
message("  - Data: Complete_Analysis_Results.xlsx")
message("  - RDS files: *.rds (intermediate results)")
message("\n")
