# BrainResectionApp

This repository contains two components:

1. **MATLAB GUI** - For segmentation of brain resection regions in MRI
2. **R Analysis Pipeline** - For connectivity-based pathology classification

---

## MATLAB Segmentation GUI

A MATLAB Graphical User Interface (GUI) for accurate delineation of the resected brain region within the patient's MRI space. It integrates a validated semi-automated segmentation pipeline based on a hybrid approach combining region growing algorithm on post-operative MRI with the patient-specific pre-operative mask.

Designed to maximize user efficiency and output accuracy, the GUI is focused entirely on segmenting the resection cavity, where parameter selection is simplified and kept to a minimum and where the user is only asked to place an initial seed anywhere in the cavity that he/she desires to accurately delineate.

### Citation

If you use our software for your data analysis, please cite:

> Billardello, R.; Ntolkeras, G.; Chericoni, A.; Madsen, J. R.; Papadelis, C.; Pearl, P. L.; Grant, P. E.; Taffoni, F.; Tamilia, E. Novel User-Friendly Application for MRI Segmentation of Brain Resection Following Epilepsy Surgery. Diagnostics 2022, 12 (4), 1017.

Reference: https://www.mdpi.com/2075-4418/12/4/1017

### Contact

- roberto.billardello@gmail.com
- eleonora.tamilia@childrens.harvard.edu

---

## R Connectivity Analysis Pipeline

A comprehensive R-based analysis pipeline for brain resection connectivity data. Performs statistical analysis and machine learning classification to distinguish pathology types based on functional connectivity measures.

### Features

- **Statistical Analysis**
  - ART ANOVA (Aligned Rank Transform) for non-parametric factorial analysis
  - PERMANOVA for multivariate analysis
  - Rank ANCOVA controlling for clinical covariates

- **Classification**
  - Leave-One-Patient-Out (LOPO) cross-validation
  - Binary classification for all pathology pairs
  - Bootstrap confidence intervals for all metrics
  - ROC curve analysis with AUC

- **Visualization**
  - Publication-ready figures
  - Interaction plots, violin plots, heatmaps
  - ROC curves with confidence intervals
  - Feature space visualization

### Project Structure

```
BrainResectionApp/
├── R/                          # R package functions
│   ├── config.R                # Configuration and setup
│   ├── data_loading.R          # Data loading and preparation
│   ├── statistical_analysis.R  # Statistical tests
│   ├── classification.R        # ML classification
│   ├── fisher_tests.R          # Fisher's exact tests
│   ├── visualization.R         # Plotting functions
│   └── export.R                # Export utilities
├── scripts/                    # Analysis scripts
│   ├── 00_setup.R              # Environment setup
│   ├── 01_load_data.R          # Data loading
│   ├── 02_statistical_analysis.R
│   ├── 03_classification.R
│   ├── 04_visualization.R
│   ├── 05_export_results.R
│   └── run_analysis.R          # Master script
├── data/                       # Processed data (gitignored)
├── data-raw/                   # Raw data (gitignored)
├── tests/                      # Unit tests
│   └── testthat/
├── man/                        # Documentation
├── results/                    # Output (gitignored)
├── DESCRIPTION                 # R package metadata
├── NAMESPACE                   # Package exports
└── README.md
```

### Installation

#### Prerequisites

- R >= 4.0.0
- RStudio (recommended)

#### Setup

1. Clone the repository:
   ```bash
   git clone https://github.com/Lorenzo900/BrainResectionApp.git
   cd BrainResectionApp
   ```

2. Install required packages:
   ```r
   source("R/config.R")
   install_missing_packages()
   ```

3. Place your data file in `data-raw/`:
   - File name: `database_final.xlsx`
   - See `data-raw/README.md` for data format requirements

### Running the Analysis

#### Option 1: Run Complete Pipeline

```r
# From the project root directory
source("scripts/run_analysis.R")
```

This will execute all analysis steps and generate figures and results.

#### Option 2: Run Step-by-Step

```r
# Step 1: Setup
source("scripts/00_setup.R")

# Step 2: Load data
source("scripts/01_load_data.R")

# Step 3: Statistical analysis
source("scripts/02_statistical_analysis.R")

# Step 4: Classification
source("scripts/03_classification.R")

# Step 5: Generate figures
source("scripts/04_visualization.R")

# Step 6: Export results
source("scripts/05_export_results.R")
```

#### Option 3: Use Individual Functions

```r
# Load all functions
source("R/config.R")
source("R/data_loading.R")
source("R/statistical_analysis.R")
source("R/classification.R")
source("R/visualization.R")
source("R/export.R")

# Use individual functions
data_list <- load_and_prepare_data("data-raw/database_final.xlsx")
art_result <- run_art_anova(database_long, measure_type = "intra_out_ratio")
```

### Outputs

After running the analysis, results are saved in the `results/` directory:

- **Figures** (PNG and PDF):
  - `Figure2_ART_ANOVA.*` - Interaction and boxplots
  - `Figure3_ANCOVA.*` - Feature selection results
  - `Figure4_Classification.*` - ROC curves and metrics
  - `Figure5_FeatureSpace.*` - Feature distribution
  - `Supplementary_Correlations.*` - Correlation plots

- **Data Files**:
  - `Complete_Analysis_Results.xlsx` - All results in Excel format
  - `*.rds` - R data objects for intermediate results
  - `*.csv` - CSV exports

### Running Tests

```r
# Run all tests
testthat::test_dir("tests/testthat")

# Or use the test script
source("tests/testthat.R")
```

### Required Packages

The analysis requires these R packages:
- Data handling: `readxl`, `dplyr`, `tidyr`, `stringr`
- Statistics: `ARTool`, `car`, `vegan`, `emmeans`, `lmPerm`
- Machine learning: `caret`, `pROC`, `boot`, `ROCit`
- Visualization: `ggplot2`, `ggpubr`, `patchwork`, `scales`
- Export: `writexl`

### Customization

#### Changing Selected Features

Edit the `SELECTED_FEATURES` variable in `scripts/03_classification.R`:

```r
SELECTED_FEATURES <- c("your_feature_1", "your_feature_2")
```

#### Changing Analysis Parameters

Edit the configuration in `R/config.R`:

```r
DEFAULT_SIGNIFICANCE_LEVEL <- 0.05
DEFAULT_RANDOM_SEED <- 123
```

### License

MIT License - see [LICENSE](LICENSE) for details.

---

## Contributing

Contributions are welcome! Please feel free to submit issues or pull requests.

## Support

For questions about:
- **MATLAB GUI**: Contact roberto.billardello@gmail.com or eleonora.tamilia@childrens.harvard.edu
- **R Analysis Pipeline**: Open an issue on GitHub
