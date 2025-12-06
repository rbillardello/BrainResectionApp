#' Configuration Settings
#'
#' Default configuration values for the Brain Resection Analysis pipeline.
#'
#' @name config
#' @export

# Analysis Parameters
DEFAULT_SIGNIFICANCE_LEVEL <- 0.05
DEFAULT_CV_METHOD <- "LOPO"
DEFAULT_RANDOM_SEED <- 123

# Plot Parameters
DEFAULT_PLOT_WIDTH <- 12
DEFAULT_PLOT_HEIGHT <- 8
DEFAULT_PLOT_DPI <- 300

#' Get Required Packages
#'
#' Returns a character vector of all required packages for the analysis.
#'
#' @return Character vector of package names
#' @export
get_required_packages <- function() {
  c(
    "readxl", "dplyr", "tidyr", "stringr", "ggplot2", "ggpubr",
    "caret", "pROC", "nnet", "randomForest", "e1071", "xgboost",
    "writexl", "MASS", "ARTool", "vegan", "car", "boot", "ROCit",
    "patchwork", "emmeans", "lmPerm", "scales"
  )
}

#' Install Missing Packages
#'
#' Checks for and installs any missing required packages.
#'
#' @param packages Character vector of package names to check
#' @return Invisible NULL
#' @export
install_missing_packages <- function(packages = get_required_packages()) {
  new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
  if (length(new_packages)) {
    message("Installing missing packages: ", paste(new_packages, collapse = ", "))
    install.packages(new_packages)
  }
  invisible(NULL)
}

#' Load All Required Packages
#'
#' Loads all required packages for the analysis.
#'
#' @param packages Character vector of package names to load
#' @return Invisible NULL
#' @export
load_required_packages <- function(packages = get_required_packages()) {
  invisible(lapply(packages, function(pkg) {
    suppressPackageStartupMessages(library(pkg, character.only = TRUE, quietly = TRUE))
  }))
}

#' Create Output Directory
#'
#' Creates the output directory if it doesn't exist.
#'
#' @param path Path to the output directory
#' @return The path (invisibly)
#' @export
create_output_dir <- function(path = "./results/") {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
    message("Created output directory: ", path)
  }
  invisible(path)
}
