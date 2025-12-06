#' Export Functions
#'
#' Functions for exporting analysis results to various formats.
#'
#' @name export
NULL

#' Format Results for Publication
#'
#' Formats pairwise classification results with confidence intervals.
#'
#' @param pairwise_results Data frame from run_all_pairwise_with_ci
#' @return A data frame with formatted results
#' @export
format_results_for_publication <- function(pairwise_results) {

  pairwise_results %>%
    dplyr::mutate(
      Accuracy_fmt = sprintf("%.1f%% [%.1f-%.1f]",
                             Accuracy * 100, Accuracy_CI_Lower * 100, Accuracy_CI_Upper * 100),
      Sensitivity_fmt = sprintf("%.1f%% [%.1f-%.1f]",
                                Sensitivity * 100, Sensitivity_CI_Lower * 100, Sensitivity_CI_Upper * 100),
      Specificity_fmt = sprintf("%.1f%% [%.1f-%.1f]",
                                Specificity * 100, Specificity_CI_Lower * 100, Specificity_CI_Upper * 100),
      PPV_fmt = sprintf("%.1f%% [%.1f-%.1f]",
                        PPV * 100, PPV_CI_Lower * 100, PPV_CI_Upper * 100),
      NPV_fmt = sprintf("%.1f%% [%.1f-%.1f]",
                        NPV * 100, NPV_CI_Lower * 100, NPV_CI_Upper * 100),
      F1_fmt = sprintf("%.2f [%.2f-%.2f]",
                       F1, F1_CI_Lower, F1_CI_Upper),
      AUC_fmt = sprintf("%.2f [%.2f-%.2f]",
                        AUC, AUC_CI_Lower, AUC_CI_Upper)
    ) %>%
    dplyr::select(Pair, N, N_class1, N_class2,
                  Accuracy_fmt, Sensitivity_fmt, Specificity_fmt,
                  PPV_fmt, NPV_fmt, F1_fmt, AUC_fmt)
}

#' Export Results to Excel
#'
#' Exports all analysis results to an Excel file with multiple sheets.
#'
#' @param results_list A named list of data frames to export
#' @param output_path Path for the output Excel file
#' @return The output path (invisibly)
#' @export
export_results_to_excel <- function(results_list, output_path) {

  writexl::write_xlsx(results_list, output_path)
  message("Results exported to: ", output_path)
  invisible(output_path)
}

#' Create Analysis Metadata
#'
#' Creates a metadata data frame documenting the analysis.
#'
#' @param n_patients Number of patients
#' @param pathologies Vector of pathology names
#' @param features Vector of feature names used
#' @param cv_method Cross-validation method
#' @return A data frame with analysis metadata
#' @export
create_analysis_metadata <- function(n_patients, pathologies, features, cv_method = "LOPO") {

  data.frame(
    Parameter = c("N_Patients", "Pathologies", "Features_Selected", "CV_Method", "Analysis_Date"),
    Value = c(
      as.character(n_patients),
      paste(pathologies, collapse = ", "),
      paste(features, collapse = ", "),
      cv_method,
      as.character(Sys.Date())
    ),
    stringsAsFactors = FALSE
  )
}

#' Save Figure
#'
#' Saves a ggplot figure in multiple formats.
#'
#' @param plot A ggplot object
#' @param filename Base filename (without extension)
#' @param width Figure width in inches
#' @param height Figure height in inches
#' @param dpi Resolution for PNG output
#' @param formats Character vector of formats to save
#' @return The filenames (invisibly)
#' @export
save_figure <- function(plot, filename, width = 10, height = 8, dpi = 300,
                        formats = c("png", "pdf")) {

  filenames <- c()

  for (fmt in formats) {
    output_file <- paste0(filename, ".", fmt)
    ggplot2::ggsave(output_file, plot, width = width, height = height, dpi = dpi)
    message("Saved: ", output_file)
    filenames <- c(filenames, output_file)
  }

  invisible(filenames)
}
