#' Data Loading Functions
#'
#' Functions for loading and preparing brain resection data.
#'
#' @name data_loading
NULL

#' Load and Prepare Data
#'
#' Loads data from an Excel file and performs initial preparation including
#' factor conversions and feature discovery.
#'
#' @param file_path Path to the Excel file
#' @return A list containing:
#'   \itemize{
#'     \item data: The prepared data frame
#'     \item metadata: A list with discovered metadata
#'   }
#' @export
#' @examples
#' \dontrun{
#' result <- load_and_prepare_data("path/to/database_final.xlsx")
#' data <- result$data
#' metadata <- result$metadata
#' }
load_and_prepare_data <- function(file_path) {

  message("\n=== Loading Data ===")

  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  data <- readxl::read_excel(file_path)
  message("Loaded ", nrow(data), " rows x ", ncol(data), " columns")

  # Factor conversions for Pathology
  data$Pathology <- factor(data$Pathology)
  if ("FCD2+" %in% levels(data$Pathology)) {
    levels(data$Pathology)[levels(data$Pathology) == "FCD2+"] <- "FCD2plus"
  }

  # Convert categorical variables to factors
  categorical_vars <- c("Sex", "Temporal", "MRI", "Outcome")
  for (var in categorical_vars) {
    if (var %in% names(data)) {
      data[[var]] <- factor(data[[var]])
    }
  }

  # Discover connectivity features
  all_cols <- names(data)
  connectivity_pattern <- "^(intra_|out_).*__\\w+$"
  connectivity_features <- grep(connectivity_pattern, all_cols, value = TRUE)

  frequencies <- unique(gsub(".*__(\\w+)$", "\\1", connectivity_features))
  measure_types <- unique(gsub("__(\\w+)$", "", connectivity_features))
  clinical_vars <- setdiff(all_cols, connectivity_features)

  message("Found ", length(connectivity_features), " connectivity features")
  message("Frequency bands: ", paste(frequencies, collapse = ", "))

  # Pathology distribution
  message("\nPathology distribution:")
  print(table(data$Pathology))

  # Create metadata
  metadata <- list(
    n_patients = if ("patient" %in% names(data)) length(unique(data$patient)) else NA,
    n_samples = nrow(data),
    pathologies = levels(data$Pathology),
    n_pathologies = length(levels(data$Pathology)),
    frequencies = frequencies,
    connectivity_features = connectivity_features,
    measure_types = measure_types,
    clinical_vars = clinical_vars
  )

  return(list(data = data, metadata = metadata))
}

#' Create Long Format Data
#'
#' Converts wide-format connectivity data to long format for analysis.
#'
#' @param data The prepared data frame from load_and_prepare_data
#' @param metadata The metadata list from load_and_prepare_data
#' @return A data frame in long format
#' @export
create_long_format <- function(data, metadata) {

  message("\n=== Creating Long Format ===")

  connectivity_cols <- metadata$connectivity_features
  id_vars <- metadata$clinical_vars

  long_data <- data %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(connectivity_cols),
      names_to = "variable",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      measure_type_clean = stringr::str_replace(variable, "__[^_]+$", ""),
      frequency = stringr::str_extract(variable, "[^_]+$")
    ) %>%
    dplyr::select(-variable) %>%
    dplyr::select(patient, Pathology, measure_type_clean, frequency, value, dplyr::everything())

  # Order frequency bands
  freq_order <- c("broadband", "delta", "theta", "alpha", "beta", "gammalow")
  available_freqs <- intersect(freq_order, unique(long_data$frequency))
  long_data$frequency <- factor(long_data$frequency, levels = available_freqs)

  message("Long format: ", nrow(long_data), " rows")

  return(long_data)
}

#' Create Long Format with Conditions
#'
#' Creates long format data that also extracts spike/silent condition.
#'
#' @param data The prepared data frame
#' @param metadata The metadata list
#' @return A data frame in long format with condition column
#' @export
create_long_format_with_conditions <- function(data, metadata) {

  connectivity_cols <- metadata$connectivity_features

  df_long <- data %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(connectivity_cols),
      names_to = "variable",
      values_to = "value"
    ) %>%
    dplyr::mutate(
      condition = ifelse(stringr::str_detect(variable, "_silent__"), "silent", "spike"),
      frequency = stringr::str_extract(variable, "[^_]+$"),
      measure_type = variable %>%
        stringr::str_replace("__[^_]+$", "") %>%
        stringr::str_replace("_silent$", "")
    ) %>%
    dplyr::select(-variable) %>%
    dplyr::select(patient, Pathology, measure_type, condition, frequency, value, dplyr::everything())

  # Filter and order
  df_long <- df_long %>%
    dplyr::filter(frequency != "broadband") %>%
    dplyr::mutate(
      frequency = factor(frequency, levels = c("delta", "theta", "alpha", "beta", "gammalow")),
      condition = factor(condition),
      Pathology = factor(Pathology)
    )

  return(df_long)
}
