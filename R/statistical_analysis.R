#' Statistical Analysis Functions
#'
#' Functions for performing statistical analyses on brain resection data.
#'
#' @name statistical_analysis
NULL

#' Run ART ANOVA Analysis
#'
#' Performs Aligned Rank Transform ANOVA for non-parametric factorial analysis.
#'
#' @param data Data frame in long format with value, Pathology, frequency, and patient columns
#' @param measure_type The measure type to filter for (default: "intra_out_ratio")
#' @return A list containing the ART model and ANOVA results
#' @export
run_art_anova <- function(data, measure_type = "intra_out_ratio") {

  ratio_data <- data %>%
    dplyr::filter(measure_type_clean == measure_type) %>%
    dplyr::mutate(
      Pathology = factor(Pathology),
      frequency = factor(frequency),
      patient = factor(patient)
    ) %>%
    tidyr::drop_na(value)

  # ART with error term for repeated measures
  model_art <- ARTool::art(value ~ Pathology * frequency + Error(patient), data = ratio_data)

  anova_results <- anova(model_art)

  return(list(
    model = model_art,
    anova = anova_results,
    data = ratio_data
  ))
}

#' Run ART ANOVA with Conditions
#'
#' Performs ART ANOVA with Pathology, condition, and frequency factors.
#'
#' @param data Data frame with value, Pathology, condition, and frequency columns
#' @param measure_type The measure type to filter for
#' @return A list containing the ART model and ANOVA results
#' @export
run_art_anova_with_conditions <- function(data, measure_type = "intra_out_ratio") {

  ratio_data <- data %>%
    dplyr::filter(measure_type == !!measure_type) %>%
    tidyr::drop_na(value)

  model_art <- ARTool::art(value ~ Pathology * condition * frequency, data = ratio_data)
  anova_results <- anova(model_art)

  return(list(
    model = model_art,
    anova = anova_results,
    data = ratio_data
  ))
}

#' Run ART Post-hoc Contrasts
#'
#' Performs post-hoc pairwise comparisons for ART models.
#'
#' @param model_art An ART model object
#' @param term The term to perform contrasts on
#' @param adjust P-value adjustment method (default: "bonferroni")
#' @return Contrast results
#' @export
run_art_posthoc <- function(model_art, term, adjust = "bonferroni") {
  ARTool::art.con(model_art, term, adjust = adjust)
}

#' Run PERMANOVA Analysis
#'
#' Performs PERMANOVA for multivariate analysis across frequencies.
#'
#' @param data_long Long format data frame
#' @param measure_type The measure type to filter for
#' @param n_permutations Number of permutations (default: 9999)
#' @return PERMANOVA results from adonis2
#' @export
run_permanova <- function(data_long, measure_type = "intra_out_ratio", n_permutations = 9999) {

  ratio_wide <- data_long %>%
    dplyr::filter(measure_type_clean == measure_type) %>%
    dplyr::select(patient, Pathology, frequency, value) %>%
    tidyr::pivot_wider(names_from = frequency, values_from = value) %>%
    tidyr::drop_na()

  # Extract response matrix and factor
  response_matrix <- ratio_wide %>%
    dplyr::select(-patient, -Pathology) %>%
    as.matrix()

  pathology_factor <- ratio_wide$Pathology

  # PERMANOVA
  result <- vegan::adonis2(
    response_matrix ~ pathology_factor,
    method = "euclidean",
    permutations = n_permutations
  )

  return(result)
}

#' Run Rank ANCOVA
#'
#' Performs rank-based ANCOVA controlling for clinical covariates.
#'
#' @param data Data frame with clinical and connectivity data
#' @param freq Frequency band to analyze
#' @param cond Condition (spike or silent)
#' @return A list with ANOVA table and sample size
#' @export
run_rank_ancova <- function(data, freq, cond) {

  subset_data <- data %>%
    dplyr::filter(frequency == freq, condition == cond) %>%
    tidyr::drop_na(Age, Duration, Sex, Temporal, Sz_type, Sz_frequency) %>%
    dplyr::mutate(
      rank_value = rank(value),
      rank_Age = rank(Age),
      rank_Duration = rank(Duration)
    )

  if (nrow(subset_data) < 10) {
    warning("Insufficient data for ", freq, " - ", cond)
    return(NULL)
  }

  model <- aov(
    rank_value ~ Pathology + rank_Age + rank_Duration + Sex + Temporal + Sz_type + Sz_frequency,
    data = subset_data
  )

  type3 <- car::Anova(model, type = "III")

  return(list(
    combination = paste(freq, cond, sep = "_"),
    n = nrow(subset_data),
    anova_table = type3,
    data = subset_data
  ))
}

#' Run All Rank ANCOVA Analyses
#'
#' Runs rank ANCOVA for all frequency/condition combinations.
#'
#' @param data Data frame with clinical and connectivity data
#' @param frequencies Character vector of frequency bands
#' @param conditions Character vector of conditions
#' @return A data frame summarizing all results
#' @export
run_all_rank_ancova <- function(data,
                                 frequencies = c("delta", "theta", "alpha", "beta", "gammalow"),
                                 conditions = c("spike", "silent")) {

  summary_df <- data.frame()

  for (freq in frequencies) {
    for (cond in conditions) {
      message("=== ", toupper(freq), " - ", toupper(cond), " ===")

      result <- tryCatch({
        run_rank_ancova(data, freq, cond)
      }, error = function(e) {
        message("Error: ", e$message)
        return(NULL)
      })

      if (!is.null(result)) {
        tbl <- result$anova_table

        summary_df <- rbind(summary_df, data.frame(
          Frequency = freq,
          Condition = cond,
          N = result$n,
          Pathology_F = round(tbl["Pathology", "F value"], 2),
          Pathology_p = tbl["Pathology", "Pr(>F)"],
          Age_p = tbl["rank_Age", "Pr(>F)"],
          Duration_p = tbl["rank_Duration", "Pr(>F)"],
          Sex_p = tbl["Sex", "Pr(>F)"],
          Temporal_p = tbl["Temporal", "Pr(>F)"],
          Sz_type_p = tbl["Sz_type", "Pr(>F)"],
          Sz_frequency_p = tbl["Sz_frequency", "Pr(>F)"]
        ))
      }
    }
  }

  # Add significance indicators
  summary_df <- summary_df %>%
    dplyr::mutate(
      Pathology_sig = dplyr::case_when(
        Pathology_p < 0.001 ~ "***",
        Pathology_p < 0.01 ~ "**",
        Pathology_p < 0.05 ~ "*",
        Pathology_p < 0.1 ~ ".",
        TRUE ~ ""
      )
    ) %>%
    dplyr::arrange(Condition, Frequency)

  return(summary_df)
}

#' Run Correlation Analysis
#'
#' Performs Spearman correlation between resection size and connectivity.
#'
#' @param data Data frame with Resection Size and connectivity measures
#' @param connectivity_var Name of the connectivity variable
#' @return A list with correlation test results
#' @export
run_correlation_analysis <- function(data, connectivity_var) {

  analysis_data <- data %>%
    dplyr::select(patient, Pathology, `Resection Size`, dplyr::all_of(connectivity_var)) %>%
    tidyr::drop_na()

  cor_test <- cor.test(
    analysis_data$`Resection Size`,
    analysis_data[[connectivity_var]],
    method = "spearman"
  )

  # Correlations by pathology
  cor_by_pathology <- analysis_data %>%
    dplyr::group_by(Pathology) %>%
    dplyr::summarise(
      n = dplyr::n(),
      rho = cor(`Resection Size`, .data[[connectivity_var]], method = "spearman", use = "complete.obs"),
      p_value = tryCatch(
        cor.test(`Resection Size`, .data[[connectivity_var]], method = "spearman")$p.value,
        error = function(e) NA
      ),
      .groups = "drop"
    )

  return(list(
    overall = cor_test,
    by_pathology = cor_by_pathology,
    data = analysis_data
  ))
}
