#' Fisher's Exact Test Functions
#'
#' Functions for performing Fisher's exact tests on classification results.
#'
#' @name fisher_tests
NULL

#' Run Fisher's Exact Test for a Pair
#'
#' Performs Fisher's exact test using ROC-derived optimal threshold.
#'
#' @param roc_result A ROC result object from run_lopo_roc_for_pair
#' @return A list with Fisher test results
#' @export
run_fisher_for_pair <- function(roc_result) {

  predicted_probs <- roc_result$probs
  actual_values <- roc_result$actual
  pair_name <- roc_result$pair
  auc_val <- roc_result$auc

  # Calculate optimal threshold (Youden)
  roc_obj <- roc_result$roc
  coords_best <- pROC::coords(roc_obj, "best", best.method = "youden", ret = "threshold")
  optimal_threshold <- as.numeric(coords_best)

  # Classify based on threshold
  conn_above <- as.integer(predicted_probs > optimal_threshold)

  # Create contingency table
  contingency_table <- table(
    Connectivity = factor(conn_above, levels = c(0, 1), labels = c("Low", "High")),
    Pathology = factor(actual_values, levels = c(0, 1))
  )

  # Check validity
  valid <- nrow(contingency_table) >= 2 && ncol(contingency_table) >= 2

  if (!valid) {
    return(list(pair = pair_name, valid = FALSE))
  }

  # Fisher test
  fisher_result <- tryCatch({
    fisher.test(contingency_table)
  }, error = function(e) NULL)

  if (is.null(fisher_result)) {
    return(list(pair = pair_name, valid = FALSE))
  }

  return(list(
    pair = pair_name,
    valid = TRUE,
    optimal_threshold = optimal_threshold,
    odds_ratio = fisher_result$estimate,
    p_value = fisher_result$p.value,
    ci_lower = fisher_result$conf.int[1],
    ci_upper = fisher_result$conf.int[2],
    auc = auc_val,
    contingency_table = contingency_table
  ))
}

#' Run All Fisher's Exact Tests
#'
#' Performs Fisher's exact tests for all pairs in the ROC results.
#'
#' @param lopo_results A named list of ROC results from run_all_lopo_roc
#' @return A list with individual results and a summary data frame
#' @export
run_all_fisher_tests <- function(lopo_results) {

  message("\n=== Fisher's Exact Tests (LOPO Results) ===\n")

  fisher_results <- list()

  for (pair_name in names(lopo_results)) {
    roc_res <- lopo_results[[pair_name]]

    message("Processing: ", pair_name, " ... ", appendLF = FALSE)

    fisher_res <- run_fisher_for_pair(roc_res)

    if (fisher_res$valid) {
      fisher_results[[pair_name]] <- fisher_res
      message("OR: ", round(fisher_res$odds_ratio, 2),
              " p = ", format.pval(fisher_res$p_value, digits = 3))
    } else {
      message("Invalid contingency table")
    }
  }

  valid_results <- Filter(function(x) x$valid, fisher_results)

  if (length(valid_results) == 0) {
    message("\nNo valid Fisher test results")
    return(list(results = fisher_results, summary = NULL))
  }

  # Create summary dataframe
  summary_df <- do.call(rbind, lapply(valid_results, function(x) {
    data.frame(
      Pair = x$pair,
      AUC = x$auc,
      Optimal_Threshold = round(x$optimal_threshold, 3),
      OddsRatio = round(x$odds_ratio, 2),
      CI_Lower = round(x$ci_lower, 2),
      CI_Upper = round(x$ci_upper, 2),
      PValue = x$p_value,
      Significant = x$p_value < 0.05,
      stringsAsFactors = FALSE
    )
  }))

  summary_df <- summary_df %>% dplyr::arrange(PValue)

  message("\nSignificant: ", sum(summary_df$Significant), "/", nrow(summary_df))

  return(list(results = fisher_results, summary = summary_df))
}
