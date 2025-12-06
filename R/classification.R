#' Classification Analysis Functions
#'
#' Functions for binary and multinomial classification using LOPO cross-validation.
#'
#' @name classification
NULL

#' Run Binary LOPO Classification with CI
#'
#' Performs leave-one-patient-out cross-validation for binary classification
#' with bootstrap confidence intervals.
#'
#' @param data Data frame with patient, Pathology, and feature columns
#' @param features Character vector of feature names to use
#' @param path1 First pathology class
#' @param path2 Second pathology class
#' @param n_boot Number of bootstrap iterations (default: 2000)
#' @return A data frame with classification metrics and confidence intervals
#' @export
run_binary_lopo_with_ci <- function(data, features, path1, path2, n_boot = 2000) {

  pair_data <- data %>%
    dplyr::filter(Pathology %in% c(path1, path2)) %>%
    droplevels() %>%
    dplyr::select(patient, Pathology, dplyr::all_of(features)) %>%
    tidyr::drop_na()

  if (nrow(pair_data) < 4 || length(unique(pair_data$patient)) < 2) {
    return(NULL)
  }

  pair_data$BinaryPathology <- factor(pair_data$Pathology, levels = c(path1, path2))
  patients <- unique(pair_data$patient)

  pair_all_predictions <- list()
  pair_all_actual <- list()
  pair_all_probs <- list()

  formula_str <- paste("BinaryPathology ~", paste(features, collapse = " + "))

  # LOPO loop
  for (i in seq_along(patients)) {
    patient_id <- patients[i]

    test_data <- pair_data[pair_data$patient == patient_id, ]
    train_data <- pair_data[pair_data$patient != patient_id, ]

    if (length(unique(train_data$BinaryPathology)) < 2) next

    model <- tryCatch({
      glm(as.formula(formula_str), data = train_data, family = binomial())
    }, error = function(e) NULL)

    if (!is.null(model)) {
      pred_prob <- predict(model, newdata = test_data, type = "response")
      pred_class <- factor(
        ifelse(pred_prob > 0.5, levels(pair_data$BinaryPathology)[2],
               levels(pair_data$BinaryPathology)[1]),
        levels = levels(pair_data$BinaryPathology)
      )

      pair_all_predictions[[i]] <- pred_class
      pair_all_actual[[i]] <- test_data$BinaryPathology
      pair_all_probs[[i]] <- pred_prob
    }
  }

  # Aggregate results
  valid_idx <- which(sapply(pair_all_actual, function(x) !is.null(x)))
  if (length(valid_idx) == 0) return(NULL)

  actual <- factor(unlist(lapply(pair_all_actual[valid_idx], as.character)), levels = c(path1, path2))
  predicted <- factor(unlist(lapply(pair_all_predictions[valid_idx], as.character)), levels = c(path1, path2))
  probs <- unlist(pair_all_probs[valid_idx])

  # Calculate metrics function
  calc_metrics <- function(actual, predicted, indices = NULL) {
    if (!is.null(indices)) {
      actual <- actual[indices]
      predicted <- predicted[indices]
    }

    tp <- sum(predicted == levels(actual)[2] & actual == levels(actual)[2])
    tn <- sum(predicted == levels(actual)[1] & actual == levels(actual)[1])
    fp <- sum(predicted == levels(actual)[2] & actual == levels(actual)[1])
    fn <- sum(predicted == levels(actual)[1] & actual == levels(actual)[2])

    accuracy <- (tp + tn) / (tp + tn + fp + fn)
    sensitivity <- ifelse((tp + fn) > 0, tp / (tp + fn), 0)
    specificity <- ifelse((tn + fp) > 0, tn / (tn + fp), 0)
    ppv <- ifelse((tp + fp) > 0, tp / (tp + fp), 0)
    npv <- ifelse((tn + fn) > 0, tn / (tn + fn), 0)
    f1 <- ifelse((2 * tp + fp + fn) > 0, (2 * tp) / (2 * tp + fp + fn), 0)

    return(c(accuracy = accuracy, sensitivity = sensitivity, specificity = specificity,
             ppv = ppv, npv = npv, f1 = f1))
  }

  # Point estimates
  point_metrics <- calc_metrics(actual, predicted)

  # Bootstrap CI
  boot_func <- function(data, indices) {
    calc_metrics(actual, predicted, indices)
  }

  boot_results <- tryCatch({
    boot::boot(data = seq_along(actual), statistic = boot_func, R = n_boot)
  }, error = function(e) NULL)

  # Calculate CI
  ci_results <- list()
  if (!is.null(boot_results)) {
    for (metric in names(point_metrics)) {
      metric_idx <- which(names(point_metrics) == metric)
      ci <- tryCatch({
        boot::boot.ci(boot_results, type = "perc", index = metric_idx)$percent[4:5]
      }, error = function(e) c(NA, NA))
      ci_results[[metric]] <- ci
    }
  }

  # ROC and AUC
  roc_obj <- tryCatch({
    pROC::roc(as.numeric(actual == levels(actual)[2]), probs, quiet = TRUE)
  }, error = function(e) NULL)

  auc_val <- NA
  auc_ci <- c(NA, NA)
  if (!is.null(roc_obj)) {
    auc_val <- as.numeric(pROC::auc(roc_obj))
    auc_ci_obj <- tryCatch({
      pROC::ci.auc(roc_obj, method = "delong")
    }, error = function(e) c(NA, NA, NA))
    auc_ci <- c(auc_ci_obj[1], auc_ci_obj[3])
  }

  # Final result
  result <- data.frame(
    Pair = paste(path1, "vs", path2),
    N = length(actual),
    N_class1 = sum(actual == path1),
    N_class2 = sum(actual == path2),

    Accuracy = point_metrics["accuracy"],
    Accuracy_CI_Lower = ifelse(!is.null(ci_results$accuracy), ci_results$accuracy[1], NA),
    Accuracy_CI_Upper = ifelse(!is.null(ci_results$accuracy), ci_results$accuracy[2], NA),

    Sensitivity = point_metrics["sensitivity"],
    Sensitivity_CI_Lower = ifelse(!is.null(ci_results$sensitivity), ci_results$sensitivity[1], NA),
    Sensitivity_CI_Upper = ifelse(!is.null(ci_results$sensitivity), ci_results$sensitivity[2], NA),

    Specificity = point_metrics["specificity"],
    Specificity_CI_Lower = ifelse(!is.null(ci_results$specificity), ci_results$specificity[1], NA),
    Specificity_CI_Upper = ifelse(!is.null(ci_results$specificity), ci_results$specificity[2], NA),

    PPV = point_metrics["ppv"],
    PPV_CI_Lower = ifelse(!is.null(ci_results$ppv), ci_results$ppv[1], NA),
    PPV_CI_Upper = ifelse(!is.null(ci_results$ppv), ci_results$ppv[2], NA),

    NPV = point_metrics["npv"],
    NPV_CI_Lower = ifelse(!is.null(ci_results$npv), ci_results$npv[1], NA),
    NPV_CI_Upper = ifelse(!is.null(ci_results$npv), ci_results$npv[2], NA),

    F1 = point_metrics["f1"],
    F1_CI_Lower = ifelse(!is.null(ci_results$f1), ci_results$f1[1], NA),
    F1_CI_Upper = ifelse(!is.null(ci_results$f1), ci_results$f1[2], NA),

    AUC = auc_val,
    AUC_CI_Lower = auc_ci[1],
    AUC_CI_Upper = auc_ci[2],

    stringsAsFactors = FALSE,
    row.names = NULL
  )

  return(result)
}

#' Run All Pairwise Classifications
#'
#' Runs binary LOPO classification for all pathology pairs.
#'
#' @param data Data frame with patient, Pathology, and feature columns
#' @param features Character vector of feature names
#' @param n_boot Number of bootstrap iterations
#' @return A data frame with results for all pairs
#' @export
run_all_pairwise_with_ci <- function(data, features, n_boot = 2000) {

  message("\n=== Pairwise Analysis with Bootstrap CI ===\n")

  pathology_levels <- levels(data$Pathology)
  pair_combinations <- utils::combn(pathology_levels, 2, simplify = FALSE)

  all_results <- data.frame()

  for (pair in pair_combinations) {
    path1 <- pair[1]
    path2 <- pair[2]

    message("Processing: ", path1, " vs ", path2, " ... ", appendLF = FALSE)

    result <- tryCatch({
      run_binary_lopo_with_ci(data, features, path1, path2, n_boot)
    }, error = function(e) {
      message("Error: ", e$message)
      return(NULL)
    })

    if (!is.null(result)) {
      all_results <- rbind(all_results, result)
      message("Acc: ", round(result$Accuracy, 3))
    } else {
      message("Failed")
    }
  }

  return(all_results %>% dplyr::arrange(dplyr::desc(Accuracy)))
}

#' Run LOPO ROC Analysis for a Pair
#'
#' Generates ROC curve data using LOPO cross-validation predictions.
#'
#' @param data Data frame with patient, Pathology, and feature columns
#' @param features Character vector of feature names
#' @param path1 First pathology class
#' @param path2 Second pathology class
#' @return A list with ROC object, AUC, probabilities, and actual values
#' @export
run_lopo_roc_for_pair <- function(data, features, path1, path2) {

  pair_data <- data %>%
    dplyr::filter(Pathology %in% c(path1, path2)) %>%
    droplevels() %>%
    dplyr::select(patient, Pathology, dplyr::all_of(features)) %>%
    tidyr::drop_na()

  if (nrow(pair_data) < 4) return(NULL)

  pair_data$BinaryPathology <- factor(pair_data$Pathology, levels = c(path1, path2))
  patients <- unique(pair_data$patient)

  all_probs <- c()
  all_actual <- c()

  formula_str <- paste("BinaryPathology ~", paste(features, collapse = " + "))

  for (i in seq_along(patients)) {
    patient_id <- patients[i]

    test_data <- pair_data[pair_data$patient == patient_id, ]
    train_data <- pair_data[pair_data$patient != patient_id, ]

    if (length(unique(train_data$BinaryPathology)) < 2) next

    model <- tryCatch({
      glm(as.formula(formula_str), data = train_data, family = binomial())
    }, error = function(e) NULL)

    if (!is.null(model)) {
      pred_prob <- predict(model, newdata = test_data, type = "response")
      all_probs <- c(all_probs, pred_prob)
      all_actual <- c(all_actual, as.numeric(test_data$BinaryPathology) - 1)
    }
  }

  if (length(all_probs) < 4) return(NULL)

  # Calculate ROC
  roc_obj <- pROC::roc(all_actual, all_probs, quiet = TRUE)

  return(list(
    pair = paste(path1, "vs", path2),
    roc = roc_obj,
    auc = as.numeric(pROC::auc(roc_obj)),
    probs = all_probs,
    actual = all_actual
  ))
}

#' Run All LOPO ROC Analyses
#'
#' Generates ROC curves for all pathology pairs.
#'
#' @param data Data frame with patient, Pathology, and feature columns
#' @param features Character vector of feature names
#' @return A named list of ROC results for each pair
#' @export
run_all_lopo_roc <- function(data, features) {

  pathology_levels <- levels(data$Pathology)
  pair_combinations <- utils::combn(pathology_levels, 2, simplify = FALSE)

  lopo_roc_results <- list()

  for (pair in pair_combinations) {
    path1 <- pair[1]
    path2 <- pair[2]

    message("Processing: ", path1, " vs ", path2, " ... ", appendLF = FALSE)

    result <- run_lopo_roc_for_pair(data, features, path1, path2)

    if (!is.null(result)) {
      lopo_roc_results[[result$pair]] <- result
      message("AUC: ", round(result$auc, 2))
    } else {
      message("Failed")
    }
  }

  return(lopo_roc_results)
}
