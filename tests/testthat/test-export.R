# Tests for export.R functions

test_that("format_results_for_publication creates formatted columns", {
  test_results <- data.frame(
    Pair = "A vs B",
    N = 20,
    N_class1 = 10,
    N_class2 = 10,
    Accuracy = 0.8,
    Accuracy_CI_Lower = 0.7,
    Accuracy_CI_Upper = 0.9,
    Sensitivity = 0.75,
    Sensitivity_CI_Lower = 0.6,
    Sensitivity_CI_Upper = 0.85,
    Specificity = 0.85,
    Specificity_CI_Lower = 0.7,
    Specificity_CI_Upper = 0.95,
    PPV = 0.8,
    PPV_CI_Lower = 0.65,
    PPV_CI_Upper = 0.9,
    NPV = 0.8,
    NPV_CI_Lower = 0.65,
    NPV_CI_Upper = 0.9,
    F1 = 0.77,
    F1_CI_Lower = 0.65,
    F1_CI_Upper = 0.85,
    AUC = 0.85,
    AUC_CI_Lower = 0.75,
    AUC_CI_Upper = 0.95
  )

  result <- format_results_for_publication(test_results)

  expect_true("Accuracy_fmt" %in% names(result))
  expect_true("AUC_fmt" %in% names(result))
  expect_true(grepl("%", result$Accuracy_fmt))
  expect_true(grepl("\\[", result$Accuracy_fmt))
})

test_that("create_analysis_metadata returns correct structure", {
  result <- create_analysis_metadata(
    n_patients = 50,
    pathologies = c("A", "B", "C"),
    features = c("feature1", "feature2"),
    cv_method = "LOPO"
  )

  expect_true(is.data.frame(result))
  expect_equal(nrow(result), 5)
  expect_true("Parameter" %in% names(result))
  expect_true("Value" %in% names(result))
  expect_true("50" %in% result$Value)
})

test_that("export_results_to_excel creates file", {
  skip_if_not_installed("writexl")

  test_data <- list(
    Sheet1 = data.frame(a = 1:3, b = 4:6),
    Sheet2 = data.frame(x = c("a", "b", "c"))
  )

  test_file <- tempfile(fileext = ".xlsx")

  result <- export_results_to_excel(test_data, test_file)

  expect_true(file.exists(test_file))
  expect_equal(result, test_file)

  unlink(test_file)
})
