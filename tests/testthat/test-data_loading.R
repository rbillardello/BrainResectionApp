# Tests for data_loading.R functions

test_that("load_and_prepare_data handles missing file", {
  expect_error(
    load_and_prepare_data("nonexistent_file.xlsx"),
    "File not found"
  )
})

test_that("create_long_format produces correct output structure", {
  # Create minimal test data
  test_data <- data.frame(
    patient = c(1, 1, 2, 2),
    Pathology = factor(c("A", "A", "B", "B")),
    intra_test__theta = c(0.5, 0.6, 0.7, 0.8),
    intra_test__alpha = c(0.3, 0.4, 0.5, 0.6)
  )

  test_metadata <- list(
    connectivity_features = c("intra_test__theta", "intra_test__alpha"),
    clinical_vars = c("patient", "Pathology")
  )

  result <- create_long_format(test_data, test_metadata)

  expect_true("data.frame" %in% class(result))
  expect_true("value" %in% names(result))
  expect_true("frequency" %in% names(result))
  expect_true("measure_type_clean" %in% names(result))
  expect_equal(nrow(result), 8)  # 4 rows x 2 features
})

test_that("create_long_format_with_conditions extracts conditions correctly", {
  # Create minimal test data with spike/silent patterns
  test_data <- data.frame(
    patient = c(1, 1, 2, 2),
    Pathology = factor(c("A", "A", "B", "B")),
    intra_test__theta = c(0.5, 0.6, 0.7, 0.8),
    intra_test_silent__beta = c(0.3, 0.4, 0.5, 0.6)
  )

  test_metadata <- list(
    connectivity_features = c("intra_test__theta", "intra_test_silent__beta"),
    clinical_vars = c("patient", "Pathology")
  )

  result <- create_long_format_with_conditions(test_data, test_metadata)

  expect_true("condition" %in% names(result))
  expect_true(all(result$condition %in% c("spike", "silent")))
})
