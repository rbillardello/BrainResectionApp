# Tests for classification.R functions

test_that("run_binary_lopo_with_ci handles insufficient data", {
  # Create data with too few samples
  test_data <- data.frame(
    patient = c(1, 2),
    Pathology = factor(c("A", "B")),
    feature1 = c(0.5, 0.6)
  )

  result <- run_binary_lopo_with_ci(
    data = test_data,
    features = "feature1",
    path1 = "A",
    path2 = "B",
    n_boot = 10
  )

  # Should return NULL for insufficient data
  expect_null(result)
})

test_that("run_binary_lopo_with_ci returns correct structure", {
  skip_if_not_installed("boot")
  skip_if_not_installed("pROC")

  # Create larger test data
  set.seed(123)
  n <- 40
  test_data <- data.frame(
    patient = rep(1:20, each = 2),
    Pathology = factor(rep(c("A", "B"), 20)),
    feature1 = c(rnorm(20, 0, 1), rnorm(20, 1, 1))
  )

  result <- run_binary_lopo_with_ci(
    data = test_data,
    features = "feature1",
    path1 = "A",
    path2 = "B",
    n_boot = 100  # Reduced for speed
  )

  expect_true(is.data.frame(result))
  expect_true("Accuracy" %in% names(result))
  expect_true("Sensitivity" %in% names(result))
  expect_true("Specificity" %in% names(result))
  expect_true("AUC" %in% names(result))
  expect_true(result$Accuracy >= 0 && result$Accuracy <= 1)
})

test_that("run_lopo_roc_for_pair returns ROC object", {
  skip_if_not_installed("pROC")

  set.seed(123)
  n <- 40
  test_data <- data.frame(
    patient = rep(1:20, each = 2),
    Pathology = factor(rep(c("A", "B"), 20)),
    feature1 = c(rnorm(20, 0, 1), rnorm(20, 2, 1))
  )

  result <- run_lopo_roc_for_pair(
    data = test_data,
    features = "feature1",
    path1 = "A",
    path2 = "B"
  )

  expect_true(is.list(result))
  expect_true("roc" %in% names(result))
  expect_true("auc" %in% names(result))
  expect_true(result$auc >= 0 && result$auc <= 1)
})
