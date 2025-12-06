# Tests for config.R functions

test_that("get_required_packages returns character vector", {
  packages <- get_required_packages()
  expect_type(packages, "character")
  expect_true(length(packages) > 0)
})

test_that("required packages include essential packages", {
  packages <- get_required_packages()
  essential <- c("readxl", "dplyr", "tidyr", "ggplot2", "pROC")
  for (pkg in essential) {
    expect_true(pkg %in% packages, info = paste("Missing essential package:", pkg))
  }
})

test_that("create_output_dir creates directory", {
  test_dir <- tempfile("test_output_")
  result <- create_output_dir(test_dir)
  expect_true(dir.exists(test_dir))
  expect_equal(result, test_dir)
  unlink(test_dir, recursive = TRUE)
})

test_that("create_output_dir handles existing directory", {
  test_dir <- tempdir()
  expect_no_error(create_output_dir(test_dir))
})

test_that("default configuration values are correct", {
  expect_equal(DEFAULT_SIGNIFICANCE_LEVEL, 0.05)
  expect_equal(DEFAULT_CV_METHOD, "LOPO")
  expect_equal(DEFAULT_RANDOM_SEED, 123)
  expect_equal(DEFAULT_PLOT_WIDTH, 12)
  expect_equal(DEFAULT_PLOT_HEIGHT, 8)
  expect_equal(DEFAULT_PLOT_DPI, 300)
})
