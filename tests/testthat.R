# This file is part of the testthat testing framework
library(testthat)

# Source all R files
r_files <- list.files("R", pattern = "\\.R$", full.names = TRUE)
for (f in r_files) {
  source(f)
}

test_check("BrainResectionApp")
