# library(remake); library(testthat); 
context("examples")

test_that("Basic checks on functions for examples are met.", {
  expect_silent(list_examples_remake())
  expect_gt(length(list_examples_remake()), 0)
  nonsense = "alskdjfoijpaskjdfhasdhflkajhsdfkahdfkdsjf"
  expect_error(example_remake(nonsense))
})

test_that("Quickstart example runs properly.", {
  example = "quickstart"
  expect_silent(example_remake(example))
  expect_error(example_remake(example))
  setwd(example)
  make(verbose = F)
  setwd("..")
  unlink(example, recursive = TRUE)
})
