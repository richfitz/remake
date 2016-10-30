# library(remake); library(testthat); example = "quickstart"
context("examples")

test_that("Functions to manage remake examples work properly", {
  expect_silent(list_examples_remake())
  expect_gt(length(list_examples_remake()), 0)
  nonsense = "alskdjfoijpaskjdfhasdhflkajhsdfkahdfkdsjf"
  expect_error(example_remake(nonsense, verbose = F))
  for(example in list_examples_remake()){
    expect_silent(example_remake("quickstart", verbose = F))
    expect_error(example_remake("quickstart", verbose = F))
    unlink("quickstart", recursive = TRUE)
    expect_output(example_remake("quickstart"))
    setwd("quickstart")
    make(verbose = F)
    setwd("..")
    unlink("quickstart", recursive = TRUE)
  }
})
