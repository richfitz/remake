# library(remake); library(testthat); example = "quickstart"
context("examples")

expect_no_files = function(){
  expect_equal(length(list.files()), 0)
  expect_false(file.exists(".remake"))
}

test_that("Functions to manage remake examples work properly", {
  expect_silent(list_examples_remake())
  expect_gt(length(list_examples_remake()), 0)
  for(example in list_examples_remake()){
    dir = paste0("RUNNNING_TEST_examples_", example)
    if(file.exists(dir)) stop(paste("Test directory", dir, "already exists."))
    dir.create(dir)
    setwd(dir)
    expect_no_files()
    nonsense = "alskdjfoijpaskjdfhasdhflkajhsdfkahdfkdsjf"
    expect_error(example_remake(nonsense, verbose = F))
    expect_error(clean_example_remake(nonsense, verbose = F))
    expect_no_files()
    expect_silent(example_remake(verbose = F))
    expect_silent(example_remake(verbose = F, clean = T))
    expect_no_files()
    expect_silent(example_remake(example = example, verbose = F))
    expect_gt(length(list.files()), 0)
    for(i in 1:2) expect_silent(example_remake(example = example, verbose = F, clean = T))
    expect_no_files()
    expect_false(file.exists(".remake"))
    expect_output(example_remake(example = example))
    expect_silent(remake::make(verbose = F))
    for(i in 1:2) expect_output(example_remake(example = example, clean = T))
    expect_no_files()
    setwd("..")
    unlink(dir, recursive = T)
  }
})
