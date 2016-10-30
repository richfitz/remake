#' @title Function \code{example_remake}
#' @description Copy a remake example to the current working directory.
#' To see the names of all the examples, run \code{\link{list_examples_remake}}.
#' @seealso \code{\link{list_examples_remake}}, \code{\link{make}}
#' @export
#' @param example name of the example. To see all the available example names, 
#' run \code{\link{list_examples_remake}}.
#' @param verbose \code{TRUE}/\code{FALSE} option to be verbose
example_remake = function(example = list_examples_remake(), verbose = TRUE){
  example <- match.arg(example)
  if(verbose) cat("Creating example: ", example, "\n", sep = "")
  dir <- system.file(file.path("examples", example), package = "remake")
  if(file.exists(example)) 
    stop("There is already a file or folder named ", example, ".", sep = "")
  file.copy(from = dir, to = getwd(), recursive = TRUE)
  if(verbose){
    cat("Wrote example: ", paste0(list.files(dir), collapse = ", "), "\n", sep = "")
    cat("To run the example, open an R session in", dir, "and enter remake::make().\n")
  }
}

#' @title Function \code{list_examples_remake}
#' @description Return the names of all the remake examples.
#' @seealso \code{\link{example_remake}}, \code{\link{make}}
#' @export
#' @return a names of all the remake examples.
list_examples_remake = function(){
  list.dirs(system.file("examples", package = "remake"), full.names = FALSE, recursive = FALSE)
}
