#' @title Function \code{list_examples_remake}
#' @description Return a character vector of the names of all the remake examples.
#' @seealso \code{\link{example_remake}}, \code{\link{clean_example_remake}}, \code{\link{make}}
#' @export
#' @return a character vector of the names of all the remake examples.
list_examples_remake = function(){
  list.dirs(system.file("examples", package = "remake"), full.names = FALSE, recursive = FALSE)
}

#' @title Function \code{example_remake}
#' @description Write files for a remake example.
#' To see the names of all the examples, run \code{\link{list_examples_remake}}.
#' @seealso \code{\link{list_examples_remake}}, \code{\link{clean_example_remake}}, \code{\link{make}}
#' @export
#' @param example name of example. To see all the possible values, 
#' run \code{\link{list_examples_remake}}.
#' @param verbose \code{TRUE}/\code{FALSE} option to be verbose
#' @param clean \code{TRUE}/\code{FALSE} option. If \code{TRUE},
#' the example files and the \code{.remake} \code{storr} cache
#' are cleaned up rather than written.
example_remake = function(example = list_examples_remake(), verbose = TRUE, clean = FALSE){
  example_dir <- file.path("examples", match.arg(example))
  if(clean){ 
    clean_example_remake(example = example, verbose = verbose)
    return(invisible())
  }
  if(verbose) cat("Creating example: ", example, "\n", sep = "")
  dir <- system.file(example_dir, package = "remake")
  for(file in list.files(dir)){
    path <- system.file(example_dir, file, package = "remake")
    if (!file.exists(path)) stop("File ", file, 
      " is missing from installed package remake.", call.=FALSE)
    file.copy(from = path, to = getwd(), recursive = TRUE)
  }
  if(verbose){
    cat("Wrote files: ", paste0(list.files(dir), collapse = ", "), "\n", sep = "")
    cat("To run the example, open an R session and enter remake::make().\n")
    cat("Done.\n")
  }
}

#' @title Function \code{clean_example_remake}
#' @description Clean up a remake example.
#' @details Removes the files for the example (written by \code{\link{example_remake}})
#' along with the \code{storr} cache \code{.remake} (if it exists).
#' To see the names of all the examples, run \code{\link{list_examples_remake}}.
#' @seealso \code{\link{list_examples_remake}}, \code{\link{example_remake}}, \code{\link{make}} 
#' @export
#' @param example name of example. To see all the possible values, 
#' run \code{\link{list_examples_remake}}.
#' @param verbose \code{TRUE}/\code{FALSE} option to be verbose
clean_example_remake = function(example = list_examples_remake(), verbose = TRUE){
  if(verbose) cat("Cleaning up example: ", example, "\n", sep = "")
  example_dir <- file.path("examples", match.arg(example))
  dir <- system.file(example_dir, package = "remake")
  if(file.exists("remake.yml")){
    if(verbose) cat("Running make(\"clean\", verbose = FALSE).\n")
    remake::make("clean", verbose = FALSE)
  }
  files <- c(".remake", list.files(dir))
  files <- files[file.exists(files)]
  unlink(files, recursive = TRUE)
  if(verbose){ 
    if(length(files)) 
      cat("Removed files and folders: ", paste0(files, collapse = ", "), ".\n", sep = "")
    cat("Done.\n")
  }
}
