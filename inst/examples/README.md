These are the `remake` examples managed by functions `list_examples_remake()` and `example_remake()`. To add your own example, simply make a new folder in `inst/examples` and put your files inside. If you create and populate `inst/examples/my_example`, then
 
1. `"my_example"` will be automatically included in the output of `list_examples_remake()`.
2. `example_remake(example = "my_example")` will write the contents of `inst/examples/my_example` to the current working directory of your R session.
3. `example_remake(example = "my_example", clean = TRUE)` will first call `make("clean")` (if there is a file called `remake.yml`) and then remove the files in the example from the current working directory.

NOTE: Hidden files in `inst/examples/my_example` will not be copied over by `example_remake()` becasue this may have unintended effects on the user's system.
