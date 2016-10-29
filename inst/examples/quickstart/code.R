get_data = function(){
  random_numbers()
}

random_numbers = function(){
  rnorm(1000) # Change 1000 to 2000 and rerun remake::make() to see what remake does.
}

produce_plot = function(data, title){
  hist(data, main = title, col = "black")
}
