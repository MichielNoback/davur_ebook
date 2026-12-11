# A small script to demonstrate source()

x <- 42
x                      # not shown when the script is sourced
print(paste0("x = ", x)) # shown: explicit print()

# a function: defined when the script is sourced, but not called
demo_function <- function(message) {
  print(paste("you said", message))
}
