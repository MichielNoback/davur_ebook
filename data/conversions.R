# Conversion functions; solution of the exercise "A script of your own" (chapter Flow control and scripting).
# Use: source("data/conversions.R")

# Temperature in degrees Celsius to degrees Fahrenheit
celsius_to_fahrenheit <- function(celsius) {
  stopifnot("celsius must be numeric" = is.numeric(celsius))
  celsius * 9 / 5 + 32
}

# Blood glucose in mg/dL to mmol/L (molar mass of glucose: 180.16 g/mol)
glucose_to_mmol <- function(mg_dl) {
  stopifnot("mg_dl must be numeric" = is.numeric(mg_dl))
  mg_dl / 18.016
}
