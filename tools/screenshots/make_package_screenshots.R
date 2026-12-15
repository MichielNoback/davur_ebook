#!/usr/bin/env Rscript
# Builds the demo package of chapter 17 (Packages and renv) in a temporary folder, following the steps of the
# chapter, checks and tests it, and photographs the help page ?growth_data with a headless Chrome.
#
#   Rscript tools/screenshots/make_package_screenshots.R      (run from the repository root)
#
# Needs Google Chrome (or Chromium) and the packages usethis, devtools, testthat and chromote. These are tools, not
# book dependencies, so they are not in DESCRIPTION / renv.lock: renv::install(c("usethis", "devtools", "chromote")).
#
# The package code below is the same as in the chapter; keep the two in sync. The script also prints the results
# of devtools::check() before and after the `.data` fix, which the chapter shows.

stopifnot(file.exists("DESCRIPTION"),
          requireNamespace("usethis", quietly = TRUE), requireNamespace("devtools", quietly = TRUE),
          requireNamespace("chromote", quietly = TRUE))

SCALE   <- 2      # device pixel ratio of the screenshot
OUT     <- normalizePath("figures/growth_data_help.png", mustWork = FALSE)

path <- file.path(tempfile("pkg"), "demopackage")
dir.create(dirname(path))
usethis::create_package(path, open = FALSE, rstudio = TRUE,
                        fields = list(Title = "Plot Bacterial Growth Curves",
                                      Description = "Plots bacterial growth curves (OD600 against time)."))
usethis::local_project(path)
usethis::use_mit_license("Your Name")
usethis::use_package("ggplot2")

## The function, first with bare column names (gives a NOTE in check()).
writeLines(c(
  "#' Plot bacterial growth curves",
  "#'",
  "#' Plots OD600 against time, coloured by condition, with a different symbol per duplo.",
  "#'",
  "#' @param growth_data A data frame in long format with the columns `minutes`,",
  "#'   `condition`, `duplo` and `OD600`, like [growth_data].",
  "#' @param add_smoother Add a smoothed line per condition and duplo? Default `FALSE`.",
  "#' @returns A ggplot object.",
  "#' @export",
  "#' @examples",
  "#' plot_growth_curves(growth_data)",
  "#' plot_growth_curves(growth_data, add_smoother = TRUE)",
  "plot_growth_curves <- function(growth_data, add_smoother = FALSE) {",
  "  plt <- ggplot2::ggplot(data = growth_data,",
  "                         mapping = ggplot2::aes(x = minutes, y = OD600,",
  "                                                colour = condition, shape = duplo)) +",
  "    ggplot2::geom_point() +",
  "    ggplot2::labs(x = \"Time (minutes)\") +",
  "    ggplot2::theme_minimal()",
  "  if (add_smoother) {",
  "    plt <- plt + ggplot2::geom_smooth(mapping = ggplot2::aes(linetype = duplo),",
  "                                      method = \"loess\", formula = y ~ x, se = FALSE)",
  "  }",
  "  plt",
  "}"), "R/plot_growth_curves.R")

## The data.
usethis::use_data_raw("growth_data", open = FALSE)
writeLines(c(
  "## code to prepare `growth_data` dataset goes here",
  "growth_wide <- data.frame(",
  "  minutes = seq(0, 160, by = 16),",
  "  OD600_control_A = c(0.023, 0.035, 0.059, 0.099, 0.167, 0.256, 0.349, 0.491, 0.684, 0.821, 0.916),",
  "  OD600_control_B = c(0.022, 0.031, 0.062, 0.103, 0.174, 0.263, 0.358, 0.508, 0.691, 0.826, 0.927),",
  "  OD600_agentX_A  = c(0.023, 0.022, 0.027, 0.051, 0.074, 0.099, 0.123, 0.178, 0.263, 0.341, 0.382),",
  "  OD600_agentX_B  = c(0.018, 0.019, 0.024, 0.047, 0.067, 0.085, 0.109, 0.165, 0.243, 0.308, 0.342))",
  "growth_data <- tidyr::pivot_longer(growth_wide,",
  "                                   cols = -minutes,",
  "                                   names_to = c(\"condition\", \"duplo\"),",
  "                                   names_pattern = \"OD600_(control|agentX)_(A|B)\",",
  "                                   values_to = \"OD600\")",
  "usethis::use_data(growth_data, overwrite = TRUE)"), "data-raw/growth_data.R")
source("data-raw/growth_data.R")
writeLines(c(
  "#' Bacterial growth data",
  "#'",
  "#' A small fictitious dataset: the growth of a bacterium in a control medium and",
  "#' in a medium with agent X, each in duplo.",
  "#'",
  "#' @format A data frame with 44 rows and 4 columns:",
  "#' \\describe{",
  "#'   \\item{minutes}{Minutes since the start of the experiment}",
  "#'   \\item{condition}{Growth medium: `control` or `agentX`}",
  "#'   \\item{duplo}{Duplo `A` or `B`}",
  "#'   \\item{OD600}{Optical density at 600 nm}",
  "#' }",
  "#' @source Made up for this example.",
  "\"growth_data\""), "R/data.R")
devtools::document()
message("===== check() with bare column names =====")
print(devtools::check(error_on = "never", quiet = TRUE))

## The .data fix and a test.
usethis::use_package_doc(open = FALSE)
usethis::use_import_from("rlang", ".data")
code <- readLines("R/plot_growth_curves.R")
code <- sub("aes\\(x = minutes, y = OD600,", "aes(x = .data$minutes, y = .data$OD600,", code)
code <- sub("colour = condition, shape = duplo\\)", "colour = .data$condition, shape = .data$duplo)", code)
code <- sub("aes\\(linetype = duplo\\)", "aes(linetype = .data$duplo)", code)
writeLines(code, "R/plot_growth_curves.R")
usethis::use_testthat()
usethis::use_test("plot_growth_curves", open = FALSE)
writeLines(c(
  'test_that("plot_growth_curves() returns a ggplot with the right layers", {',
  '  plt <- plot_growth_curves(growth_data)',
  '  expect_true(ggplot2::is_ggplot(plt))',
  '  expect_length(plt$layers, 1)',
  '  expect_length(plot_growth_curves(growth_data, add_smoother = TRUE)$layers, 2)',
  '})'), "tests/testthat/test-plot_growth_curves.R")
devtools::document()
message("===== test() =====")
devtools::test()
message("===== check() after the fix =====")
print(devtools::check(error_on = "never", quiet = TRUE))

## The help page ?growth_data as HTML, photographed.
html <- file.path(dirname(path), "growth_data.html")
file.copy(file.path(R.home("doc"), "html", "R.css"), file.path(dirname(path), "R.css"))
tools::Rd2HTML("man/growth_data.Rd", out = html, package = "demopackage", stylesheet = "R.css")
browser <- chromote::ChromoteSession$new()
browser$Emulation$setDeviceMetricsOverride(width = 760, height = 560, deviceScaleFactor = SCALE, mobile = FALSE)
browser$Page$navigate(paste0("file://", html))
Sys.sleep(2)
browser$screenshot(filename = OUT, selector = "html", scale = SCALE, show = FALSE)
browser$close()
message("Written: ", OUT)
