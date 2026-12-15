#!/usr/bin/env Rscript
# Makes the Shiny screenshots of chapter 16 (Adding interactivity) with a headless Chrome.
#
#   Rscript tools/screenshots/make_shiny_screenshots.R      (run from the repository root)
#
# Needs Google Chrome (or Chromium) and the package chromote. chromote is a tool, not a book dependency, so it is
# not in DESCRIPTION / renv.lock: install it with renv::install("chromote").
#
# The two Shiny documents in this folder contain the same code as the chapter; keep them in sync when the chapter
# code changes, then rerun this script. The standalone app is taken from shiny/faithful-app/.

stopifnot(file.exists("DESCRIPTION"), requireNamespace("chromote", quietly = TRUE))

# Screenshot settings (hard-coded: they only affect the look of the figures).
SCALE   <- 2      # device pixel ratio: Shiny then draws its plots at double resolution, so they are sharp
DELAY   <- 5      # seconds to wait after loading, so Shiny can draw the plot
PORT    <- 8765   # first local port; every document or app gets its own
OUT_DIR <- "figures"

# Start a Shiny document or app in a background R process and wait until it answers.
start_shiny <- function(target, port) {
  proc <- callr::r_bg(
    function(target, port) {
      if (grepl("\\.Rmd$", target)) {
        rmarkdown::run(target, shiny_args = list(port = port, launch.browser = FALSE))
      } else {
        shiny::runApp(target, port = port, launch.browser = FALSE)
      }
    },
    args = list(target = normalizePath(target), port = port)
  )
  # rmarkdown::run() serves the whole folder: ask for the document by name.
  url <- sprintf("http://127.0.0.1:%d/%s", port, if (grepl("\\.Rmd$", target)) basename(target) else "")
  for (i in 1:60) {
    ok <- tryCatch({
      suppressWarnings(readLines(url, n = 1))
      TRUE
    }, error = function(e) FALSE)
    if (ok) return(list(proc = proc, url = url))
    if (!proc$is_alive()) stop("Shiny stopped:\n", proc$read_all_error())
    Sys.sleep(1)
  }
  proc$kill()
  stop("Shiny did not start within 60 s: ", target)
}

# Take a screenshot of a Shiny document or app, with a browser window of width x height CSS pixels.
shoot <- function(target, file, port, width, height) {
  shiny_proc <- start_shiny(target, port)
  on.exit(shiny_proc$proc$kill(), add = TRUE)
  browser <- chromote::ChromoteSession$new()
  on.exit(browser$close(), add = TRUE)
  browser$Emulation$setDeviceMetricsOverride(width = width, height = height,
                                            deviceScaleFactor = SCALE, mobile = FALSE)
  browser$Page$navigate(shiny_proc$url)
  Sys.sleep(DELAY)
  out <- file.path(OUT_DIR, file)
  browser$screenshot(filename = out, selector = "html", scale = SCALE, show = FALSE)
  message("Written: ", out)
}

shoot("tools/screenshots/faithful_document.Rmd", "shiny_example_1.png", PORT,     width = 900,  height = 620)
shoot("tools/screenshots/co2_inline_app.Rmd",    "shiny_example_2.png", PORT + 1, width = 900,  height = 680)
shoot("shiny/faithful-app",                      "shiny_faithful_app.png", PORT + 2, width = 1100, height = 690)

# rmarkdown::run() leaves rendered files next to the documents; remove them.
unlink(list.files("tools/screenshots", pattern = "\\.html$", full.names = TRUE))
unlink(list.files("tools/screenshots", pattern = "_files$", full.names = TRUE), recursive = TRUE)
