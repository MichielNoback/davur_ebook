#!/usr/bin/env Rscript
# Checks the layout of the built HTML book (_book/) in a headless Chrome, for every page:
#   - are both menus floating (bs4_book: book TOC left and "On this page" right are `position: sticky`)?
#   - is any widget, table or image wider than the text column (it would run under the "On this page" menu)?
#
#   Rscript tools/check_layout.R          (run from the repository root, after a bs4_book build)
#
# Needs Google Chrome and the package chromote (a tool, not in renv.lock: renv::install("chromote")).

stopifnot(dir.exists("_book"), requireNamespace("chromote", quietly = TRUE))

WIDTH <- 1300   # browser window width in CSS pixels: wide enough for both sidebars (bs4_book: >= 992 px)

js <- '(() => {
  const m = document.querySelector("main");
  if (!m) return "no main element";
  const right = m.getBoundingClientRect().right + 1;
  const pos = [".sidebar-book", ".sidebar-chapter"].map(s => {
    const e = document.querySelector(s); return e ? getComputedStyle(e).position : "missing" });
  const wide = Array.from(m.querySelectorAll(".html-widget, table, img, .dataTables_wrapper"))
    .filter(e => e.getBoundingClientRect().right > right && !e.closest(".dataTables_scrollBody, .dataTables_scrollHead"))
    .map(e => e.tagName.toLowerCase() + "." + (e.className || "").toString().split(" ")[0]);
  return JSON.stringify({menus: pos.join("/"), too_wide: wide});
})()'

browser <- chromote::ChromoteSession$new()
browser$Emulation$setDeviceMetricsOverride(width = WIDTH, height = 900, deviceScaleFactor = 1, mobile = FALSE)
problems <- 0
for (page in list.files("_book", pattern = "\\.html$")) {
  browser$Page$navigate(paste0("file://", normalizePath(file.path("_book", page))))
  Sys.sleep(1.5)                                   # let the widgets draw
  res <- jsonlite::fromJSON(browser$Runtime$evaluate(js)$result$value)
  ok <- identical(res$menus, "sticky/sticky") && length(res$too_wide) == 0
  if (!ok) problems <- problems + 1
  cat(sprintf("%-4s %-28s menus: %-15s too wide: %s\n", if (ok) "OK" else "FAIL", page, res$menus,
              if (length(res$too_wide)) paste(res$too_wide, collapse = ", ") else "-"))
}
browser$close()
cat(if (problems == 0) "All pages OK\n" else sprintf("%d page(s) with problems\n", problems))
