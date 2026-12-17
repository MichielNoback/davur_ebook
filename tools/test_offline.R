# Browser test of the offline book: opens every page of the rendered HTML book via file:// in headless Chrome
# (chromote) with the network switched off, the way students use the exam copy.
#
#   Rscript tools/test_offline.R [book dir]      (default _book; also works on an unpacked exam zip)
#
# Fails (exit status 1) when:
#   - a page tries to fetch anything that is not a local file (http(s), protocol-relative, ...);
#   - a page throws a JavaScript error;
#   - the libraries are missing (jQuery, Fuse, Mark, ClipboardJS, autocomplete) or Font Awesome is not loaded;
#   - a search finds nothing (search under file:// goes through search_index.js);
#   - a formula is not rendered by MathJax (every span.math must hold an mjx-container).
# Results also go to logs/test-offline.txt. Needs the chromote package and Chrome (tooling, not in DESCRIPTION).

args <- commandArgs(trailingOnly = TRUE)
book <- normalizePath(if (length(args)) args[1] else "_book", mustWork = TRUE)
# Hard-coded test queries: words that occur in the book's headings, so each must give hits.
SEARCH_QUERIES <- c("pivot_longer", "regular expression", "ggplot")
TIMEOUT <- 20   # seconds to wait for a page, the search results or MathJax

library(chromote)
b <- ChromoteSession$new()
invisible(b$Network$enable())
invisible(b$Network$emulateNetworkConditions(offline = TRUE, latency = 0, downloadThroughput = -1,
                                             uploadThroughput = -1))
invisible(b$Runtime$enable())

state <- new.env()
state$page <- ""; state$requests <- character(0); state$errors <- character(0)
b$Network$requestWillBeSent(callback_ = function(x) {
    if (!grepl("^(file|data|blob|about):", x$request$url))
        state$requests <- c(state$requests, paste0(state$page, ": ", x$request$url))
})
b$Runtime$exceptionThrown(callback_ = function(x) {
    d <- x$exceptionDetails
    msg <- if (!is.null(d$exception$description)) d$exception$description else d$text
    state$errors <- c(state$errors, paste0(state$page, ": ", strsplit(msg, "\n")[[1]][1]))
})

js <- function(expr) b$Runtime$evaluate(expr, returnByValue = TRUE, awaitPromise = TRUE)$result$value
wait_for <- function(expr) {
    t0 <- Sys.time()
    repeat {
        v <- js(expr)
        if (isTRUE(v)) return(TRUE)
        if (difftime(Sys.time(), t0, units = "secs") > TIMEOUT) return(FALSE)
        Sys.sleep(0.25)
    }
}
open_page <- function(page) {
    state$page <- page
    p <- b$Page$loadEventFired(wait_ = FALSE)
    b$Page$navigate(paste0("file://", file.path(book, page)), wait_ = FALSE)
    invisible(b$wait_for(p))
}

failures <- character(0)
fail <- function(...) failures <<- c(failures, paste0(...))
results <- character(0)
note <- function(...) { results <<- c(results, paste0(...)); cat(paste0(...), "\n") }

pages <- sort(list.files(book, pattern = "\\.html$"))
pages <- pages[pages != "404.html"]
for (page in pages) {
    open_page(page)
    libs <- js("typeof jQuery + typeof Fuse + typeof Mark + typeof ClipboardJS + typeof jQuery.fn.autocomplete")
    if (!identical(libs, strrep("function", 5))) fail(page, ": libraries missing (", libs, ")")
    n_math <- js("document.querySelectorAll('span.math').length")
    if (n_math > 0) {
        ok <- wait_for(sprintf("document.querySelectorAll('span.math mjx-container').length === %d", n_math))
        if (!ok) fail(page, ": MathJax rendered ", js("document.querySelectorAll('span.math mjx-container').length"),
                      " of ", n_math, " formulas")
        else note(page, ": ", n_math, " formula(s) rendered")
    }
}
note(length(pages), " pages opened")

# Font Awesome (icons: menu button, GitHub links, heading anchors), checked on the first page.
open_page("index.html")
## Browsers load an icon font only when an icon is visible, so load both faces explicitly: this reads the local
## font files (libs/fontawesome/webfonts/) and gives an empty list when they cannot be loaded.
fa <- wait_for("Promise.all([document.fonts.load('900 16px \"Font Awesome 6 Free\"', '\\uf0c9'),
                             document.fonts.load('400 16px \"Font Awesome 6 Brands\"', '\\uf09b')])
                  .then(r => r[0].length > 0 && r[1].length > 0)")
if (!fa) fail("index.html: Font Awesome fonts not loaded") else note("Font Awesome loaded")

# Search: type a query into the search box, as a student would, and count the suggestions.
for (q in SEARCH_QUERIES) {
    open_page("index.html")
    js("document.getElementById('search').focus(); true")
    ## The index loads on focus (search_index.js); wait for it, as a human typing a few letters would.
    if (!wait_for("typeof fuse !== 'undefined' && fuse !== undefined")) fail("search: index not loaded")
    invisible(b$Input$insertText(text = q))
    ok <- wait_for("document.querySelectorAll('.aa-suggestion').length > 0")
    n <- js("document.querySelectorAll('.aa-suggestion').length")
    if (!ok) fail("search '", q, "': no results") else note("search '", q, "': ", n, " result(s)")
}

invisible(b$close())
if (length(state$requests)) fail("network request: ", unique(state$requests))
if (length(state$errors)) fail("JavaScript error: ", unique(state$errors))

dir.create("logs", showWarnings = FALSE)
out <- c(sprintf("%s offline test of %s", format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), book), results,
         if (length(failures)) paste("FAIL", failures) else "ALL OK")
writeLines(out, "logs/test-offline.txt")
if (length(failures)) { cat(paste("FAIL", failures), sep = "\n"); quit(status = 1) }
cat("ALL OK\n")
