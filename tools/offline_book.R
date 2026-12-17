# Make the rendered HTML book (bs4_book) work offline, e.g. opened from a folder or zip on the exam PCs (file://).
#
# Run after rendering bs4_book (tools/build_book.R does this itself):   Rscript tools/offline_book.R [book dir]
#
# The own template templates/bs4_book.html loads every script and stylesheet from local paths; this script puts
# the files there:
#   libs/vendor/      the JavaScript libraries bookdown's template loads from CDNs, plus MathJax 3. Downloaded once
#                     into a cache (VENDOR_CACHE) and checked against the SHA-256 hashes below, so every build uses
#                     exactly the same files; a build without internet works as long as the cache is filled.
#   libs/fontawesome/ Font Awesome CSS + web fonts from the installed R package fontawesome (no download).
#   search_index.js   the search index (search.json) as a script: browsers block fetch() of local files, the
#                     template's shim loads this file instead when the book is opened via file://.

# Download cache. Global parameter: a git-ignored folder in the repo; override with the environment variable
# DAVUR_VENDOR_CACHE. Lost on a fresh clone, then filled again (needs internet once).
VENDOR_CACHE <- Sys.getenv("DAVUR_VENDOR_CACHE", ".vendor-cache")

# Hard-coded: pinned versions. The first four are the files bookdown 0.48's bs4_book template loads (their hashes
# match the template's SRI integrity values); MathJax 3 (single file, SVG output, needs no font files) replaces
# MathJax 2.7.9. To update a library: change the URL, run once, and paste the new hash after checking the file.
VENDOR <- data.frame(
    file = c("clipboard.min.js", "fuse.js", "autocomplete.jquery.min.js", "mark.min.js", "mathjax/tex-svg.js"),
    url = c("https://cdnjs.cloudflare.com/ajax/libs/clipboard.js/2.0.6/clipboard.min.js",
            "https://cdnjs.cloudflare.com/ajax/libs/fuse.js/6.4.6/fuse.js",
            "https://cdnjs.cloudflare.com/ajax/libs/autocomplete.js/0.38.0/autocomplete.jquery.min.js",
            "https://cdnjs.cloudflare.com/ajax/libs/mark.js/8.11.1/mark.min.js",
            "https://cdn.jsdelivr.net/npm/mathjax@3.2.2/es5/tex-svg.js"),
    sha256 = c("8a7739925f4c03586479852df840b7061948832a7fda30c8c812d2ea4dd4c4f2",
               "fd12422ffa5c2bf55b86b5bd7c629ef2e3c9171cb1471e1e43fabe47326a77b0",
               "41cd989c022ac2ad142cab1b4e3d03e0dc47d3d80b616bb2092709f5d86be4f5",
               "21d62e1053f7589fe6365cccd7c636d1781abf7879a605d8ce5f1f5b81a7b8fa",
               "d4295dc33744836935c1399feece5159577b34c5c8ffb9f1c6324cd82e03a882"))

sha256 <- function(path) unname(tools::sha256sum(path))

# Returns the cached path of every vendor file, downloading what is missing or does not match its hash.
fetch_vendor <- function(cache = VENDOR_CACHE) {
    vapply(seq_len(nrow(VENDOR)), function(i) {
        dest <- file.path(cache, VENDOR$file[i])
        if (file.exists(dest) && sha256(dest) == VENDOR$sha256[i]) return(dest)
        dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
        message("downloading ", VENDOR$url[i])
        tmp <- tempfile()
        ok <- tryCatch(utils::download.file(VENDOR$url[i], tmp, mode = "wb", quiet = TRUE) == 0,
                       error = function(e) FALSE)
        if (!ok) stop("could not download ", VENDOR$url[i], " (no internet?); the cache ", cache, " lacks it")
        got <- sha256(tmp)
        if (got != VENDOR$sha256[i]) stop("SHA-256 mismatch for ", VENDOR$url[i], ": got ", got)
        file.copy(tmp, dest, overwrite = TRUE)
        dest
    }, character(1))
}

make_offline <- function(dir = "_book") {
    if (!file.exists(file.path(dir, "search.json"))) stop(dir, " has no search.json: render bs4_book first")
    src <- fetch_vendor()
    dest <- file.path(dir, "libs", "vendor", VENDOR$file)
    for (d in unique(dirname(dest))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
    stopifnot(all(file.copy(src, dest, overwrite = TRUE)))

    fa <- system.file("fontawesome", package = "fontawesome")
    if (!nzchar(fa)) stop("R package fontawesome is not installed")
    fa_dest <- file.path(dir, "libs", "fontawesome")
    unlink(fa_dest, recursive = TRUE)
    dir.create(fa_dest, recursive = TRUE)
    stopifnot(all(file.copy(file.path(fa, c("css", "webfonts")), fa_dest, recursive = TRUE)))

    ## JSON is valid JavaScript, so the index is copied byte for byte behind an assignment.
    index <- readBin(file.path(dir, "search.json"), "raw", file.size(file.path(dir, "search.json")))
    con <- file(file.path(dir, "search_index.js"), "wb")
    writeBin(charToRaw("window.BOOK_SEARCH_INDEX = "), con)
    writeBin(index, con)
    writeBin(charToRaw(";\n"), con)
    close(con)

    message(sprintf("offline book: %d vendor files, Font Awesome %s, search_index.js (%.0f kB)",
                    nrow(VENDOR), utils::packageVersion("fontawesome"),
                    file.size(file.path(dir, "search_index.js")) / 1024))
    invisible(dir)
}

if (sys.nframe() == 0) {   # run as a script
    args <- commandArgs(trailingOnly = TRUE)
    make_offline(if (length(args)) args[1] else "_book")
}
