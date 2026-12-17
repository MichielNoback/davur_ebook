# Build checks for the book (CLAUDE.md, "Build checks"). They report, they never fail the build.
#
# Standalone (source checks only, no build needed):  Rscript tools/book_checks.R
# tools/build_book.R sources this file: source checks run before rendering; the lifecycle check and the offline checks
# after the HTML render (bs4_book), the latter after tools/offline_book.R.
#
# 1. unnamed chunks       every chunk needs a unique label, also display-only (eval = FALSE) chunks
# 2. base-R reading       read.table() / read.csv() / read.csv2() / read.delim() / read.delim2() in code, outside the
#                         places where base R is the topic (BASE_R_READ_ALLOWED)
# 3. lifecycle warnings   deprecated / superseded / defunct warnings in the rendered HTML output
# 4. template drift       bookdown's bs4_book.html changed since templates/bs4_book.html was copied from it
# 5. offline html         a page or stylesheet loads something from the network (script, CSS, font, image, frame)
# 6. local links          a local link or resource in the HTML points to a file that is not in _book/
#
# Details go to logs/build-checks.txt, one summary line per check to logs/build-summary.txt.

# Where base-R reading is the topic (decision "Reading data = readr", 2026-12-11).
# file name -> level-2 section headings (regex) where it is allowed; NA = the whole file.
BASE_R_READ_ALLOWED <- list(
    "05-reading-writing-data.Rmd"         = "^Reading text files with base R",
    "93-appendix-base-wrangling.Rmd"      = NA
)
BASE_R_READ_PATTERN <- "\\bread\\.(table|csv2?|delim2?)\\("

book_sources <- function() list.files(".", pattern = "^(index|[0-9].*)\\.Rmd$")

# For each line: is it inside a fenced code block (chunk or display block), and which level-2 section is it in?
# Fences are tracked by length, so a ````markdown block with an R Markdown example inside counts as code as a whole.
scan_lines <- function(file) {
    x <- readLines(file, warn = FALSE)
    in_code <- logical(length(x)); section <- character(length(x))
    fence <- 0; sec <- ""
    for (i in seq_along(x)) {
        line <- x[i]
        if (fence == 0) {
            m <- regmatches(line, regexec("^\\s*(`{3,})", line))[[1]]
            if (length(m)) { fence <- nchar(m[2]); in_code[i] <- TRUE }
            else if (grepl("^## ", line)) sec <- sub("^## +", "", line)
        } else {
            in_code[i] <- TRUE
            if (grepl(sprintf("^\\s*`{%d,}\\s*$", fence), line)) fence <- 0
        }
        section[i] <- sec
    }
    data.frame(file = file, line = seq_along(x), text = x, in_code = in_code, section = section)
}

check_unnamed_chunks <- function(files = book_sources()) {
    hits <- character(0)
    for (f in files) {
        x <- readLines(f, warn = FALSE)
        i <- grep("^\\s*```\\{r[ ,}]", x)
        # unnamed: "{r}", "{r, ...}" or "{r option = ...}" (the first token after r is an option, not a label)
        unnamed <- i[grepl("^\\s*```\\{r\\s*(\\}|,|[A-Za-z0-9._]+\\s*=)", x[i])]
        hits <- c(hits, sprintf("%s:%d: %s", f, unnamed, trimws(x[unnamed])))
    }
    hits
}

check_base_r_reading <- function(files = book_sources()) {
    hits <- character(0)
    for (f in files) {
        d <- scan_lines(f)
        d <- d[d$in_code & grepl(BASE_R_READ_PATTERN, d$text), ]
        allowed <- BASE_R_READ_ALLOWED[[f]]
        if (!is.null(allowed)) {
            if (is.na(allowed)) next
            d <- d[!grepl(allowed, d$section), ]
        }
        hits <- c(hits, sprintf("%s:%d: %s", d$file, d$line, trimws(d$text)))
    }
    hits
}

# knitr output lines start with "## "; lifecycle messages contain one of these words.
check_lifecycle_html <- function(dir = "_book") {
    hits <- character(0)
    for (f in list.files(dir, pattern = "\\.html$", full.names = TRUE)) {
        x <- readLines(f, warn = FALSE)
        i <- grep("^(<pre><code>)?## .*(deprecated|superseded|defunct)", x, ignore.case = TRUE)
        hits <- c(hits, sprintf("%s:%d: %s", basename(f), i, trimws(gsub("<[^>]+>", "", x[i]))))
    }
    unique(hits)
}

# Offline book: no page may load a script, stylesheet, font, image or frame from the network.
# (Plain <a href="https://..."> links are fine: they are only followed when clicked.)
check_offline_html <- function(dir = "_book") {
    hits <- character(0)
    load_tag <- '<(script|link|img|iframe|source|video|audio|embed)\\b[^>]*\\b(src|href)="(https?:)?//[^"]+"'
    for (f in list.files(dir, pattern = "\\.html$", full.names = TRUE)) {
        x <- readLines(f, warn = FALSE)
        for (i in grep(load_tag, x)) {
            m <- regmatches(x[i], gregexpr(load_tag, x[i]))[[1]]
            hits <- c(hits, sprintf("%s:%d: %s", basename(f), i, m))
        }
    }
    for (f in list.files(dir, pattern = "\\.css$", recursive = TRUE, full.names = TRUE)) {
        x <- readLines(f, warn = FALSE)
        i <- grep("(url\\(\\s*['\"]?(https?:)?//|@import\\s+['\"]?(url\\()?\\s*['\"]?(https?:)?//)", x)
        hits <- c(hits, sprintf("%s:%d: %s", sub(paste0("^", dir, "/"), "", f), i, substr(trimws(x[i]), 1, 120)))
    }
    unique(hits)
}

# Every local link and resource (href/src that is not a URL, anchor, mailto: or data:) must exist in the book
# folder: catches a missing offline step (libs/vendor/), data files the Datasets appendix links to, lost images.
check_local_links <- function(dir = "_book") {
    hits <- character(0)
    for (f in list.files(dir, pattern = "\\.html$", full.names = TRUE)) {
        x <- paste(readLines(f, warn = FALSE), collapse = "\n")
        refs <- regmatches(x, gregexpr('\\b(src|href)="[^"]*"', x))[[1]]
        refs <- unique(sub('^[a-z]+="([^"]*)"$', "\\1", refs))
        refs <- refs[nzchar(refs) & !grepl("^(#|[a-zA-Z][a-zA-Z0-9+.-]*:|//)", refs)]
        targets <- utils::URLdecode(sub("[?#].*$", "", refs))
        missing <- refs[nzchar(targets) & !file.exists(file.path(dir, targets))]
        hits <- c(hits, if (length(missing)) sprintf("%s: %s", basename(f), missing))
    }
    hits
}

# templates/bs4_book.html is a copy of bookdown's template with offline changes (see its header). This hash is the
# bookdown template it was based on (bookdown 0.48); when bookdown's template differs, merge its changes into ours
# and update the hash.
TEMPLATE_UPSTREAM_SHA256 <- "8d8960e542f4aba7610755170604acb5f772c594b0f0273da94d9947769291e7"
check_template_drift <- function() {
    upstream <- system.file("templates", "bs4_book.html", package = "bookdown")
    got <- unname(tools::sha256sum(upstream))
    if (got == TEMPLATE_UPSTREAM_SHA256) character(0)
    else sprintf("bookdown %s has a changed bs4_book.html (%s): merge it into templates/bs4_book.html",
                 utils::packageVersion("bookdown"), upstream)
}

report_check <- function(name, hits, details = "logs/build-checks.txt", summary = "logs/build-summary.txt") {
    dir.create("logs", showWarnings = FALSE)
    stamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S")
    cat(sprintf("\n## %s  %s: %d finding(s)\n", stamp, name, length(hits)), file = details, append = TRUE)
    if (length(hits)) cat(paste0(hits, "\n"), sep = "", file = details, append = TRUE)
    msg <- sprintf("%s CHECK %-18s %s\n", stamp, name,
                   if (length(hits)) sprintf("%d finding(s), see %s", length(hits), details) else "OK")
    cat(msg); cat(msg, file = summary, append = TRUE)
    invisible(hits)
}

run_source_checks <- function() {
    report_check("unnamed-chunks", check_unnamed_chunks())
    report_check("base-r-reading", check_base_r_reading())
    report_check("template-drift", check_template_drift())
}

run_offline_checks <- function(dir = "_book") {
    report_check("offline-html", check_offline_html(dir))
    report_check("local-links", check_local_links(dir))
}

if (sys.nframe() == 0) run_source_checks()   # run as a script
