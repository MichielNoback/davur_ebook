# Build checks for the book (CLAUDE.md, "Build checks"). They report, they never fail the build.
#
# Standalone (source checks only, no build needed):  Rscript tools/book_checks.R
# tools/build_book.R sources this file: source checks run before rendering, the lifecycle check after the HTML render.
#
# 1. unnamed chunks       every chunk needs a unique label, also display-only (eval = FALSE) chunks
# 2. base-R reading       read.table() / read.csv() / read.csv2() / read.delim() / read.delim2() in code, outside the
#                         places where base R is the topic (BASE_R_READ_ALLOWED)
# 3. lifecycle warnings   deprecated / superseded / defunct warnings in the rendered HTML output
#
# Details go to logs/build-checks.txt, one summary line per check to logs/build-summary.txt.

# Where base-R reading is the topic (decision "Reading data = readr", 2026-12-11).
# file name -> level-2 section headings (regex) where it is allowed; NA = the whole file.
BASE_R_READ_ALLOWED <- list(
    "04b-reading-writing-data.Rmd"        = "^Reading text files with base R",
    "09-data-mangling-base-r.Rmd"         = NA,
    "18-exercises_base.Rmd"               = "^Old school data mangling",
    "19-exercises_base-solutions.Rmd"     = "^Old school data mangling"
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
}

if (sys.nframe() == 0) run_source_checks()   # run as a script
