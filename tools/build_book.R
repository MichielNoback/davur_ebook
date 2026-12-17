# Build the book, one output format at a time, writing a heartbeat after every code chunk.
#
# Run detached:  tools/launch.sh build Rscript tools/build_book.R [--keep-going] [format ...]
#   format        bs4_book (the HTML book), epub_book, gitbook (default: bs4_book and epub_book, as in _build.sh)
#   --keep-going  render chunk errors into the output instead of stopping (error = TRUE),
#                 and list every failing chunk in logs/build-errors.txt. For audits only.
#   --skip=a,b    do not evaluate the chunks with these labels (e.g. known plot-time errors,
#                 which error = TRUE cannot catch). For audits only.
#
# Every format is rendered in a fresh R process, like _build.sh: chapters modify global
# objects (e.g. airquality in ch. 2), so a second render in the same session would break.
# Per-format results go to logs/build-summary.txt; a failing format does not stop the others.
# Build checks (tools/book_checks.R, report only): unnamed chunks and base-R reading before rendering, lifecycle
# warnings in the HTML after rendering bs4_book or gitbook. After bs4_book, tools/offline_book.R makes _book/ work
# offline (file://) and the offline checks run (no network loads, every local link exists).
# The child sets lifecycle_verbosity = "warning", so every use of a deprecated function warns (not only the first
# one in 8 hours).

# Everything runs inside local(): the book is rendered in the global environment (as a student's session would
# be; e.g. ch. 8 sources a script, which assigns there), so this script must not put its own objects there:
# ls() in ch. 3 ("workspace-demo") would list them.
local({
    args <- commandArgs(trailingOnly = TRUE)
    keep_going <- "--keep-going" %in% args
    skip_arg <- grep("^--skip=", args, value = TRUE)
    skip <- if (length(skip_arg)) strsplit(sub("^--skip=", "", skip_arg), ",")[[1]] else character(0)
    formats <- setdiff(args, c("--keep-going", skip_arg))
    if (!length(formats)) formats <- c("bs4_book", "epub_book")
    source("tools/book_checks.R", local = TRUE)
    source("tools/offline_book.R", local = TRUE)

    hb_file <- Sys.getenv("HEARTBEAT_FILE", "logs/build.heartbeat")
    dir.create("logs", showWarnings = FALSE)
    now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S")

    one_format <- Sys.getenv("BUILD_ONE_FORMAT")
    if (nzchar(one_format)) {
        # ---- child process: render a single format ----
        rmd <- list.files(".", pattern = "^(index|[0-9].*)\\.Rmd$")
        n_total <- sum(vapply(rmd, function(f) sum(grepl("^\\s*```\\{r", readLines(f, warn = FALSE))), 0))
        st <- new.env(); st$done <- 0; st$last_done <- now()
        write_hb <- function(item = "-", since = "-") {
            writeLines(sprintf("format=%s done=%d total=%d last_done=%s in_progress=%s since=%s",
                               one_format, st$done, n_total, st$last_done, item, since), hb_file)
        }
        knitr::knit_hooks$set(heartbeat = function(before, options) {
            if (before) write_hb(options$label, now())
            else { st$done <- st$done + 1; st$last_done <- now(); write_hb() }
            invisible(NULL)
        })
        knitr::opts_chunk$set(heartbeat = TRUE)
        if (keep_going) {
            errors_file <- "logs/build-errors.txt"
            knitr::knit_hooks$set(error = function(x, options) {
                cat(sprintf("[%s] chunk '%s': %s\n", one_format, options$label, trimws(x)),
                    file = errors_file, append = TRUE)
                paste0("\n```\n", x, "```\n")
            })
        }
        # Option hook runs per chunk, after rmarkdown has set its defaults (it resets error = FALSE).
        knitr::opts_hooks$set(heartbeat = function(options) {
            if (keep_going) options$error <- TRUE
            if (options$label %in% skip) options$eval <- FALSE
            options
        })
        options(lifecycle_verbosity = "warning")
        write_hb()
        ## envir: render_book() defaults to its caller's environment, which is this local() one.
        bookdown::render_book("index.Rmd", paste0("bookdown::", one_format), quiet = FALSE, envir = globalenv())
        cat(sprintf("CHUNKS_DONE %d %d\n", st$done, n_total))
        quit(status = 0)
    }

    # ---- parent process: one child per format ----
    cat(sprintf("%s build started; R %s; formats: %s%s\n", now(), getRversion(),
                paste(formats, collapse = ", "),
                paste0(if (keep_going) " (keep-going)", if (length(skip)) paste0(" (skip: ", paste(skip, collapse = ","), ")"))),
        file = "logs/build-summary.txt", append = TRUE)
    if (keep_going) unlink("logs/build-errors.txt")
    run_source_checks()

    for (fmt in formats) {
        t0 <- Sys.time()
        out <- tempfile()
        status <- system2("Rscript", c("tools/build_book.R", if (keep_going) "--keep-going", skip_arg),
                          env = paste0("BUILD_ONE_FORMAT=", fmt), stdout = out, stderr = out)
        lines <- readLines(out, warn = FALSE); writeLines(lines)   # pass through to the job log
        chunks <- sub("CHUNKS_DONE ", "", grep("^CHUNKS_DONE", lines, value = TRUE))
        res <- if (status == 0) "OK" else paste("FAILED:", paste(tail(grep("^(Error|Quitting)", lines, value = TRUE), 2), collapse = " | "))
        msg <- sprintf("%s %-10s %s (%.1f min%s)\n", now(), fmt, res,
                       as.numeric(difftime(Sys.time(), t0, units = "mins")),
                       if (length(chunks)) paste0(", chunks ", sub(" ", "/", chunks)) else "")
        cat(msg); cat(msg, file = "logs/build-summary.txt", append = TRUE)
        if (status == 0 && fmt %in% c("bs4_book", "gitbook")) report_check("lifecycle", check_lifecycle_html())
        if (status == 0 && fmt == "bs4_book") {
            ## Offline copy: local vendor libraries, Font Awesome and the search index (tools/offline_book.R).
            off <- tryCatch({ make_offline("_book"); "OK" }, error = function(e) paste("FAILED:", conditionMessage(e)))
            msg <- sprintf("%s %-10s %s\n", now(), "offline", off)
            cat(msg); cat(msg, file = "logs/build-summary.txt", append = TRUE)
            run_offline_checks("_book")
        }
    }
})
