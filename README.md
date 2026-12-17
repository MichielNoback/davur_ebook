# Data Analysis and Visualization using R (DAVuR) — ebook

Sources of the ebook that accompanies the DAVuR courses (R and the tidyverse for Life Science
students, Hanze University of Applied Sciences, Groningen). The rendered book is also used as
reference material during an offline exam.

The book is written in R Markdown and built with [bookdown](https://bookdown.org/).

## Contents

| File | Chapter |
|------|---------|
| `index.Rmd` | Getting started |
| `02-toolbox.Rmd` … `17-packages-renv.Rmd` | Course chapters; the file number is the chapter number |
| `18-exercises.Rmd` | Exercises |
| `19-solutions.Rmd` | Exercise solutions |
| `90-appendix-datasets.Rmd` | Appendix: all datasets, with download links |
| `91-appendix-quarto.Rmd` | Appendix: migrating from R Markdown to Quarto |
| `92-appendix-base-graphics.Rmd` | Appendix: base R graphics, a short reference |
| `93-appendix-base-wrangling.Rmd` | Appendix: base R data wrangling (apply family, split, merge, aggregate), a dplyr ↔ base R table, with exercises |
| `data/` | Data read by the chapters and exercises; `data/lectures/` holds lecture-only datasets |
| `data/datasets_catalog.csv` | Description of every data file; the Datasets appendix is built from it |
| `data-raw/` | R scripts that download or generate the data files (fixed sources and seeds) |
| `figures/`, `pics/`, `scripts/` | Images and helper scripts used by the chapters |
| `templates/bs4_book.html` | The HTML template: bookdown's `bs4_book` template made offline-capable (see "Offline book") |
| `tools/` | Build, check, test and publish scripts |

A revision for the 2027 course round is in progress; see [REVISION_PLAN.md](REVISION_PLAN.md).

## Requirements

- R (the version is recorded in `renv.lock`) and Pandoc (bundled with RStudio).
- [renv](https://rstudio.github.io/renv/): the project uses its own package library, so the book always
  builds with the same package versions.
- Internet for the first HTML build only: it downloads the pinned JavaScript libraries into `.vendor-cache/`
  (see "Offline book").

Reproducibility rests on `renv.lock` (package versions and the R version). There is no Docker image and no CI:
the book is built and published by hand with the scripts below.

## Setup

Clone the repository and restore the package library once:

```r
# in R, with the project folder as working directory (or open DAVuR.Rproj)
install.packages("renv")   # if not yet installed
renv::restore()
```

The `.Rprofile` activates renv automatically in every R session started in this folder.

### Adding or updating packages

`DESCRIPTION` (field `Imports`) is the list of packages the book needs; renv locks exactly those
(snapshot type "explicit").

```r
# add a package: first add it to Imports in DESCRIPTION, then
renv::install("newpackage")
renv::snapshot()

# update packages deliberately
renv::update()
renv::snapshot()
```

Commit `renv.lock` (and `DESCRIPTION`) after every change.

## Building the book

```mermaid
flowchart LR
    A[index.Rmd + chapter .Rmd files] --> B[bookdown::render_book]
    R[renv.lock / project library] --> B
    D[data/ figures/] --> B
    B --> G[_book/ HTML bs4_book, interactive]
    B --> C[logs/build-checks.txt]
    B --> E[_book/DAVuR.epub, static]
```

The book is built as an HTML book with the `bs4_book` theme (primary; interactive tables and plots) and an epub
(static: interactive elements are replaced by plain tables and ggplot2 figures through the
helpers `show_table()` and `show_interactive()` in `scripts/utils.R`). There is no PDF version.

Quick build of both formats:

```sh
./_build.sh
```

Builds take several minutes. To run one detached, with progress monitoring, use:

```sh
tools/launch.sh build Rscript tools/build_book.R            # bs4_book and epub_book
tools/launch.sh build Rscript tools/build_book.R bs4_book   # HTML only
```

- `logs/build.log`: full render output
- `logs/build.heartbeat`: chunks done / total and the chunk in progress
- `logs/build.watch.log`: watcher status (OK / SLOW / STALLED / FINISHED / ENDED)
- `logs/build-summary.txt`: result and duration per format, plus one line per build check
- `logs/build-checks.txt`: findings of the build checks (`tools/book_checks.R`): chunks without a label,
  base-R reading (`read.table()` etc.) outside the base-R sections, lifecycle (deprecation) warnings in the HTML,
  a changed bookdown template (template-drift), anything the HTML loads from the network (offline-html) and local
  links to files that are not in `_book/` (local-links). The checks only report; they never stop a build.
  Run the source checks alone with `Rscript tools/book_checks.R`.
- Layout check of the built HTML book: `Rscript tools/check_layout.R` (headless Chrome, every page of `_book/`):
  both menus must stay floating (sticky) and no widget, table or image may be wider than the text column.

### Offline book (exam copy)

The HTML book is also used during an offline exam, opened from a local folder (`file://`). So it loads nothing
from the internet:

- `templates/bs4_book.html` is bookdown's `bs4_book` template with local script paths instead of CDN links,
  MathJax 3 instead of MathJax 2 from a CDN, and a small shim that makes the search work under `file://`
  (browsers block `fetch()` of local files there). Its header lists the changes. When bookdown's own template
  changes, the build check `template-drift` says so: merge the change into the copy and update the hash in
  `tools/book_checks.R`.
- `tools/offline_book.R` runs after every bs4_book render (`tools/build_book.R` and `_build.sh` call it). It copies
  the JavaScript libraries (clipboard, fuse, autocomplete, mark: the versions bookdown uses; MathJax 3.2.2) into
  `_book/libs/vendor/`, Font Awesome from the R package `fontawesome` into `_book/libs/fontawesome/`, and writes
  `_book/search_index.js` from `search.json`. The libraries are downloaded once into `.vendor-cache/` (git-ignored;
  override with the environment variable `DAVUR_VENDOR_CACHE`) and checked against pinned SHA-256 hashes; after
  that a build needs no internet. A render without this step (e.g. RStudio's Build button) gives an HTML book
  without search and icons.
- `Rscript tools/test_offline.R [book dir]` opens every page via `file://` in headless Chrome with the network off
  and checks: no network requests, no JavaScript errors, libraries and Font Awesome loaded, formulas rendered by
  MathJax, search gives results. Result in `logs/test-offline.txt`.

Function names in code link to their online documentation (rdrr.io, tidyverse.org); those links only work online.
The file names in the Datasets appendix link to the book's own copy in `_book/data/`, so they also work offline.

The watcher stops a job that shows no progress and no CPU use for `--stall-min` minutes (default 10)
and warns when one chunk runs longer than `--slow-min` minutes (default 5).

### Publishing

The HTML book is published to GitHub Pages: repo `MichielNoback/rbook`, branch `gh-pages`
(<https://michielnoback.github.io/rbook/>), from a local clone next to this repo (`../rbook_site`, override with the
environment variable `RBOOK_SITE_DIR`).

```mermaid
flowchart LR
    A[committed source] --> B["prepare: clean build (bs4_book)"]
    B --> C["rsync --delete _book/ into the clone"]
    C --> D[change summary + preview]
    D -->|"yes"| E["commit: commit + tag publish-YYYYMMDD-HHMM in both repos"]
    E -->|"yes"| F["push: gh-pages + tags"]
    E --> Z["zip: dist/davur-book-YYYYMMDD-HHMM.zip, tested offline"]
```

```sh
tools/publish.sh prepare   # clean build, copy into the clone, show added/removed/changed files
tools/publish.sh commit    # asks for "yes"; tags the site commit and the source commit
tools/publish.sh push      # asks for "yes"; pushes gh-pages and the tags
tools/publish.sh zip       # exam copy of the committed site, see below
tools/publish.sh status    # state of the clone and the publish tags
```

`prepare` refuses to run with uncommitted changes, so every tag names the exact source of a published build.
Rollback: in the clone, `git reset --hard <earlier publish tag>` and push `gh-pages` with `--force-with-lease`.
The first scripted publish tags the old (2024) site as `site-before-<tag>`.

**Exam copy.** `tools/publish.sh zip` packs the committed site (exactly the tagged publish) into
`dist/davur-book-<YYYYMMDD-HHMM>.zip` (git-ignored; override the folder with `DAVUR_DIST_DIR`). The zip unpacks to one
folder `davur-book-<YYYYMMDD-HHMM>/`; students open its `index.html` in a browser, no internet needed. The command
unpacks the zip into a temporary folder and runs `tools/test_offline.R` on it; a zip that fails the test is removed.

### Generated screenshots

Some screenshots are made with a headless Chrome instead of by hand. The tools are not in `renv.lock` (they are not
needed to build the book); install them with `renv::install(c("chromote", "usethis", "devtools", "testthat"))`.
Google Chrome must be installed. Run the scripts from the repository root:

```sh
Rscript tools/screenshots/make_shiny_screenshots.R     # ch. "Adding interactivity": shiny_example_1/2.png, shiny_faithful_app.png
Rscript tools/screenshots/make_package_screenshots.R   # ch. "Packages and renv": growth_data_help.png
```

The Shiny script runs the Shiny documents in `tools/screenshots/` and the example app `shiny/faithful-app/`. The package
script builds the chapter's demo package in a temporary folder, runs `devtools::check()` and `test()` (the chapter shows
their output) and photographs the help page. Both contain a copy of the chapter code: after changing that code in a
chapter, update the copy and rerun the script.

## Data

The book never reads data from the internet: every file is in `data/`, so the book also builds and works offline.
A new or changed data file needs a row in `data/datasets_catalog.csv`; the build stops when the catalog names a
file that does not exist, and warns about files that are missing from the catalog.

Downloaded and generated files are made by the scripts in `data-raw/` (run them from the project root,
e.g. `Rscript data-raw/global_temperature.R`). Their sources, year ranges and random seeds are constants at the
top of each script; change them only deliberately, rerun the script and rebuild the book.

```mermaid
flowchart LR
    W[public sources: NASA, NOAA, WHO, World Bank, UniProt, NCBI] --> R[data-raw/*.R]
    G[seeded generators] --> R
    R --> D[data/ and data/lectures/]
    C[data/datasets_catalog.csv] --> A[Datasets appendix]
    D --> B[book chapters and exercises]
    D --> A
```

## License

See [LICENSE](LICENSE).

Copyright © Michiel Noback, Hanze University of Applied Sciences, Groningen, The Netherlands.
