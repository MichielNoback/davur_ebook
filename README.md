# Data Analysis and Visualization using R (DAVuR) — ebook

Sources of the ebook that accompanies the DAVuR courses (R and the tidyverse for Life Science
students, Hanze University of Applied Sciences, Groningen). The rendered book is also used as
reference material during an offline exam.

The book is written in R Markdown and built with [bookdown](https://bookdown.org/).

## Contents

| File | Chapter |
|------|---------|
| `index.Rmd` | Getting started |
| `02-toolbox.Rmd` … `17-packages.Rmd` | Course chapters |
| `18-exercises_base.Rmd` | Exercises |
| `19-exercises_base-solutions.Rmd` | Exercise solutions |
| `data/`, `figures/`, `pics/`, `scripts/` | Datasets, images and helper scripts used by the chapters |

A revision for the 2027 course round is in progress; see [REVISION_PLAN.md](REVISION_PLAN.md).

## Requirements

- R (the version is recorded in `renv.lock`) and Pandoc (bundled with RStudio).
- [renv](https://rstudio.github.io/renv/): the project uses its own package library, so the book always
  builds with the same package versions.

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
    B --> G[_book/ gitbook HTML, interactive]
    B --> E[_book/DAVuR.epub, static]
```

The book is built as an HTML gitbook (primary; interactive tables and plots) and an epub
(static: interactive elements are replaced by plain tables and ggplot2 figures through the
helpers `show_table()` and `show_interactive()` in `scripts/utils.R`). There is no PDF version.

Quick build of both formats:

```sh
./_build.sh
```

Builds take several minutes. To run one detached, with progress monitoring, use:

```sh
tools/launch.sh build Rscript tools/build_book.R            # gitbook and epub_book
tools/launch.sh build Rscript tools/build_book.R gitbook    # HTML only
```

- `logs/build.log`: full render output
- `logs/build.heartbeat`: chunks done / total and the chunk in progress
- `logs/build.watch.log`: watcher status (OK / SLOW / STALLED / FINISHED / ENDED)
- `logs/build-summary.txt`: result and duration per format

The watcher stops a job that shows no progress and no CPU use for `--stall-min` minutes (default 10)
and warns when one chunk runs longer than `--slow-min` minutes (default 5).

With Docker (renv-locked packages, not yet tested):

```sh
docker build -t davur-ebook .
docker run --rm -v "$PWD/_book:/book/_book" davur-ebook
```

## License

See [LICENSE](LICENSE).

Copyright © Michiel Noback, Hanze University of Applied Sciences, Groningen, The Netherlands.
