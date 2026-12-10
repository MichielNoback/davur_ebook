#!/bin/sh
# Build the book: HTML gitbook and epub, each in a fresh R session.
# renv is activated automatically by .Rprofile.
# For long or monitored builds use: tools/launch.sh build Rscript tools/build_book.R

set -ev

Rscript -e "bookdown::render_book('index.Rmd', 'bookdown::gitbook')"
Rscript -e "bookdown::render_book('index.Rmd', 'bookdown::epub_book')"
