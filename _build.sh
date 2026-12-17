#!/bin/sh
# Build the book: HTML (bs4_book) and epub, each in a fresh R session.
# renv is activated automatically by .Rprofile.
# For long or monitored builds use: tools/launch.sh build Rscript tools/build_book.R

set -ev

Rscript -e "bookdown::render_book('index.Rmd', 'bookdown::bs4_book')"
Rscript tools/offline_book.R   # local JS libraries + search index: without it the HTML book has no search or icons
Rscript -e "bookdown::render_book('index.Rmd', 'bookdown::epub_book')"
