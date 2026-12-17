# DAVuR ebook — project notes for Claude

## What this is
Bookdown sources of the ebook "Data Analysis and Visualization using R" (R + tidyverse course,
Life Science students, Hanze UAS). The rendered book is **also reference material during an
offline exam**, so: everything must work without internet (local data, local cheat sheets),
and findability (headings, summaries, reference tables) matters as much as didactics.

## Current project: revision for the next course round (started 2026-12-10)
Roadmap and findings: `REVISION_PLAN.md`. Per-chapter workflow, one chapter per step:

1. **Review** the chapter (correctness & currency, exam usability, didactics & flow, build hygiene).
2. **Suggestions**, with open choices put to the user as multiple-choice questions. **Every move of a whole section**
   (to another chapter or place) is its own explicit question (decided 2026-12-14). Headings that should show in the
   bs4_book "On this page" TOC are `##` (e.g. reference tables such as `#shortcuts`).
3. **Redesign** the chapter after agreement (and its exercises + solutions in ch. 18/19).
4. **Build check**: render (at least the HTML) via `tools/launch.sh build Rscript tools/build_book.R bs4_book`
   and check `logs/build-summary.txt`, `logs/build-checks.txt` (for the chapter: no unnamed chunks, no base-R reading,
   no lifecycle warnings) plus warnings in the output.
5. **Commit**, update the status table below, report, then **halt** for the user's go-ahead.

## Resume here (last session 2026-12-17)
Done: the whole chapter pass (status table below; ch. 18/19 revised per chapter), file renumbering, floating menus
(`Rscript tools/check_layout.R`), body font size, figure annotation scan (policy: Global decisions 2026-12-15),
publishing (`tools/publish.sh`) and the **offline exam copy** (2026-12-17, both steps): the published site
(tag `publish-20261217-1038`) is offline-capable, and the exam zip is `dist/davur-book-20261217-1038.zip`
(made by `tools/publish.sh zip`, tested offline). Details: REVISION_PLAN Log, last two entries.
The user checked the exam zip (quick scan: OK). All chunks are named now (check unnamed-chunks OK).
**Planned by the user (2026-12-17): after the next deploy (publish + exam zip), address the examination: its style
and contents.** Ask at the start what exactly that covers (scope, materials) before planning.
Screenshots: all done (the last three became text, 2026-12-17). Changes since publish-20261217-1038 (ch. 2 text
instead of screenshots, ch. 3 `ls()`, the named solutions chunk) are in `main` but not yet on the site or in the
exam zip (next publish + zip).

## Global decisions (fill in as they are made; apply to every chapter)
Decided 2026-12-10:
- **R version**: the current R release (user upgrades R on this Mac, then re-run `tools/setup_renv.sh` to relock).
  renv.lock relocked on R 4.6.2 (2026-12-10). Current CRAN tidyverse.
- **Pipe**: native `|>` everywhere; one short note on `%>%` so students recognise it.
- **Chapter order** of the wrangling block: dplyr → tidyr; base-R mangling (ch. 9) becomes an appendix (decided 2026-12-11).
  Re-confirmed 2026-12-11: tidy data + a first `pivot_longer()` are taught in ch. 5, so dplyr can come first;
  the tidyr chapter may use dplyr. Chapters are revised in this order (10, 8, 9).
- **EDA**: ch. 14 + 15 merged into `15-eda.Rmd` (`#eda`), done 2026-12-14; no EDA exercises (decided).
- **Base-R plotting** (ch. 3): move to an appendix.
- **Solutions** (ch. 19): stay in the book, also in the exam version.
- **Output formats**: HTML is primary (theme: `bs4_book`, see 2026-12-14); epub is nice-to-have; drop PDF.
  Interactive elements: per-element switch via `show_table()` / `show_interactive()` (scripts/utils.R):
  DT/plotly in HTML, kable/static ggplot in epub. Never call `DT::datatable()` or print a widget directly.
- **Global setup**: `index.Rmd` chunk `global-setup` sources `scripts/utils.R`. `options(digits = 3)` starts
  in ch. 5 (ch. 2-4 keep R's default). Chapters must not set knitr options or digits themselves.
- **Reporting tool**: teach R Markdown; the toolbox chapter also discusses Quarto. The book itself stays bookdown.
- **File renumbering**: done 2026-12-15: file number = chapter number, names match the titles; appendices stay 90-93.
  Old → new names: REVISION_PLAN Log, 2026-12-15.
Decided 2026-12-11:
- **Data files**: code always reads local `data/xxx` (never remote URLs). An appendix table lists every data file:
  the file name links to the book's own copy (`_book/data/`, works offline; re-confirmed 2026-12-17), plus an
  "Online" column with this repo's raw GitHub URL.
- **Quarto**: a short comparison box in the toolbox chapter plus an appendix "Migrating to Quarto".
- **Screenshots**: Claude writes a shot list per chapter; the user makes the new screenshots. Where text can show the
  same (code, Markdown), use text instead: searchable in the exam (decided 2026-12-17).
- **Data layout**: `data/` book data, `data/lectures/` lecture-only sets, `data-raw/` seeded generator + download scripts.
  Appendix "Datasets" lists every file (name, description, used in, download link). Details: REVISION_PLAN Log, "Data files audit".
- **Chapter frame**: every chapter starts with a learning-goals box (`::: info`, "In this chapter you will learn") and ends
  with a "Key points" section (`::: definitions`).
- **Code style**: tidyverse style guide (`1:5`, `TRUE`/`FALSE` never `T`/`F`, `<-`, snake_case, no `prompt = TRUE`),
  applied per chapter when it is revised.
- **Pipe**: first introduced at the end of ch. 3 (section `#pipe-intro`); later chapters may use it freely.
- **File I/O**: one chapter, `05-reading-writing-data.Rmd` (`#data-io`): readr first, base R alongside, readxl, write,
  saveRDS, ggsave, project-relative paths. Ch. 6 no longer has I/O sections.
- **Plot panels**: patchwork (not gridExtra). gridExtra and ggbiplot are out of DESCRIPTION (EDA step, 2026-12-14). ggplot basics incl. `labs()`, scales and themes live in ch. 5; ch. 12 = advanced.
- **Base R graphics**: appendix `92-appendix-base-graphics.Rmd` (`#base-graphics`), a trimmed reference.
- **Base R data wrangling**: ch. 9 becomes appendix `93-appendix-base-wrangling.Rmd` (`#base-wrangling`; done 2026-12-14;
  its exercises and solutions live inside the appendix, not in ch. 18/19) (apply family, split, aggregate, merge, subset) with a
  "dplyr ↔ base R" table. Only ch. 9 moves: base R needed by the main text stays (`[ ]`, `$`, `[[ ]]`,
  `read.table` next to readr, statistics functions).
- **Tidyverse currency**: use what modern workflows use (R4DS 2nd ed., current tidyverse docs), not the newest additions:
  no superseded/deprecated functions (`top_n`, `sample_n`, `*_if/_at/_all`, `transmute`, `recode`, `~ .x` lambdas,
  `...` in `across()`, `%>%` except one note); newest additions (e.g. dplyr 1.2 `recode_values()`) at most as a note.
  Check the build log for lifecycle warnings.
- **dplyr split**: ch. 9 "dplyr basics" + ch. 10 "Combining and advanced dplyr" (decided 2026-12-11).
- **Reading data = readr** (decided 2026-12-11): all reading code students see uses readr (`read_csv()`, `read_csv2()`,
  `read_tsv()`, `read_delim()`). Exceptions: the base-R section of ch. 4b and the base-R appendix (ch. 9) + its
  exercises. Hidden helper chunks follow the rule too.
- **Chunk IDs**: every chunk gets a unique ID (also display-only `eval = FALSE` chunks).
- **Build checks** (built 2026-12-14, `tools/book_checks.R`, run by `tools/build_book.R`): reports unnamed chunks, base-R read calls outside the
  allowed files, and lifecycle (deprecation) warnings in `logs/build-summary.txt`; report only, never fail.
  Added 2026-12-17: template-drift, offline-html (nothing loaded from the network), local-links (every local link exists).

Decided 2026-12-14:
- **Exam delivery**: students open the HTML book as a **local folder / zip on the exam PCs** (`file://`). The rendered book
  must work fully offline: make search work under `file://` (bs4_book `fetch()`es `search.json`, which browsers block there),
  **bundle MathJax locally**, and no CDN scripts (e.g. fuse.js). Done **at the end, together with proposal K**
  (infrastructure), plus a build check "no http(s) script/CSS links in `_book/`" and a test in a browser via `file://`.
  Done 2026-12-17 (offline book, exam zip, republish), see Decided 2026-12-17.

- **Function arguments** (user's design choice): chapters teach only the most important arguments of a function;
  students are explicitly encouraged to read the documentation (`?fun`). Exercises may need an argument that is not
  taught, with a hint to look it up in the help page. No complete argument reviews.
- **HTML theme = `bs4_book`** (corrects the 2026-12-10 "gitbook primary" entry, which was based on my wrong reading that
  `bs4_book` was unused). The live site https://michielnoback.github.io/rbook/ (repo `MichielNoback/rbook`, built
  2024-03-25 with bookdown 0.29 + `bs4_book`) is a copy of a build of this repo. bs4_book also loads CDN scripts and
  `fetch()`es `search.json`, so the offline fix above applies to it too.
- **Publishing** (built and first used 2026-12-16; clone path `../rbook_site`, env `RBOOK_SITE_DIR`; branch `gh-pages` only; old page names 404, no redirects; every publish tagged `publish-YYYYMMDD-HHMM` in both repos for rollback): a sibling clone of the `rbook` repo and `tools/publish.sh`: clean build →
  `rsync --delete` of `_book/` into the clone (keeps `.git`, `.nojekyll`) → show the diff → commit/push only after the
  user confirms. The same clone is the source for the exam zip.

Decided 2026-12-17 (offline exam copy + proposal K):
- **Offline book**: one build serves both the website and the exam copy. Own template `templates/bs4_book.html`
  (bookdown's, with local paths; check `template-drift` warns when bookdown's changes); `tools/offline_book.R` after
  each bs4_book render copies pinned JS libs (SHA-256 checked, downloaded at build time into the git-ignored cache
  `.vendor-cache/`, env `DAVUR_VENDOR_CACHE`), Font Awesome from the R package and writes `search_index.js`.
  Math: MathJax 3 (tex-svg) locally. External function links (downlit) stay: they only work online.
- **Testing**: `tools/test_offline.R` (headless Chrome via `file://`, network off) + the user checks the zip by hand.
- **Exam zip**: `tools/publish.sh zip` → `dist/davur-book-<publish tag date>.zip` (git-ignored, env `DAVUR_DIST_DIR`):
  the committed, tagged site clone; unpacked and tested with `tools/test_offline.R`, removed if the test fails.
- **Docker**: the Dockerfile is removed (renv.lock suffices for a single maintainer); no CI (GitHub Actions).

Decided 2026-12-15:
- **Figures**: every standalone figure in the main text gets a `fig.cap` (not: build-up steps, reference charts,
  solution plots, htmlwidgets). Axes and legends show quantity + unit (main text and solutions); overlapping category
  labels: `guides(x = guide_axis(angle = 45))`; log ticks: `scales::label_number(drop0trailing = TRUE)`.

## Chapter status
| File | Chapter | Status |
|------|---------|--------|
| _(global)_ | Global setup (knitr setup, formats, cleanup) | **done 2026-12-10** |
| _(global)_ | Data step: local data, data-raw/ scripts, Datasets appendix | **done 2026-12-11** |
| index.Rmd | Getting started | **done 2026-12-11** |
| 02-toolbox.Rmd | The toolbox | **done 2026-12-11** (screenshots done 2026-12-17) |
| 03-basic-r.Rmd | Basic R | **done 2026-12-11** |
| 04-factors-lists-dataframes.Rmd | Factors, lists & data frames | **done 2026-12-11** |
| 05-reading-writing-data.Rmd | Reading and writing data (new) | **done 2026-12-11** |
| 06-ggplot2-basics.Rmd | ggplot2 basics | **done 2026-12-11** |
| 07-statistics-functions.Rmd | Statistics, sampling & other functions | **done 2026-12-11** |
| 08-flow-control.Rmd | Flow control & scripting | **done 2026-12-11** |
| 09-dplyr.Rmd | dplyr basics | **done 2026-12-11** |
| 10-dplyr-advanced.Rmd | Combining data and advanced dplyr (new) | **done 2026-12-11** |
| 11-tidyr.Rmd | Tidying data with tidyr | **done 2026-12-14** |
| 12-regex.Rmd | Text processing with stringr and regex | **done 2026-12-14** |
| 13-ggplot2-revisited.Rmd | ggplot2 revisited | **done 2026-12-14** |
| 14-date-time.Rmd | Date-time | **done 2026-12-14** |
| 15-eda.Rmd | Exploratory Data Analysis (merged old ch. 14 + 15) | **done 2026-12-14** |
| 16-interactivity.Rmd | Adding interactivity (+ example app `shiny/faithful-app/`) | **done 2026-12-15** |
| 17-packages-renv.Rmd | Packages and renv | **done 2026-12-15** |
| 18-exercises.Rmd | Exercises | revised per chapter |
| 19-solutions.Rmd | Solutions | revised per chapter |
| 90-appendix-datasets.Rmd | Appendix: Datasets | **done 2026-12-11** |
| 91-appendix-quarto.Rmd | Appendix: Migrating to Quarto | **done 2026-12-11** |
| 92-appendix-base-graphics.Rmd | Appendix: Base R graphics | **done 2026-12-11** |
| 93-appendix-base-wrangling.Rmd | Appendix: Base R data wrangling (was ch. 9; incl. its exercises + solutions) | **done 2026-12-14** |

## Environment and tooling
- `renv` project library: run `renv::restore()` once; package list lives in `DESCRIPTION` (Imports, incl. the `tidyverse` meta-package),
  snapshot type "explicit". Add a package: add it to DESCRIPTION, `renv::install()`, `renv::snapshot()`.
- Publishing: `tools/publish.sh prepare|commit|push|zip|status` (README "Publishing"); commit and push ask for "yes" and
  run only after the user's explicit OK.
- Long jobs (builds, installs) run detached: `tools/launch.sh [--stall-min N] [--slow-min N] <name> <cmd>`;
  watcher log in `logs/<name>.watch.log` (OK/SLOW/STALLED/FINISHED/ENDED). `logs/` is not committed.
- Build script `tools/build_book.R [format ...]` writes a per-chunk heartbeat and a per-format summary.
  Preview: open `_book/index.html` after an HTML (bs4_book) build (`_book/` is not committed; stale pages of renamed chapters may linger there).
- All chapters are knitted in **one R session** (no `new_session`), in the global environment: chunk labels must be
  unique book-wide, objects persist into later chapters, and built-in datasets must never be overwritten.
  `tools/build_book.R` runs inside `local()` and passes `envir = globalenv()`, so its own objects stay out of the
  book (before 2026-12-17 they showed in `ls()` output, and its `now()` masked `lubridate::now()`). Chapter order = file name order
  (file number = chapter number since 2026-12-15); exercise/solution sections in ch. 18/19 follow the chapter order.
- Quick check of one chapter without a full build: copy it to the scratchpad and `knitr::knit()` it with
  `opts_knit$set(root.dir = <repo>)`; delete the `figure/` folder that this leaves in the repo root.
- The HTML book needs `tools/offline_book.R` after rendering (build_book.R and _build.sh run it); a bare
  `render_book()` / RStudio Build gives a book without search and icons. Test: `Rscript tools/test_offline.R`.
- Tooling packages (`chromote`, `webshot2`, `usethis`, `devtools`, `testthat`) are installed in the project library but are
  not in DESCRIPTION/renv.lock: they only serve `tools/screenshots/` (generated screenshots, see README).
- Data: chapters read only `data/…`. New data file → row in `data/datasets_catalog.csv` (the appendix build checks it);
  downloaded/generated files come from `data-raw/*.R` (constants at the top; rerun deliberately).

## To revisit later
- **gfortran (noted 2026-12-10):** Fortran source builds will fail on this Mac. `~/.R/Makevars` sets
  `FLIBS = -L/usr/local/opt/gcc/lib` (Intel Homebrew path) while `gfortran` is Homebrew's arm64 one in
  `/opt/homebrew`. Fix: install CRAN's gfortran (https://mac.r-project.org/tools/) and remove the
  `FC`/`F77`/`FLIBS` lines from `~/.R/Makevars`. Not urgent while CRAN binaries exist for the current R.
  (The C++ problem was fixed on 2026-12-10 by renaming a stale `CommandLineTools/usr/include/c++` folder.)
