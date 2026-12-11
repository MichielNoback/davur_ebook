# DAVuR ebook — project notes for Claude

## What this is
Bookdown sources of the ebook "Data Analysis and Visualization using R" (R + tidyverse course,
Life Science students, Hanze UAS). The rendered book is **also reference material during an
offline exam**, so: everything must work without internet (local data, local cheat sheets),
and findability (headings, summaries, reference tables) matters as much as didactics.

## Current project: revision for the next course round (started 2026-12-10)
Roadmap and findings: `REVISION_PLAN.md`. Per-chapter workflow, one chapter per step:

1. **Review** the chapter (correctness & currency, exam usability, didactics & flow, build hygiene).
2. **Suggestions**, with open choices put to the user as multiple-choice questions.
3. **Redesign** the chapter after agreement (and its exercises + solutions in ch. 18/19).
4. **Build check**: render (at least gitbook) via `tools/launch.sh build Rscript tools/build_book.R gitbook`
   and check `logs/build-summary.txt` plus warnings in the output.
5. **Commit**, update the status table below, report, then **halt** for the user's go-ahead.

## Resume here (last session 2026-12-11)
Steps "Data", "index + ch. 2", "ch. 3", "ch. 4 + new I/O chapter 04b", "ch. 5", "ch. 6", "ch. 7" and "ch. 10 + new 10b (dplyr)" are done
(REVISION_PLAN Log, 2026-12-11; shot list for new screenshots is there).
**Next:** review of ch. 8 (tidyr), step 1 of the chapter workflow; then ch. 9 (base R → appendix).

## Global decisions (fill in as they are made; apply to every chapter)
Decided 2026-12-10:
- **R version**: the current R release (user upgrades R on this Mac, then re-run `tools/setup_renv.sh` to relock).
  renv.lock relocked on R 4.6.2 (2026-12-10). Current CRAN tidyverse.
- **Pipe**: native `|>` everywhere; one short note on `%>%` so students recognise it.
- **Chapter order** of the wrangling block: dplyr → tidyr; base-R mangling (ch. 9) becomes an appendix (decided 2026-12-11).
  Re-confirmed 2026-12-11: tidy data + a first `pivot_longer()` are taught in ch. 5, so dplyr can come first;
  the tidyr chapter may use dplyr. Chapters are revised in this order (10, 8, 9).
- **EDA**: merge ch. 14 + 15 into one finished tidyverse EDA chapter.
- **Base-R plotting** (ch. 3): move to an appendix.
- **Solutions** (ch. 19): stay in the book, also in the exam version.
- **Output formats**: HTML gitbook is primary; epub is nice-to-have; drop PDF.
  Interactive elements: per-element switch via `show_table()` / `show_interactive()` (scripts/utils.R):
  DT/plotly in HTML, kable/static ggplot in epub. Never call `DT::datatable()` or print a widget directly.
- **Global setup**: `index.Rmd` chunk `global-setup` sources `scripts/utils.R`. `options(digits = 3)` starts
  in ch. 5 (ch. 2-4 keep R's default). Chapters must not set knitr options or digits themselves.
- **Reporting tool**: teach R Markdown; the toolbox chapter also discusses Quarto. The book itself stays bookdown.
- **File renumbering**: postponed until the whole chapter pass is finished (decided 2026-12-10).
Decided 2026-12-11:
- **Data files**: code always reads local `data/xxx` (never remote URLs). An appendix table lists every data file
  with a link to this repo's raw GitHub URL for downloading.
- **Quarto**: a short comparison box in the toolbox chapter plus an appendix "Migrating to Quarto".
- **Screenshots**: Claude writes a shot list per chapter; the user makes the new screenshots.
- **Data layout**: `data/` book data, `data/lectures/` lecture-only sets, `data-raw/` seeded generator + download scripts.
  Appendix "Datasets" lists every file (name, description, used in, download link). Details: REVISION_PLAN Log, "Data files audit".
- **Chapter frame**: every chapter starts with a learning-goals box (`::: info`, "In this chapter you will learn") and ends
  with a "Key points" section (`::: definitions`).
- **Code style**: tidyverse style guide (`1:5`, `TRUE`/`FALSE` never `T`/`F`, `<-`, snake_case, no `prompt = TRUE`),
  applied per chapter when it is revised.
- **Pipe**: first introduced at the end of ch. 3 (section `#pipe-intro`); later chapters may use it freely.
- **File I/O**: one chapter, `04b-reading-writing-data.Rmd` (`#data-io`): readr first, base R alongside, readxl, write,
  saveRDS, ggsave, project-relative paths. Ch. 6 no longer has I/O sections.
- **Plot panels**: patchwork (not gridExtra). ggplot basics incl. `labs()`, scales and themes live in ch. 5; ch. 12 = advanced.
- **Base R graphics**: appendix `92-appendix-base-graphics.Rmd` (`#base-graphics`), a trimmed reference.
- **Base R data wrangling**: ch. 9 becomes an appendix (apply family, split, aggregate, merge, subset) with a
  "dplyr ↔ base R" table. Only ch. 9 moves: base R needed by the main text stays (`[ ]`, `$`, `[[ ]]`,
  `read.table` next to readr, statistics functions).
- **Tidyverse currency**: use what modern workflows use (R4DS 2nd ed., current tidyverse docs), not the newest additions:
  no superseded/deprecated functions (`top_n`, `sample_n`, `*_if/_at/_all`, `transmute`, `recode`, `~ .x` lambdas,
  `...` in `across()`, `%>%` except one note); newest additions (e.g. dplyr 1.2 `recode_values()`) at most as a note.
  Check the build log for lifecycle warnings.
- **dplyr split**: ch. 10 "dplyr basics" + new `10b-…` "Combining and advanced dplyr" (decided 2026-12-11).

## Chapter status
| File | Chapter | Status |
|------|---------|--------|
| _(global)_ | Global setup (knitr setup, formats, cleanup) | **done 2026-12-10** |
| _(global)_ | Data step: local data, data-raw/ scripts, Datasets appendix | **done 2026-12-11** |
| index.Rmd | Getting started | **done 2026-12-11** (screenshots pending, see shot list) |
| 02-toolbox.Rmd | The toolbox | **done 2026-12-11** (screenshots pending, see shot list) |
| 03-R-basics.Rmd | Basic R | **done 2026-12-11** |
| 04-complex-datatypes.Rmd | Factors, lists & data frames | **done 2026-12-11** |
| 04b-reading-writing-data.Rmd | Reading and writing data (new) | **done 2026-12-11** |
| 05-ggplot-first.Rmd | ggplot2 basics | **done 2026-12-11** |
| 06-build-in-functions.Rmd | Statistics, sampling & other functions | **done 2026-12-11** |
| 07-flow-control-scripting.Rmd | Flow control & scripting | **done 2026-12-11** |
| 08-tidyr.Rmd | tidyr | not started |
| 09-data-mangling-base-r.Rmd | Base R data mangling (→ appendix) | not started |
| 10-data-mangling-dplyr.Rmd | dplyr basics | **done 2026-12-11** |
| 10b-dplyr-advanced.Rmd | Combining data and advanced dplyr (new) | **done 2026-12-11** |
| 11-regex-text-processing.Rmd | Regex & stringr | not started |
| 12-advanced-ggplot.Rmd | ggplot2 revisited | not started |
| 13-date-time.Rmd | Date-time | not started |
| 14-eda-1.Rmd | EDA I | not started |
| 15-eda-2.Rmd | EDA II | not started |
| 16-interactivity.Rmd | Interactivity | not started |
| 17-packages.Rmd | Packages (+ renv) | not started |
| 18-exercises_base.Rmd | Exercises | revised per chapter |
| 19-exercises_base-solutions.Rmd | Solutions | revised per chapter |
| 90-appendix-datasets.Rmd | Appendix: Datasets | **done 2026-12-11** |
| 91-appendix-quarto.Rmd | Appendix: Migrating to Quarto | **done 2026-12-11** |
| 92-appendix-base-graphics.Rmd | Appendix: Base R graphics | **done 2026-12-11** |

## Environment and tooling
- `renv` project library: run `renv::restore()` once; package list lives in `DESCRIPTION` (Imports, incl. the `tidyverse` meta-package),
  snapshot type "explicit". Add a package: add it to DESCRIPTION, `renv::install()`, `renv::snapshot()`.
- Long jobs (builds, installs) run detached: `tools/launch.sh [--stall-min N] [--slow-min N] <name> <cmd>`;
  watcher log in `logs/<name>.watch.log` (OK/SLOW/STALLED/FINISHED/ENDED). `logs/` is not committed.
- Build script `tools/build_book.R [format ...]` writes a per-chunk heartbeat and a per-format summary.
- Data: chapters read only `data/…`. New data file → row in `data/datasets_catalog.csv` (the appendix build checks it);
  downloaded/generated files come from `data-raw/*.R` (constants at the top; rerun deliberately).

## To revisit later
- **gfortran (noted 2026-12-10):** Fortran source builds will fail on this Mac. `~/.R/Makevars` sets
  `FLIBS = -L/usr/local/opt/gcc/lib` (Intel Homebrew path) while `gfortran` is Homebrew's arm64 one in
  `/opt/homebrew`. Fix: install CRAN's gfortran (https://mac.r-project.org/tools/) and remove the
  `FC`/`F77`/`FLIBS` lines from `~/.R/Makevars`. Not urgent while CRAN binaries exist for the current R.
  (The C++ problem was fixed on 2026-12-10 by renaming a stale `CommandLineTools/usr/include/c++` folder.)
