# Revision plan — DAVuR ebook (course round 2027)

Result of step 1: the whole book skimmed (all 19 source files read in full), assets and build checked.
Review focus: **correctness & currency**, **exam usability** (the book is the reference during an
offline exam), **didactics & flow**, **build hygiene**.

Contents: 1. Main findings · 2. Proposed high-level changes · 3. Open decisions ·
4. Per-chapter findings · 5. Build hygiene · 6. Baseline build · 7. renv · 8. Order of the chapter pass

---

## 1. Main findings

1. **It is out of date for the current tidyverse.** About 55 uses of deprecated or superseded APIs:
   `stat()`/`..density..` → `after_stat()`; `aes_string()` → `.data[[ ]]`; `gather()`;
   `top_n()`, `sample_n()/sample_frac()`, `select_if()`, `summarize_if/_at/_all()`, `recode()`,
   `transmute()`, `one_of()`; `size=` for lines → `linewidth=`; `separate()` → `separate_wider_*()`.
   The native pipe `|>`, `.by =`, `case_when()`, `join_by()` and `slice_max()` are missing. The installed ggplot2 is 4.0.1, a major release.
2. **Things are broken or unfinished in places a student will notice during the exam.**
   - The cheat-sheet links to `graphics/…pdf` (dplyr, stringr, lubridate) point to a folder that does not exist.
   - Ch. 11 refers to `data/hit_proteins.txt`, which does not exist.
   - Ch. 15 has "TO BE DONE" sections (contingency table, k-means, hierarchical clustering) and a chunk header broken across lines.
   - Ch. 16 has an empty link `[here]()`.
3. **The book is not self-contained offline.** Chapters 14 and 19 read data from GitHub *while the book is built*. Exercises point to external repos and the old course site `michielnoback.github.io/bincourses`. Ch. 19 even writes to `../urine.csv`, outside the repo.
4. **Factual errors**, a selection:
   - "factor" is listed as an atomic type (ch. 3).
   - `read.table` is said to import "as factor" (not true since R 4.0).
   - Boxplot whiskers are described as min/max, and outliers as "1.5·IQR from the median" (ch. 5).
   - `geom_freqpoly` is called a density plot.
   - `write.table` is said to be comma-separated by default.
   - `drop_na` is attributed to dplyr.
   - The circle "surface" is given as 4πr² (that is a sphere).
   - The rowwise example `mean(a, b, c)` is wrong.
   - The "z-score" uses `abs()`.
   - "Dependent or explanatory" variable is used as if the two terms meant the same thing.
   - The percentage of smokers is computed upside down (ch. 15).
   - Solution bugs: `my_max` ignores its argument, `my_mean` mishandles NA, `elapsed_time` wraps after 24 h, and the Prosite regex contains a stray space.
5. **There are leftovers from older formats.** Mentions of "slides", "presentation", "next course", "DAVuR1" and "the next chapter" that point to an earlier chapter. Ch. 15 has its own YAML header. Chapters 16 and 17 have setup chunks *before* their `#` heading, so those chunks land in the previous chapter.
6. **The infrastructure is the bookdown-demo template.**
   - `README.md`, `.travis.yml`, `_deploy.sh` (with Yihui's git identity) and `_publish.R` all come from the template.
   - `_output.yml` has an "edit" link to `rstudio/bookdown-demo`, and `index.Rmd` has `github-repo: rstudio/bookdown-demo`.
   - The `Dockerfile` uses an outdated Alpine image.
7. **Every chapter's setup chunk calls `knitr::opts_knit$set(cache=, tidy=…)`.** Those are *chunk* options, so the call does nothing. It is copied into 15 files.

## 2. Proposed high-level changes

| # | Change | Rationale |
|---|--------|-----------|
| A | **New chapter "Reading and writing data"**, made from `read.table` in ch. 4 and write/save/`png` in ch. 6, plus `readr::read_csv`, `readxl`, `saveRDS` and `ggsave` | File I/O is now split over ch. 4 and ch. 6. readr is used in the exercises and EDA but never taught. `ggsave()` is missing. |
| B | **Move the base-R plotting section of ch. 3 to an appendix** ("Base R graphics, reference") | The book itself calls it deprecated. It is ~300 lines in the most important beginner chapter. |
| C | **Reorder the data-wrangling block: dplyr (10) before tidyr (8), base-R mangling (9) last or as an appendix** | tidyr uses tibbles, regex and the pipe before they are introduced. The pipe appears in ch. 5, 9 and 12 before ch. 10 explains it. |
| D | **Introduce the pipe early** (end of ch. 3 or start of ch. 5) and use one pipe style throughout | Consistency; the exam reader looks up syntax. |
| E | **Rework dplyr (10) for the current API**: `case_when`/`if_else`, all join types with `join_by`, `.by`, `slice_*`, `across` with `\(x)`, and drop superseded verbs | dplyr is the core of the course and has changed the most. |
| F | **Merge EDA I and II (14, 15) into one finished EDA chapter**, or finish ch. 15 and cut PCA/clustering | Ch. 15 is unfinished. The split "base R vs tidyverse EDA" is weak, and both are long. |
| G | **Extend ch. 17 to "Packages and reproducible projects"** with renv and RStudio projects (`here`, no `setwd`) | Your renv request. Ch. 6 still recommends `setwd()`. |
| H | **New appendix "Quick reference" for the exam**: local cheat sheets (`cheatsheets/` folder), one function-overview table per topic, a regex syntax table, a ggplot geom/scale/theme table and a "common errors" list | Findability during the offline exam; removes the broken cheat-sheet links. |
| I | **Revise exercises (18) and solutions (19) with their chapters** and align the section numbering. Add date-time and EDA exercise sections, make all data local and fix the solution bugs. | Exercises now drift from the chapters (e.g. bacterial growth sits under "ggplot2 revisited" in 18 but under "date-time" in 19). |
| J | **Make ch. 16 (interactivity) HTML-only**: plotly is evaluated only in HTML output and shown as a screenshot in PDF/epub | plotly/DT break PDF/epub builds. |
| K | **Replace the infrastructure**: real README, GitHub Actions (or none) instead of Travis, a Docker image with `renv::restore()`, and delete the demo scripts | Hygiene; the current files are dead or misleading. |
| L | **Per-chapter standard parts**: learning goals at the top, a short "Summary / key functions" box at the end, one global knitr setup in `index.Rmd` instead of 15 copies | Exam usability and consistency. |

Not proposed: removing chapters 16 (interactivity) or 17 (packages). They are optional material
but cheap to keep, once ch. 16 no longer breaks the PDF.

## 3. Open decisions

**Decided on 2026-12-10** (recorded in CLAUDE.md):
1. Order: dplyr → tidyr → base-R mangling.
2. Pipe: `|>`.
3. Base plotting: appendix.
4. EDA: merge 14+15.
5. Solutions: keep in the book.
6. Teach R Markdown and discuss Quarto in the toolbox chapter.
7. Formats: HTML is primary, epub nice-to-have, no PDF.
8. R version: current release.
9. File renumbering: still open.

Original questions:

1. Chapter order: accept C (dplyr → tidyr → base-R mangling last) or keep the current order?
2. Pipe style: native `|>`, or keep `%>%`?
3. Base-R plotting: move to an appendix (B), or delete?
4. EDA: merge 14+15 (F), or finish ch. 15 as is?
5. Solutions in the exam version of the book: keep, hide, or build an exam variant without ch. 19?
6. R Markdown vs Quarto: the *text* teaches R Markdown. Teach Quarto instead? Migrating the book itself to a Quarto book is a separate, larger decision; recommendation: keep bookdown this round.
7. Output formats: are PDF and epub still needed, or only the HTML gitbook?
8. R version: renv is locked on this machine's R 4.4.3. Should the book target the R version the students will install (probably R 4.6)?
9. File names: renumber the files so they match the rendered chapter numbers? The book has no `01-` file.

## 4. Per-chapter findings

**index.Rmd — Getting started.**
- Metadata is wrong: `github-repo: rstudio/bookdown-demo`, a typo in the description ("Technolog") and a missing ")".
- The shortcuts are Windows-only; Mac keys are missing.
- `write_bib()` rewrites `packages.bib` on every build.
- Good place for the global knitr setup and a "how to use this book in the exam" section.

**02 Toolbox.**
- Typos: "tool a clerk", "with with".
- The phrase "such as this one!" is left over from slides.
- Links: the Kaggle wine link, `rstudio.com` URLs (now posit.co) and data links into the old `davur1` repo.
- The polar plot is duplicated in ch. 12.
- RStudio screenshots are probably outdated.
- R Markdown vs Quarto: see open decision 6.

**03 Basic R** (823 lines).
- Title typo "fuctions".
- The table of atomic types includes factor and lacks complex/raw.
- The logical examples are written as `true`/`false`.
- `^` is called a unary operator.
- `floor()` is said to equal `%/%` (not for negative numbers).
- A dangling sentence: "If you want a more detailed".
- The base-plotting half is marked optional and deprecated → proposal B.
- No pipe yet → proposal D.

**04 Complex datatypes & file reading.**
- The setup chunk is labelled `ch-03`.
- Factors are called "one of the five base types".
- `read.table` is said to give factors (wrong since R 4.0).
- "A dataframe is NOT a list": `typeof()` *is* list, so this is misleading.
- The file-reading half belongs in the new I/O chapter (A).
- The `subset()` section is marked optional.

**05 ggplot2 basics.**
- Typo: "dose10mg and dose10mg".
- `stat()` is deprecated.
- The boxplot definition is wrong (whiskers, outliers).
- `geom_freqpoly` is called a density plot.
- `facet_wrap(. ~ x)` should be `~ x`.
- The beaver example has a bug (`b2_start` uses `beaver1`).
- `%>%` is used before it is introduced.
- `gridExtra` should become `patchwork`.
- `DT::datatable` breaks the PDF.
- The quotes cite "Wickham 2010/2012" without bib entries.

**06 Built-in functions.**
- Title: "Build-in".
- Typos: "interquantile", "inclusi".
- The `pnorm` explanation is confusing.
- `drop_na` is attributed to dplyr.
- `write.table` is said to be comma-separated by default.
- `setwd()` is recommended.
- `save()` vs `saveRDS()`.
- `ggsave()` is missing.
- The ggplot-to-png example is the source of the stray `myplot.png`.

**07 Flow control & scripting.**
- "Next presentation" is left over from slides, and a bullet starts with `_`.
- Java-style terminology ("method body", "`return()` is a method call").
- Says functions can return only one value.
- The style-guide link is old (`adv-r.had.co.nz`); use style.tidyverse.org.
- `&&` vs `&` is not explained.
- The `switch()` mention is fine.
- A good spot for the apply family (bridge to ch. 9) or `purrr::map` (decision).

**08 tidyr.**
- The WHO link is likely dead.
- The text says `"(T.).(…)"` but the code uses `"(T.)_(…)"`.
- "In a later presentation".
- `separate()` is superseded.
- `complete()`, `fill()`, `nest()` and `separate_wider_*` are missing.
- Uses tibble and regex before they are introduced (proposal C).

**09 Base R data mangling.**
- "for loops are highly discouraged because inefficient" is outdated.
- Headings are missing `{-}`.
- Typo `mean_weigth`.
- Refers to "dplyr functions discussed below" (they are in another chapter).
- The content is good reference material → move after dplyr or to an appendix.

**10 dplyr** (1010 lines; the biggest update).
- Superseded functions: `top_n`, `sample_*`, `select_if`, `summarize_if`, `recode*`, `transmute`, `one_of`.
- The made-up `tibble::list()`.
- The `rowwise` example `mean(a, b, c)` is a bug, plus the typo "Lenght".
- `my_z` uses `abs()`.
- Text and code differ in the `if_any` example (60 vs 62).
- The tibble "Recycling" paragraph ends mid-sentence.
- Only `full_join` is covered.
- `case_when`, `.by`, `|>` and `slice_*` are missing.
- The cheat-sheet link is broken.

**11 Regex & stringr.**
- "Last presentation in the tidyverse series" and "DAVuR1" are leftovers.
- `data/hit_proteins.txt` is missing.
- `{ ,n}` is written with a space.
- "Anchoring" is explained before the example that motivates it.
- Escaping (`\\.`, `fixed()`) is missing, and so are `str_match`/`str_replace` with groups (they appear only in the exercises).
- Cheat-sheet link is broken.

**12 ggplot2 revisited.**
- `aes_string` and `!!sym()` should become `.data[[ ]]`. The closing summary ("use aes_string … do.call") contradicts the code.
- `par(mfrow)` is used with ggplot.
- `gather()`.
- `size=` should be `linewidth=` in `element_line`/`element_rect`.
- "geom_rectangle" does not exist.
- The STHDA link.
- `kableExtra` and `DT` are loaded but not used.
- "Next chapter" points back to tidyr.
- The PTSD case study is good; keep it.

**13 Date-time.**
- "quite an expensive package" (should be "extensive").
- The cheat-sheet link is broken.
- The variable name `ts` masks `stats::ts`.
- `mutate(date = dmy(ts$date))` uses `$` inside `mutate`.
- The setup chunk is labelled `setup-stringr`.
- Durations, periods and intervals are skipped; the bacterial-growth exercise needs them.

**14 EDA I.**
- Text says "8 attributes" in one place and "9 attributes" in another.
- "dependent or explanatory".
- A stray "The ".
- The R² claim is not computed.
- Base-R boxplot loop.
- Download at build time (a local copy exists).

**15 EDA II.**
- Its own YAML header.
- Unfinished sections (TODO, empty k-means/clustering).
- The chunk header `{r \nmap…}` is broken, and so is the text "A **_\nmap_**" (should be "heatmap").
- The percentage of smokers is wrong.
- The inline code typo `{r nrow(data)}`.
- `gather`, `summarise_at`, `select(selection)` (needs `all_of`).
- The `dummies` package is archived.
- `ggbiplot` is installed from GitHub (now on CRAN).
- The xor example has no seed.

**16 Interactivity.**
- The setup chunk sits before the heading.
- `..density..`.
- Empty link, and the unfinished sentence "(instead of )".
- plotly breaks PDF/epub (J).

**17 Packages.**
- The setup chunk sits before the heading.
- "but one of them your own" (should be "none of them").
- The text mentions an `@export` tag that the code does not show.
- `ggplot::` typo.
- tidyr is listed in Imports but only used in `data-raw`.
- `*.Rproj` in `.gitignore`.
- `testthat` and `devtools::check()` are missing.
- Add renv here (G).

**18/19 Exercises & solutions.**
- The download link points to `17-exercises_base.Rmd`, and the YAML says "DAVuR1".
- `cut()` on USArrests is duplicated.
- The wealth exercise has `"c"` twice and its probabilities sum to 1.45.
- The circle area formula is wrong.
- The `interquantile_range` signature differs between exercise and solution (`higher = 100` vs `upper = 1`).
- The chunk header typo `{rlowry-…}`.
- Network reads at build time.
- Solution bugs (see §1).
- No exercises for date-time, EDA, interactivity or packages.
- The Quick-R and old course-site links.

## 5. Build hygiene

- **Stray tracked files:** `myplot.png`, `now.json`, `.travis.yml`, `_deploy.sh`, `_publish.R`, `toc.css` (only used by `_publish.R`).
- **Unused assets:** `data/ChickWeight_weight_gain.Rdata`, `data/gene_expression_data.txt`,
  `data/rubellacasesbycountrybymonth.csv` (the tidyr text mentions rubella but never uses it),
  `pics/64px-*.png`, `scripts/ggplot2_volcano.R`, `scripts/plot_with_marginal_histograms.R`.
  `data/ambiguity-codes.Rmd` is the source of the linked `.html`; keep it.
- **Missing assets:** `graphics/` (3 cheat sheets) and `data/hit_proteins.txt`.
- **Network dependencies at build time:** ch. 14 (yeast, guarded by a local copy) and ch. 19
  (diauxic, global temperature ×2, whale selenium, urine, pigs, population).
  Proposal: copy all course datasets into `data/` and read them locally.
- **`_output.yml`:** the edit link points to bookdown-demo, the `bs4_book` entry is unused and epub is listed as a download.

## 6. Baseline build

Built on 2026-12-10 with R 4.4.3 and the renv-locked packages (ggplot2 4.0.1, dplyr 1.1.4, tidyr 1.3.1).
I used `tools/build_book.R --keep-going --skip=ggbiplot,pca2`, so all chunks were evaluated and errors were collected.

| Format | Result |
|--------|--------|
| gitbook | **Fails** in a normal build at chunk `ggbiplot` (ch. 15). With the two ggbiplot chunks skipped and errors kept, it renders fully (647/649 chunks) in about 2 minutes. |
| pdf_book | **Fails**: "Functions that produce HTML output found in document targeting latex output" (`DT::datatable` in ch. 5, plotly in ch. 16). |
| epub_book | **Fails**: same cause, for epub3. |

The previous build of `_book/` is therefore not reproducible with current packages.

Unintended errors (deliberate `error = TRUE` demonstrations not counted):
- `ggbiplot` / `pca2` (ch. 15): `could not find function "check_number_decimal"`. ggbiplot 0.6.5 is incompatible with ggplot2 4.x. It happens at print time, so `error = TRUE` does not catch it.
- `read-remote-file-1` (ch. 19): the whale-selenium URL in the old `davur1` repo returns **404**. The exercise in ch. 18 points students to the same dead URL.

Deprecation warnings that show up in the rendered book (lifecycle prints each once per 8 hours, so this list is a lower bound):
- dplyr `group_keys(...)` (ch. 10)
- tidyselect external vector in `select()` (ch. 15)
- `..density..` (ch. 19)
- `stat()` (ch. 5)
- `size` → `linewidth` in `element_line`, `element_rect` and line geoms (ch. 12)

Side notes:
- The `_book/` folder holds stale pages from older builds (e.g. `basic-r---coding.html`); clean it before publishing.
- Rendering several formats in one R session breaks, because ch. 2 overwrites `airquality$Month` in the global environment. `_build.sh` (one `Rscript` per format) and `tools/build_book.R` avoid this. The chapter should not modify built-in datasets.

### Rebuild on R 4.6.2 (2026-12-10, after the relock)

Relocked with R 4.6.2: ggplot2 4.0.5, dplyr **1.2.1**, tidyr 1.3.2, bookdown 0.48, ggbiplot 0.6.5.

| Format | Result |
|--------|--------|
| gitbook | **Fails** in a normal build at `group-keys` (ch. 10): dplyr 1.2 turned the deprecated `group_keys(...)` into an error. In audit mode it renders fully (0.7 min). |
| epub_book | **Fails**: HTML widgets (`DT`, plotly), as before. |

Changes compared to the R 4.4.3 baseline:
- The `ggbiplot` error is **gone**: the book's code runs with ggplot2 4.0.5. The other ch. 15 issues remain.
- **New breaking error:** `group_keys(sex, Dose)` in ch. 10 must become `group_by(sex, Dose) |> group_keys()`.
- Unchanged: the whale-selenium URL returns 404 (ch. 19); deprecation warnings for `stat()`, `..density..`,
  `size` → `linewidth` and external vectors in `select()`.

## 7. renv (project-local package library)

- Set up in this step: `renv.lock`, `.Rprofile` and `renv/` are committed; the library itself is ignored.
- `DESCRIPTION` is now the dependency manifest (Imports). Snapshot type "explicit" locks exactly those packages.
- Setup notes for this machine: compiling packages from source fails (C++ headers missing in the Xcode
  Command Line Tools: `'cstring' file not found`), and CRAN builds no binaries of the newest versions for R 4.4.
  `tools/setup_renv.sh` therefore reuses the user library (`renv::hydrate`) and installs missing packages as binaries.
  Reinstalling the Command Line Tools (`xcode-select --install`) would fix source builds.
- **Dockerfile:** `conoria/alpine-r-bookdown` does not know renv. Proposal: `rocker/r-ver:<R version>`,
  copy `renv.lock`, run `renv::restore()`, then render. Not applied yet (proposal K).
- **`_build.sh`:** works unchanged, because `.Rprofile` activates renv for every `Rscript`.
  For long builds use `tools/launch.sh build Rscript tools/build_book.R`.
- **Teaching renv** (ch. 17, proposal G): why a project library; `renv::init()`, `install()`, `snapshot()`,
  `restore()`, `status()`; what to commit; the link with RStudio projects. One exercise: clone a project and restore it.

## 8. Order of the chapter-by-chapter pass

0. Global setup (one global knitr setup in `index.Rmd`, `_output.yml`, README, cleanup of stray files), then the decisions from §3.
1. index → 02 → 03 → 04 (+ new I/O chapter, A) → 05 → 06 → 07 → the data-wrangling block in the agreed order
   → 11 → 12 → 13 → EDA → 16 → 17 (+ renv) → appendices (base plotting, quick reference).
2. Exercises and solutions are revised **together with their chapter**, not at the end.

---

## Log

### 2026-12-10 — Global setup (step 0 of the chapter pass) — done
- One global setup chunk in `index.Rmd` (sources `scripts/utils.R`; `packages.bib` is only rewritten when its contents change).
  Removed the no-op `knitr::opts_knit$set(cache, tidy)` from 14 chapters and the repeated `options(digits = 3)`.
  `digits = 3` is now set once at the start of ch. 5, so the rendered output of every chapter is unchanged.
  This was verified by diffing the rendered text before and after.
- Chapter tops fixed: ch. 15 lost its stray YAML header; the setup chunks of ch. 16 and 17 no longer sit above the chapter heading.
- Formats: `_output.yml` has HTML gitbook + epub; PDF and `bs4_book` are removed, and the edit link points to `MichielNoback/davur_ebook`.
  Interactive elements use `show_table()` / `show_interactive()`, which check whether the output is a web page
  (`knitr::is_html_output()` counts epub as HTML, so epub is excluded explicitly).
- Compatibility fixes needed for a clean build: ch. 10 `group_keys(...)` → `group_by(...) %>% group_keys()` (defunct in dplyr 1.2);
  ch. 19 reads the local `data/whale_selenium.txt`; the exercise text in ch. 18 links to this repo instead of the dead `davur1` URL.
- Removed: `.travis.yml`, `_deploy.sh`, `_publish.R`, `toc.css`, `now.json`, `myplot.png`, `preamble.tex`.
  New `Dockerfile` (rocker/r-ver 4.6.2 + `renv::restore()`), not yet tested.
  The unused data, scripts and pics are left for the chapter pass, because exercises may link to the data folder on GitHub.
- Build: gitbook OK, epub OK (normal build, no skipped chunks).

### 2026-12-10 — Review of index.Rmd + ch. 2 (toolbox) — review done, decisions pending
Status: the review has been presented. The four open questions below were **not yet answered** (session ended).
No chapter files have been changed yet.

**Correctness & currency**
- index: "Tinytech" should be TinyTeX. No install pointers for R/RStudio. The copyright line says "Hanze University of Applied Science" (should be "Sciences").
  Front matter keeps `output: bookdown::gitbook` and `documentclass: book`, which are leftovers now that `_output.yml` rules and PDF is dropped.
- index shortcuts: Windows only, written as `ctr`. Mac keys are missing.
- ch. 2 typos: "tool a clerk", "with with", "helps your read". "presentations (such as this one!)" is left over from the slides.
- ch. 2 has a **duplicate "Tool 3: R Markdown" heading** (an unnumbered one and a numbered `##` one, copied from the example), so it shows up in the TOC twice.
- The R Markdown example uses `markdown_logo.jpg` (the file is .png) and `fig.caption` (the option is `fig.cap`).
- The polar plot uses `geom_bar(stat = "identity")`, which should be `geom_col()`. The `se()` helper is defined inside the figure chunk. The same plot appears again in ch. 12.
- "Base plotting … deprecated" is too strong: base graphics are not deprecated, and they are going to an appendix.
- The rstudio.com links should become posit.co. The PDF setup video is Windows-only and outdated.
  "You need MS Word to knit to Word" is wrong: Word is only needed to open the result.
- The Quarto section is still missing (agreed: discuss it in ch. 2).
- Screenshots are dated: the RStudio panes shot is from about 2013 (it shows a "Workspace" tab and `qplot`),
  the Markdown overview shows the old "Knit HTML" UI, and the code-chunk and TextEdit shots are from 2020.

**Exam usability (offline)**
- The "Data Files" list is dead: the three davur1 links return 404 and the Kaggle wine link is gone.
  Three of the four files already exist in `data/`; the wine file is not in `data/`.
  **Book-wide, there are 22 remote raw.githubusercontent/davur1 URLs (ch. 2, 4, 18, 19).**
- Online-only resources: the screencasts, the R Markdown reference PDF (rstudio.com, "also available at the exam" but linked online)
  and bioconductor.org. The R cheat sheet is local (good).
- The shortcut list is useful during the exam but hidden under "Getting started".

**Didactics & flow**
- Ch. 2 mixes three things: motivation, a tool tour and an R Markdown tutorial.
  The tutorial is screenshot-driven, and there is no small "first .Rmd" walkthrough.
- The scatter demo uses base `plot()` with unseeded `rnorm()`, so the output differs between builds.
- There are no "key points" or standard chapter parts (proposal L).

**Build hygiene**
- A hidden chunk runs `airquality$Month <- factor(...)`, which changes the built-in dataset for all later chapters
  (the cause of the earlier facet bug). It should use a local copy.
- The Data Files section uses raw `<ul>/<a>` HTML; Markdown works better in epub.

**Suggestions without open choice:** fix the typos, the duplicate heading, `fig.cap`/.png, `geom_col()`, the posit.co links, the TinyTeX name and the copyright line;
use a local `airquality` copy; seed or drop the random demo; remove the front-matter leftovers; add a short "Installing R and RStudio" list
with a pointer to renv in ch. 17; add a "Key points" box to ch. 2.

**Open questions (ask again at the start of the next session)**
1. *Data links (book-wide):* (a, recommended) code reads `data/xxx`, plus a data-files table in an appendix that links to this repo's raw URLs;
   (b) local `data/` only; (c) keep remote URLs and fix them, which does not work offline.
2. *Quarto depth:* (a, recommended) a short comparison box; (b) a full side-by-side section; (c) one paragraph and a link.
3. *Screenshots:* (a, recommended) the user makes new ones from a shot list; (b) replace with text, code and tables where possible
   (the Markdown overview becomes a searchable syntax table); (c) both; (d) keep them for now.
4. *Shortcuts:* (a, recommended) a Win + Mac table in ch. 2, adding the pipe, comment and help shortcuts, later copied to the quick-reference appendix;
   (b) keep them in index and add the Mac keys; (c) put them only in the quick-reference appendix.

**Answers (2026-12-11)**
1. Data links: (a) code reads `data/xxx`; an appendix table lists every data file with a link to this repo's raw URL. Book-wide (see CLAUDE.md, Global decisions).
2. Quarto: (a) a short comparison box in ch. 2, **plus** a new appendix "Migrating to Quarto".
3. Screenshots: (a) Claude writes a shot list; the user takes new screenshots.
4. Shortcuts: (a) a Win + Mac table in ch. 2 (with pipe, comment and help shortcuts), later copied to the quick-reference appendix.

### 2026-12-11 — Data files audit (requested with the data-links decision)
Sources: local `data/` (1.5 MB), the dead davur1 repo (ch. 2 list), and the separate repo `MichielNoback/datasets`
(local clone: `~/git_projects/datasets`), which ch. 14, 18 and 19 read remotely.

**Unused:** `ChickWeight_weight_gain.Rdata`, `gene_expression_data.txt`; `Observations-Data-2014.csv` (410 KB) and
`food_constituents.txt` appear only in the ch. 2 download list. The wine file (Kaggle, 130k rows) is used nowhere.
**Missing:** `data/hit_proteins.txt` (ch. 11 Prosite exercise links to it).
**Remote only (datasets repo):** `monod_diauxic_growth.csv`, `urine.csv`, `dietox.csv`, `GLB.Ts+dSST.csv` (to 2023),
`EDU_DEM_….csv` (OECD 2020, 5.9 MB); `annual.csv` (to 2016) and `yeast.data` already have local copies.
ch. 14 downloads yeast.data when it is not present; it should just read the local file.

| File | Kind | Assessment |
|---|---|---|
| whale_selenium.txt | real, 20 rows | good, keep |
| measles/rubella…csv | real WHO 2011–2019 | fine for tidyr; dated, WHO source URL dead |
| yeast.data, risk_factors_cervical_cancer*.csv | real UCI | keep |
| annual.csv / GLB.Ts+dSST.csv | real NASA/NOAA | stale (2016 / 2023) and inconsistent with each other |
| urine, dietox, monod_diauxic_growth | real, small | copy into data/ |
| EDU_DEM population | real OECD, 5.9 MB | too large; subset or replace |
| dose_response2.txt + dose_response_long.Rdata | fictitious | small; .Rdata is derived and contains a stray object |
| time_series_drug_test.txt | fictitious, 6 subjects × 2 days | thin for date-time work |
| distress_score_timeseries.txt | real-looking, decimal commas | keep (decimal-comma reading lesson) |
| growth-exp-data.csv, untidy1-3.csv, eyecolor_data.csv, file_reading/ | fictitious | OK |
| fasta_headers.txt | real, old NCBI `gi|` format | gi numbers retired by NCBI in 2016 |
| operators / geom_functions / ggplot2_elements.txt | book tables | not data; revisit per chapter (Markdown tables are searchable) |
| ambiguity-codes.Rmd/.html (631 KB) | reference page | better as a searchable table in the book |
| source_demo.R | script demo | keep |

**Decisions on the data audit (2026-12-11)**
- Delete: wine reviews (link only) and `Observations-Data-2014.csv`. Keep `food_constituents.txt`, `gene_expression_data.txt`,
  `ChickWeight_weight_gain.Rdata` for now (look for a use; else lecture sets).
- Copy into data/: urine, dietox, monod_diauxic_growth (from `~/git_projects/datasets`). ch. 14 reads `data/yeast.data` directly.
- Population exercise: replace the OECD file with **World Bank WDI** population by country, sex and 5-year age group,
  2000–2024, keeping the raw wide export (metadata columns, footer) for the cleanup exercise. Exercise + solution rewritten.
- Refresh: global temperature (annual + monthly GISTEMP, to 2025), measles/rubella (current WHO download), FASTA headers
  (current UniProt + RefSeq formats). Ambiguity-codes page stays as it is.
- Generate (seeded scripts in `data-raw/`): `hit_proteins.txt`; dose-response extended (50 mg dose, age, ~40 patients;
  drop `dose_response_long.Rdata`, build the long form with `pivot_longer()`); drug time series extended
  (~12 subjects × 4 days, a missing value, a DST switch); 1–2 extra untidy files (combined columns, units in values).
- New lecture datasets (in `data/lectures/`, not used in chapters): plate-reader export (96 wells, messy), growth curves
  (4 strains × 3 replicates × 2 media), qPCR Ct values (+ sample sheet), clinical trial (patients + visits, for joins and dates).
  The Desktop folder `~/Desktop/DAVuR/data/` moves into `data/lectures/` (newest version of each file wins).
- Layout: `data/` = book data, `data/lectures/` = lecture-only, `data-raw/` = generator and download scripts.
  One appendix "Datasets": table with name, description, used in, download link (this repo's raw URL).
- Order: **step "Data" first** (chapters touched only as far as needed to build), then index + ch. 2 + Quarto appendix.

### 2026-12-11 — Step "Data" done
- `data-raw/` scripts (hard-coded sources, years, seeds; each logs what it used): `global_temperature.R`, `measles_rubella.R`,
  `wdi_population.R`, `fasta_headers.R`, `from_datasets_repo.R` (pinned commit 4c2260c), `generate_book_data.R`,
  `generate_lecture_data.R`.
- New/refreshed: global temperature 1880–2025 (renamed `global_temp_*.csv`), WHO measles/rubella 2012–2025 (renamed
  `*_cases_by_month.csv`, same wide layout), WDI population 2000–2025 + countries, FASTA headers (UniProt + RefSeq),
  dose_response.txt (40 patients, 3 doses, age), drug time series (12 × 4 days, DST, one NA), hit_proteins.txt, untidy4/5.
  Copied: urine (with `ID` header), dietox, monod. 11 Desktop lecture files + 4 generated lecture sets in `data/lectures/`.
- Deviation from the decision: WDI uses the broad age groups (0–14, 15–64, 65+) instead of 5-year groups (~0.75 MB instead of ~2 MB+).
- Removed: Observations-Data-2014.csv, dose_response2.txt, dose_response_long.Rdata, old measles/rubella and annual.csv.
- No chapter or exercise reads remote data any more. New appendix `90-appendix-datasets.Rmd`, built from
  `data/datasets_catalog.csv` (build stops on a listed file that is missing, warns on an unlisted file).
- `tidyverse` added to DESCRIPTION (renv.lock updated; readxl came with it).
- Exercises rewritten: Population numbers (WDI), Fasta headers (two header styles), Small examples D/E (untidy4/5);
  file reading, diauxic, temperature, whale, urine, pigs now read `data/…`; general data note at the top of ch. 18.
- Build: gitbook OK, 647/649 chunks (2 ggbiplot chunks skipped as before).

**Prose to adapt in the chapter steps (code already works):**
- ch. 5: text still speaks of two dose columns (`dose10mg`, `dose100mg`); the age column is not mentioned.
- ch. 8: dose-response text; measles text describes 2011–2019 data.
- ch. 10: text says "the two doses"; examples use `Dose == "dose100mg"` only.
- ch. 13: the missing value gives `NA` in the `mean()` summaries (teach `na.rm`), the DST switch is not discussed yet,
  dates in the text refer to Dec 2019.
- Catalog entries to complete by the user: kind/source of `distress_score_timeseries.txt`, `placebo_drug_test.csv`;
  source of `food_constituents.txt`, `Broodbeleg.csv`, `happyscore_income.csv`.
- Unused files kept for now: `food_constituents.txt`, `gene_expression_data.txt`, `ChickWeight_weight_gain.Rdata`.

### 2026-12-11 — Step "index + ch. 2" done
- **index.Rmd**: front-matter leftovers removed (`output:`, `documentclass:`); new sections "About this book" (course text +
  offline exam reference, book structure), "Installing the tools" (R, RStudio, tidyverse, optional TinyTeX, pointer to ch. 17),
  "Conventions in this book"; copyright line fixed ("Sciences"). Shortcuts moved to ch. 2.
- **ch. 2 (toolbox)** rewritten: learning goals box; typos fixed; "base graphics deprecated" corrected; local `airquality` copy
  (no longer changes the built-in dataset); polar plot (duplicate of ch. 12) replaced by a measles heatmap (new WHO data);
  RStudio panes updated; new "Setting up RStudio" (.RData never, native pipe); **Win + Mac shortcut table**, checked against
  Posit's shortcut reference (RStudio 2026.11) — the old list had `Ctrl+Shift+O` as "source", which is the document outline;
  R Markdown: duplicate heading removed, "Your first R Markdown document" walkthrough with a complete example, code chunks
  shown as text (fixes `fig.caption`, replaces the `code_chunk.png` screenshot), chunk-options table, inline code, seeded
  ggplot demo, output-formats table (Word is only needed to open the result), Quarto comparison box;
  resources: local cheat sheets (R, RStudio IDE, R Markdown, Quarto; Posit, CC BY-SA), posit.co links; "Key points" box.
- **Appendix "Migrating to Quarto"** (`91-appendix-quarto.Rmd`): same/different table, step-by-step conversion with
  `knitr::convert_chunk_header()`, global options, example tested with Quarto 1.7.31.
- **Datasets appendix**: file names now link to the book's own copy (works offline; bookdown copies them into `_book/data`),
  plus an "Online" GitHub link.
- **Exercises**: Install the tools / Customize RStudio / Résumé updated; new exercise "First report" (+ solution pointer).
- Build: gitbook OK and epub OK, 648/650 chunks; no unresolved references.

**Open points**
- The `file_reading/file02-15.txt` files are not linked anywhere, so they are not copied into `_book/` (offline). Fix with the
  exercises of ch. 4 (link all 15, or a zip).
- The Markdown overview stays a picture (`markdownOverview.png`) per the screenshot decision; a searchable syntax table
  would suit the exam better — candidate for the quick-reference appendix (proposal H).
- Cheat-sheet links in ch. 10, 11 and 13 point to a non-existent `graphics/` folder (proposal H).

**Shot list for index + ch. 2** (user makes the screenshots; same file names, so no code change is needed)
General: current RStudio, light default theme, window ~1400 × 900 px, crop to the RStudio window, no personal names,
user paths or sign-ins visible (use a demo project, e.g. `~/davur_demo`). Save as PNG in `figures/`.
1. `figures/RStudio_screen3.png` — the four panes: `first_report.Rmd` (the ch. 2 example) open in the editor, the console
   after running its chunk, the Environment showing `whale`, the Plots pane with a ggplot scatter plot.
2. `figures/R_code_plain.png` — a short R script (assignment, a number, a text string, a comment, a function call)
   opened in a plain text editor (TextEdit in plain-text mode, or Notepad).
3. `figures/R_code_highlighted.png` — the same script in the RStudio editor, same size and crop as shot 2.
4. `figures/markdownOverview.png` — Markdown source and its rendered result side by side (e.g. the editor and the Viewer
   with headings, a list, bold/italic, a link, an image and a table).
Optional (new; I add them to the text when they exist):
5. `figures/rstudio_new_rmd_dialog.png` — the dialog of File → New File → R Markdown...
6. `figures/rstudio_knit_button.png` — the editor toolbar with the Knit button and its format dropdown opened.

### 2026-12-11 — Review of ch. 3 (Basic R) — review done, decisions pending

**Correctness**
- Title typo "fuctions"; typos throughout (descripton, fromthe, selecing, ususaly, retun, retreived, neative, generae, wit,
  "less then", "build" → built).
- Atomic types table: lists `factor` (not atomic; ch. 4), lacks complex/raw, shows logicals as `true`/`false`, and has a
  stray ")". `numeric` vs `double` (`typeof`) is never mentioned.
- Coercion: "the preferred type is numeric" is wrong; the rule is the hierarchy logical < integer < double < character.
- Operators: `^` is called unary (it is binary; unary are `-`, `+`, `!`). The operators table lacks `|>` and `!=` is only in
  the table; `&&`/`||` are not explained (since R 4.3 an error for length > 1, verified on 4.6.2).
- `%/%` is said to "chop off the decimal part" (that is `trunc()`): `-7 %/% 2` is -4. `floor()` equality is correct.
- Rounding: "round half to even" is stated without the floating-point caveat (`round(0.15, 1)` gives 0.1, `round(2.675, 2)` 2.67).
- `<<-` "assigns in the Global environment" — imprecise (it assigns in the enclosing environment); not needed in ch. 3.
- Dangling sentence "If you want a more detailed" (histograms).
- Chunk `indexing-2` re-assigns `x` after using it (stray line).
- "Special case" `6 - 2 : 5 < 3` is posed but never answered.

**Missing for a beginner (and used in ch. 4/5 before ch. 6 teaches it)**
- `NA` / missing values (`is.na`, `na.rm = TRUE`), plus `NULL`, `NaN`, `Inf`: used from ch. 4 on, only taught in ch. 6.
- Negative indexing (`x[-1]`), changing elements (`x[2] <- 10`), `length()`, `head()`/`tail()`.
- Variable naming rules (case-sensitive, no leading digit, snake_case), `ls()`/`rm()`, and `T`/`F` vs `TRUE`/`FALSE`.
- Packages: `install.packages()` vs `library()` (ch. 5 first uses it; exercise "Functions (I) D" asks for it).
- The pipe (proposal D, decided: native `|>`; placement open).
- Learning goals and a key points / function reference box (proposal L).

**Didactics & style**
- Style is mixed: `1 : 5` with spaces next to `1:5`, `T`/`F`, `prompt = TRUE` on some chunks (copy-paste breaks on `>`).
- Matrices paragraph mentions data frames before they are introduced (ch. 4).
- Base plotting is half the chapter (lines 528–818), marked optional/deprecated → appendix (decided, proposal B).
  Other chapters (ch. 6 `boxplot()`, ch. 14 base EDA) still use base plots; they can point to the appendix.

**Exercises (18) / solutions (19)**
- Circles: "surface 4πr²" and "volume" are sphere formulas (finding 4 of the review): rephrase to sphere, or use circle area πr².
- Functions (I) F/G link to the old course site cheat sheet; a local `figures/R_cheatsheet.pdf` exists.
- Solution E: comment "or signif(numberz, 3)" is wrong (gives -1.33 -1.55 …).
- No exercises on logical indexing, `which()`, `%in%`, NA — the core of the chapter.

**Decisions (2026-12-11)**
- Base plotting → appendix "Base R graphics" (`92-appendix-base-graphics.Rmd`), trimmed to a reference: one example per
  plot type plus the parameter chart.
- Pipe `|>` introduced at the end of ch. 3 (with vectors), with a note on `%>%`.
- Additions to ch. 3: missing values (NA etc.), more indexing, variables & packages, learning goals + key points box.
  Learning goals go at the top of **every** chapter (global).
- Code style: tidyverse style guide, applied per chapter as it is revised.
- Exercises: fix the errors and add new ones on logical indexing, `which()`, `%in%`, NA and the pipe.

### 2026-12-11 — Step "ch. 3 (Basic R)" done
- **Ch. 3 rewritten** (`#basic-r`): learning goals; console with an operator table; precedence; expressions/comments;
  functions and help (`??`); variables (naming rules, `ls()`/`rm()`); packages (`install.packages()` vs `library()`, `::`);
  vectors (atomic types table without factor, `class()`/`typeof()`, coercion hierarchy, recycling);
  operators (precedence table now with `|>`; comparison and logical tables, `&&`/`||`, logical sums, modulo, rounding
  table with the floating-point caveat, `%in%`); **missing and special values** (new); indexing (negative indices,
  `head()`/`tail()`, NA in selections, `which()`, changing elements); vector creation; matrices (short);
  **the pipe `|>`** with a note on `%>%` (new); key points + function reference table. Tidyverse style throughout.
- **Base plotting** moved to `92-appendix-base-graphics.Rmd` (`#base-graphics`), trimmed: overview table, `plot()` +
  argument table, points/legend/abline, barplot, hist/density, boxplot (correct whisker definition), parameter chart.
  Random data now seeded.
- `data/operators.txt`: `|>` added, descriptions corrected.
- Chapter IDs added: ch. 4 `#complex-datatypes`, ch. 6 `#builtin-functions`, ch. 7 `#flow-control`.
- **Exercises**: local base-R cheat sheet; "Circles and spheres" (correct formulas); new: precedence puzzle, selecting
  elements, missing values, `%in%`, the pipe. **Solutions**: fixed `signif()` comment; new solutions (evaluated).
- Build: gitbook OK and epub OK, 672/674 chunks; no unresolved references. A `|` inside code in Markdown tables renders
  wrongly (kable escapes it, pandoc keeps `\|`): use `<code>a &#124; b</code>` in table cells.

**Open points**
- Ch. 6 (`boxplot()`) and ch. 14 (base EDA) can point to appendix \@ref(base-graphics) when they are revised.
- Ch. 6 "Dealing with NAs" now partly overlaps ch. 3: trim it to the extras (`complete.cases()`, `na.omit()`, ...) in step ch. 6.

### 2026-12-11 — Review of ch. 4 (Complex datatypes & file reading) — review done, decisions pending

**Correctness**
- Factors are called "one of the five base types" (they are integer vectors with a levels attribute; ch. 3 now says so).
- `read.table()` without header is said to give "all columns as factor": since R 4.0 they are character (the header line
  is read as data). "Factors where numeric expected indicate missed NA values" → character columns.
- `read.table()` argument table: `as.is` and `stringsAsFactors` are obsolete, `T`/`F`; missing: `colClasses`, `skip`,
  `quote`, `nrows`, and the `read.csv()`/`read.delim()`/`read.csv2()` shortcuts.
- `class(genes)` "it is NOT a list though" — `typeof()` is list; a data frame _is_ a list of equal-length columns.
- `genes[c(T, F), 1]` "every uneven row" → odd rows. "6-number summary" for `summary()` (is 5-number + mean, fine) — ok.
- Recovering numbers from a numeric factor via `as.integer(levels(x))[x]`; the common idiom is `as.numeric(as.character(x))`.
- A variable named `select` (shadows `dplyr::select`); setup chunk labelled `setup-ch-03`; `tidy = FALSE`/`prompt = TRUE`
  chunk options; the "pancreas/colon" renaming plus a hidden chunk to undo it; `rnorm()` without a seed.

**Structure / didactics**
- Base `plot()` on factors (4×) — base graphics is now an appendix; ggplot (whale, ChickWeight) is used before ch. 5
  introduces it.
- Not taught but needed: selecting **rows with a condition** (`df[df$x > 5, ]`), modifying/removing a column
  (`df$x <- NULL`, used in exercise Lowry F), `order()`/`sort()` (used in exercise Island surfaces, taught nowhere),
  `drop = FALSE`, `str()`/`View()`/`glimpse()`.
- The file-reading half belongs with the writing parts of ch. 6 (`write.table`, `save`, `png`) → proposal A.
  `readr` (`read_csv`, `read_delim`) and `readxl` are used in exercises/EDA but never taught; `saveRDS()` is missing;
  `ggsave()` appears only in solutions. Ch. 6 still recommends `setwd()` (proposal G).
- `subset()` section marked optional ("next course: dplyr").
- forcats (`fct_relevel`, `fct_infreq`, `fct_lump`) is not mentioned anywhere in the book.

**Exercises (18) / solutions (19)**
- Creating factors B: label list has `"c"` twice (should be `"d" = "rich"`); female `prob` sums to 1.45 (0.497 → 0.047?).
- List actions B: the solution `house_admin[2]` prints `$Rose`, which is not the asked output; only `[[2]]`/`$Rose` match.
- Named vectors uses a `for` loop and `substr()` (ch. 7/11) — fine as "read and modify", but note it.
- Lowry: E names `even`/`odd` swapped; G chunk header broken (` ```{rlowry-...`) and column `mean` vs asked `mean_abs`.
- Island surfaces: asks for column `Surface`, examples and solution use `Area`.
- USArrests D: no solution.
- File reading: solutions only for files 01–08; files 02–15 not linked, so not offline in `_book/`.

**Decisions (2026-12-11)**
- New chapter **"Reading and writing data"** (`04b-reading-writing-data.Rmd`, `#data-io`; renumbered later), built from the
  reading half of ch. 4 and the I/O sections of ch. 6 (file system, write, save, plots to file), plus readr, readxl,
  `saveRDS()`, `ggsave()` and project-relative paths. Ch. 4 becomes "Factors, lists and data frames".
- **readr first**, base `read.table()` family alongside, with an argument mapping table.
- Ch. 4 keeps **ggplot previews** (base `plot()` on factors replaced by ggplot).
- Ch. 4 adds conditional row selection, changing/removing columns, `drop = FALSE`, inspection functions, and sorting with
  `sort()`/`order()`. No forcats. `subset()` is dropped.
- File-reading practice: all 15 files linked (offline) and solutions for all 15, **readr only**.

### 2026-12-11 — Step "ch. 4 + new I/O chapter" done
- **Ch. 4 rewritten** as "Factors, Lists and Data Frames" (`#complex-datatypes`, file name unchanged): learning goals;
  factors (levels/labels/ordered, `droplevels()`, the numeric-factor pitfall with `as.numeric(as.character())`,
  ggplot previews instead of base `plot()`); lists (selection table, `[[var]]` vs `$`, modify/remove);
  data frames (create, tibble, inspection table, `[row, col]`, `drop = FALSE`, **conditional rows** incl. `NA`,
  add/change/remove/rename columns, `rbind()`/`cbind()`); **sorting** (`sort()`, `order()`); key points + reference table.
  `subset()` dropped.
- **New chapter `04b-reading-writing-data.Rmd`** (`#data-io`): working directory, RStudio projects, relative paths
  (no `setwd()`); pre-reading checklist mapped to readr arguments; readr (`read_csv/csv2/tsv/delim`, `col_types`,
  decimal comma with the `read_csv2()` pitfall, `na`, `comment`, `skip`, `col_names`, literal data via `I()`,
  checking, non-syntactic names); base `read.*` family with a readr↔base argument table; readxl (with
  `readxl_example()`, offline); writing (`write_csv`, `write.csv(row.names = FALSE)`); `saveRDS()`/`readRDS()` vs
  `save()`/`load()`; `ggsave()` and base devices; key points.
- **Ch. 6**: I/O sections (file system, write, save, plots to file) removed; one pointer to `#data-io`.
- **Exercises**: ch. 4 section renamed; wealth labels/probabilities fixed; Named vectors explains `for`/`substr`;
  Islands uses `Area`; USArrests D removed (duplicate of the `cut()` exercise in Functions (II)).
  New section "Reading and writing data": File reading practice with links to all 15 files (now copied into
  `_book/data/file_reading/`, offline) and "Round trip" (csv vs rds).
- **Solutions**: List B corrected; Lowry evaluated and fixed (odd/even, chunk header, `mean_abs`);
  all 15 file-reading solutions with readr (evaluated, with a `stopifnot()` check: 50 × 6, numeric columns, no problems);
  Round trip solution.
- Catalog `used_in` updated for whale_selenium.txt, dose_response.txt, untidy5.csv, file_reading.
- Verified: readr keeps IDs with leading zeros (`001`) as text (base `read.table()` makes them integers);
  `read_csv2()` on decimal-point data multiplies by 10 (file03) — both are in the text.

**Open points**
- Pre-existing warning in the solutions: `..density..` (ggplot2 ≥ 3.4) in "USArrests (II)" → fix in step ch. 5.
- Ch. 5 and later may still refer to "the previous chapter" for file reading; check per chapter.
- **Screenshot 1 done (2026-12-11)**: the user made a new `RStudio_screen3.png` (layout: editor | console over
  environment | help). Cropped to the window, red labels 1–4 added in the old style, resized to 1400 × 870
  (labelling script: Pillow, not kept in the repo). Ch. 2 pane list updated to this layout, with a note on
  Tools → Global Options → Pane Layout and the default layout. The old image is kept by the user as
  `figures/RStudio_screen3_old.png` (not referenced, not committed).
- Ch. 2: the pane-layout note is an info box under the figure ("Changing the pane layout", step by step), on request.

### 2026-12-11 — Review of ch. 5 (ggplot2 basics) — review done, decisions pending
(ggplot2 installed: 4.0.5)

**Correctness**
- `airqual$Month <- as.factor(month.abb[...])` sorts the months alphabetically (Aug, Jul, Jun, May, Sep): every
  Month legend/axis in the chapter is in the wrong order. Text item (b) still speaks of "months 8 and 9".
- Boxplot definition: whiskers are not min/max, outliers are not "1.5·IQR from the median" (they are beyond 1.5·IQR
  from the box).
- `stat(count)` deprecated → `after_stat(count)`; `geom_freqpoly()` called a density plot; `facet_wrap(. ~ x)` → `~ x`.
- Beavers: `b2_start` uses `beaver1`; the `time` column is hhmm (840 = 08:40), so `/60` is wrong; uses `%>%` + dplyr.
- Prose still describes two doses ("dose10mg and dose10mg", "`dose_10_response` and `dose_100_response`").
- Wickham 2010/2012 quotes without references; `[@tidy-data]` has no bib entry (the only citeproc warning of the build).
- Smoother/ribbon example: `predict(loess())` inside `aes()`, and `ylim()` silently drops data; `geom_smooth()` without
  `method`/`formula` prints a message. "Except for Statistics and Coordinates, each layer will be discussed" — labels,
  scales and themes are not discussed in ch. 5 (they are in ch. 12).
- `geom_bar(aes(weight = ))` instead of `geom_col()`; `gridExtra::grid.arrange()` (patchwork is the current standard,
  already installed as a dependency, not in DESCRIPTION). Setup loads `DT` (unused) and `tidyr`.

**Didactics / exam**
- No learning goals / key points; no `labs()` section although "always annotate" is the first rule; the layer table
  lists scale/coord/theme without examples.
- Missing: `geom_col()`, bar `position` (stack/dodge/fill), `geom_density()`, `facet_grid()`, `labs()`, basic themes.
- 657-color chart (fig.asp = 3) is useful offline but heavy.
- `iris` used for colour examples; R ≥ 4.5 ships `penguins` in datasets.

**Exercises (18) / solutions (19)**
- Insect Sprays: "a dataset called `?`". USArrests (II) B: `..density..` (deprecated; the warning in the build),
  "thick red line" vs solution `darkred` without `linewidth`.
- Diauxic A and Virginia A require `pivot_longer()` (tidyr chapter, later); Virginia uses `%>%`/dplyr.
- `stat_smooth()` without `formula` (message), `facet_wrap(. ~)`; global temperature solution uses `read.table` (fine).

**Decisions (2026-12-11)**
- Ch. 5 gets the basics of labels (`labs()`), scales (limits, log, colour scales) and themes (ready-made themes,
  legend position); ch. 12 keeps the advanced parts and is trimmed where it repeats (in step ch. 12).
- **patchwork** replaces gridExtra (DESCRIPTION; ch. 5 now, ch. 12/14/15 in their steps).
- Exercises Diauxic growth A and Virginia death rates A: tidy data given as prep code in ch. 5; the pivoting parts move
  to the tidyr exercises.
- Extras: `geom_col()` + bar positions, `geom_density()` with `after_stat()`, `facet_grid()`, `penguins` instead of
  `iris`, a compact named-colour chart.

### 2026-12-11 — Step "ch. 5 (ggplot2 basics)" done
- **Ch. 5 rewritten**: learning goals; first plot with explicit NA handling and Month as a factor in calendar order;
  grammar of graphics (paraphrased, cited: wickham2010, wickham2016, tidy-data — bib entries added, citeproc warning
  gone); tidy data with the three-dose dataset; aesthetics (**mapping vs setting**, inheritance, compact named-colour
  chart with automatic text colour, colour-blind palette, shapes, line types, size/alpha); geometries (point with
  `penguins`, line with `group`, beavers with correct hhmm → hours, boxplot with the correct definition, jitter,
  overlays, smoothers with method/formula, histogram + `after_stat()`, density, violin, `geom_bar()` vs `geom_col()`,
  bar positions); faceting (`facet_wrap(~)`, `facet_grid()`, free scales); **finishing**: `labs()`, axis and log scales,
  limits vs `coord_cartesian()`, colour scales (manual/brewer/viridis/gradient), themes + legend position; **patchwork**;
  key points + function reference table.
- `data/geom_functions.txt` extended (17 geoms); local ggplot2 cheat sheet `figures/data-visualization.pdf`
  (Posit, CC BY-SA, 2026-08), also listed in ch. 2. DESCRIPTION: patchwork (lockfile already had it).
- Exercises: InsectSprays typo; `after_stat(density)`; Diauxic and Virginia start from given tidy data
  (Virginia with base R `as.table()` + `sub()`, no dplyr); their pivoting tasks moved to the tidyr exercises
  ("Diauxic growth (tidy)", "Virginia death rates (tidy)"), with solutions. Solutions: `geom_smooth(formula)`,
  `facet_wrap(~)`, `geom_col()`, thick red line with `linewidth`.

**Open points**
- Ch. 12 repeats labels/scales/themes and uses gridExtra → trim/convert in step ch. 12 (also ch. 14/15 gridExtra).
- `show_palette()` (scripts/utils.R) still uses `stringsAsFactors`/`print()`; harmless.

### 2026-12-11 — Review of ch. 6 (Built-in functions) — review done, decisions pending
(The I/O sections already moved to ch. 04b; the chapter is now ~290 lines.)

**Correctness**
- `pnorm` part: "one standard deviation should represent 68%" followed by `pnorm(92)` = 0.159 and "(100 - (15.9 * 2) =
  68.2)" — confusing; the 68% is `pnorm(108) - pnorm(92)` (verified 0.683). `qnorm()` is listed but never used.
- Theoretical density overlay: a data frame glues a `seq()` of 1000 x values to 1000 unrelated random values;
  `geom_function()`/`stat_function()` is the clean way.
- `drop_na()` attributed to dplyr (it is tidyr). Typos: "interquantile", "inclusi", "dstribution", "curvee".
- `summary()` called a "6-number summary" while ch. 5 calls the boxplot a 5-number summary (both fine, but explain).
- `set.seed()` is used but never explained (reproducibility of random numbers).
- `quantile` exercise B: "at most 10% from the median" but the solution uses strict `>`/`<` on the 40%/60% quantiles.

**Overlap / structure**
- "Dealing with NAs", "Memory management" (`ls`/`rm`) and `paste()` are now taught in ch. 3; `with()` is base-R
  style (used with base plots).
- Base `plot()`/`boxplot()` in the `cut()` and boxplot examples (base graphics is an appendix now).
- No learning goals / key points; the descriptive-statistics table misses `sum()`, `length()`, `table()`,
  `prop.table()`, `cor()`, `cumsum()`, `which.max()`, `unique()`/`duplicated()`, `scale()`.
- Nothing on formatting numbers for reports (`round()`, `format()`, `sprintf()`/`formatC()`), used in R Markdown
  inline code.

**Exercises**: only `cut()` and two `quantile()` exercises; none on distributions, sampling or missing values.

**Decisions (2026-12-11)**
- New title "Statistics, Sampling and Other Functions" (ID `#builtin-functions` kept).
- Add: counting & frequencies (`table`, `prop.table`, `unique`, `duplicated`, `cumsum`, `which.max`), `set.seed()`
  explained, formatting numbers (`round`, `format`, `formatC`, `sprintf`). Not: `cor()`/`scale()`.
- Overlap with ch. 3 trimmed to extras (NA tools; `paste(collapse =)`); memory management and `with()` dropped.
- Base plots converted to ggplot. New exercises (distributions, sampling, counting, NA per column, formatting);
  quantile B fixed.

### 2026-12-11 — Step "ch. 6" done
- **Ch. 6 rewritten** as "Statistics, Sampling and Other Functions" (`#builtin-functions`, file name unchanged):
  learning goals; descriptive statistics with `na.rm`; quantiles/IQR; `summary()` vs a ggplot boxplot (with the
  skewness of ChickWeight explained, numbers verified); **counting** (`table()` incl. two-way and `useNA`,
  `prop.table(margin =)`, `unique()`, `duplicated()`, `cumsum()`, `diff()`, `which.max()`); distributions (d/p/q/r
  table, `geom_function(dnorm)` overlay, `pnorm` below/above/between with the 68% rule computed correctly, `qnorm` and
  1.96, other distributions table, `dbinom` example); **`set.seed()` and pseudo-random numbers**; `sample()` incl.
  `prob =` and rows of a data frame; NA tools for data frames (`anyNA`, `colSums(is.na())`, `complete.cases`, `na.omit`
  vs dropping only needed columns, `tidyr::drop_na`); `cut()` with ggplot and a clear `right =` explanation;
  **formatting numbers** (`format`, `formatC`, `sprintf`, inline R in reports, `paste(collapse =)`); key points + reference.
- Dropped: memory management, `with()`, the repeated NA basics and `paste()` (now in ch. 3).
- Exercises: section renamed; quantile B made precise (inclusive, with count); new: normal distribution, sampling,
  counting, missing values per column, formatting numbers. All solutions evaluated (cut solution too).

### 2026-12-11 — Review of ch. 7 (Flow control & scripting) — review done, decisions pending
(~400 lines; no learning goals / key points yet; 4-space indents, the revised chapters use 2.)

**Correctness**
- "Here the curly braces are required" (`if … print() \n else …`): wrong cause. The error comes from `else` starting a
  new line at top level; braces are not needed (`if (c) a else b` on one line works, and inside `{}` too).
- "The print function does not return a value": `print()` returns its argument invisibly.
- "`return()` is a method call", "method body", "method_name": Java terms; in R it is a function body.
- "Functions can only return one value (vector)": rephrase as "one object; use a list for several results".
- `sum` is shown as "the definition of a function", but it is a primitive (`.Primitive("sum")`): pick e.g. `sd`.
- `demo_inverse()` divides by 3; name and message do not match. The `ifelse()` example overwrites the built-in
  `airquality` with a `bar` column (NAs not mentioned); the commented-out `if` on a vector now errors (R >= 4.2).
- "Ternary" is not an R term (fine as an aside); `if (NA)` errors — not mentioned; `while` uses `=`.
- `for` text: a bullet starting with `_`, "(next presentation)", "iterables" (Python term).

**Didactics / overlap**
- `&&`/`||` are explained in ch. 3 (§ logical operators, which links here) — just link back.
- "Executing alternatives with lists" stores functions in a list *before* functions are taught.
- Missing: `break`/`next`; growing a vector in a loop vs vectorised code; function scope (local variables);
  `...`; anonymous functions — ch. 9 uses `function(x)` and ch. 10 uses `\(x)`/`~ .x` without an introduction here;
  `stopifnot()`, `message()`; running a script with `Rscript` from the terminal. `ifelse()` should point ahead to
  dplyr's `if_else()`/`case_when()`.
- Style section: old link (adv-r.had.co.nz), "4 or 2 spaces"; the book decided on the tidyverse style guide.

**Exercises / solutions** (all `eval = FALSE`)
- Known bugs: `my_max` loops over the global `my_nums` and starts at 0; `my_mean` divides by `length(x)` including NAs.
- `add_compared_to_mean`: pastes the whole data frame into the error message; `df[, name]` fails on tibbles (use `[[`).
- Interquantile: text says quantiles 0 and 1, signature says `higher = 100`, solution `upper = 1`; uses `|` in `if`.
- `GC_perc`: `is.na(seq)` before the length check (errors on `character(0)`), regex (`grep`) before ch. 11, dotted names, `T`.
- `where_is_it` uses `1:length(x)`, contradicting the `seq_along()` lesson. "Do not use R base functions" is vague.
- No exercises on plain `if/else`, `for`, `while` or scripts/`source()`.

**Decisions (2026-12-11)**
- Iteration: a section on vectorised code vs loops and anonymous functions (`function(x)`, `\(x)`); no
  lapply/sapply/purrr here (they stay in ch. 9 / ch. 10).
- "Executing alternatives with lists" replaced by `switch()` (after `else if`).
- Added: `break`/`next`; scope (local variables) and `...`; checks and messages (`stopifnot()`, `message()` vs
  `print()` vs `warning()` vs `stop()`). Not: `Rscript`/`commandArgs()`.
- Exercises: fix all solution bugs, tidyverse style, evaluate all solutions, GC_perc without regex; new basic
  exercises on if/else, for/while and writing + sourcing a script.

### 2026-12-11 — Step "ch. 7" done
- **Ch. 7 rewritten** (`#flow-control`, file name unchanged): learning goals; overview table of flow-control elements;
  `if`/`else`/`else if` with `&&`/`||` (links to ch. 3), the real cause of the "unexpected else" error, conditions
  that are `NA` or longer than 1 (with `any()`/`all()`), `if` as an expression, **`switch()`** (replaces the
  list-of-functions section), `ifelse()` on a copy of airquality (NA behaviour, pointer to dplyr `if_else`/`case_when`);
  `for` with `seq_along()`, **`break`/`next`**, `while` (bacterial doubling), **loops vs vectorised code**
  (growing vs pre-allocating vs vectorised); writing functions in R terms (arguments, body, return value; `sd` as
  example of function code), early `return()`, several results in a list, side effects, defaults and argument
  matching, **scope** (local variables; do not use globals), **`...`**, **anonymous functions** (`function(x)`,
  `\(x)`, `~ .x` mentioned) with `geom_function()`; **checks and messages** (table print/message/warning/stop,
  `stopifnot()` with named messages); scripts and `source()` (demo script shown from file; `Rscript` one line);
  coding style per the tidyverse style guide (link updated, anchor renamed `#coding_style` → `#coding-style`, no
  incoming links); key points + function reference.
- `data/source_demo.R` restyled; new `data/conversions.R` (solution script, catalog row added).
- Ch. 17 heading got the ID `{#packages}` (linked from ch. 7).
- Exercises: new "Conditions and loops" (body temperature, running total, skip and stop, drug elimination) and
  "Scripts" (a script of your own); existing ones clarified (`na.rm` for my_mean, negative numbers for my_max,
  tibbles, interquantile signature `upper = 1`, distance methods lower case + `switch()` + pearson as 1 - r,
  `gc_percentage()` without regex). **All solutions evaluated** (error demos with `error = TRUE`); known bugs fixed.
- Build: gitbook OK (724/725 chunks), no warnings, all new cross-references resolve.

### 2026-12-11 — Order of the wrangling block re-checked: dplyr → tidyr confirmed
The user asked how dplyr can come first when it assumes tidy data. Findings: the tidy-data rules and a first
`pivot_longer()` are already taught in ch. 5 (`dose_response`); dplyr's verbs work on any data frame, and its
chapter uses mostly built-in, already tidy datasets. The original arguments (tibbles, pipe before introduction) are
solved by ch. 3/4. Remaining argument for dplyr first: realistic tidying uses dplyr (mutate/filter after a pivot;
the measles + rubella example needs a join). **Decision: keep dplyr → tidyr.** To do in the dplyr revision: the
hidden pivot of `dose_response` in the setup chunk of ch. 10 becomes visible code that refers back to ch. 5.

### 2026-12-11 — Review of ch. 10 (dplyr) — review done, decisions pending
(1,011 lines; installed dplyr 1.2.1, tidyr 1.3.2. Chapter now comes first in the wrangling block.)

**Currency (dplyr 1.1/1.2)**
- Superseded or deprecated: `top_n()` (→ `slice_max/min()`), `sample_n/frac()` (→ `slice_sample()`), `select_if()`,
  `summarize_if()` (→ `across(where())`), `transmute()`, `one_of()`, `recode()`/`recode_factor()` (superseded by
  `recode_values()`/`replace_values()` in 1.2; `case_match()` deprecated), passing `...` to `across()` (deprecated
  in 1.1; used in a solution), `~ .x` lambdas (now `\(x)`, taught in ch. 7). Pipe `%>%` throughout (→ `|>`).
- Missing: `.by =` (per-operation grouping), `summarise(.groups =)` and its message, `reframe()` (several rows per
  group; replaces the `group_modify`/`group_map` quantile demos), `case_when()`/`if_else()`, all join types with
  `join_by()` plus `semi_join()`/`anti_join()`, `relocate()`, `n_distinct()`, `rename_with()` (used in a solution),
  `slice_head()`; new in 1.2: `filter_out()`, `when_any()/when_all()`.

**Correctness**
- `my_z()` uses `abs()` (not a z-score); `if_any` text says 60, code 62; `tibble::list()` does not exist (the chunk is
  identical to the previous one); "Recycling" paragraph ends mid-sentence; rowwise `mean(a, b, c)` bug + "Lenght".
- "`head()` does not work on grouped data" — it does work, it just ignores groups (takes the first rows overall).
- "after `group_by()` you won't be able to change the factors of the grouping columns" — not true.
- `group-by-demo-3`: sd of a per-dose `scale()`d column is always 1; `scale()` returns a matrix column.
- `iris$mean_ratios <- ...` overwrites the built-in `iris` in the shared session (later chunks depend on it);
  `(t <- tibble(...))` masks `t()`; `chicks` overwritten twice.
- Text calls `between()` a window function; "`filter()` and `unique()`" (should be `distinct()`).

**Structure / didactics**
- `dose_response_long` is built in a hidden setup chunk (decided: make visible, refer to ch. 5); its names
  (`Dose` = "dose10mg", `Response`) differ from ch. 5 (`dose` 10/50/100, `response`).
- Tibble section repeats ch. 4; pipe section repeats ch. 3 (keep only the "why pipelines" comparison).
- Comparisons with base R (`subset()`, `aggregate()`, `apply()`, `split()`, `merge()`) refer to ch. 9, which now
  comes *after* this chapter.
- Broken cheat-sheet link (`graphics/`); no learning goals / key points / reference table; "copied from the vignettes".
- `group_map/modify/walk`, `group_split/keys` are advanced for this course; the rowwise section is long.

**Exercises** (all solutions `eval = FALSE`)
- Global temperature: OK for dplyr; E uses `across(-Year, mean, na.rm = T)` (deprecated) and a string-hack for decades.
- Pigs: text gives doses 0/100/200 but the data codes them 1/2/3 (solution uses `Evit == 3`); F (`pivot_wider`) is tidyr.
- Population numbers: B and C are mainly tidyr + regex (`pivot_longer`, `str_extract`, `case_when` + `str_detect`) —
  with tidyr now after dplyr, they belong to the tidyr exercises (or an end-of-block exercise).
- Nothing on joins, `case_when()`, `.by`, counting.

**Decisions (2026-12-11)**
- Split: ch. 10 "dplyr basics" (rows, columns, mutate, summarise, groups/`.by`, counting) and a new file `10b-…`
  "Combining and advanced dplyr" (joins, `across()`, `case_when()`/`if_else()`, rowwise, `reframe()`).
- Datasets: built-in `penguins` (R >= 4.5) as main example, plus `dose_response` long (built visibly, names as in
  ch. 5) and ChickWeight for `lag()` per chick. iris/mtcars dropped from the dplyr chapters.
- Recoding: `if_else()` and `case_when()`; one note on `recode_values()`/`replace_values()` (dplyr >= 1.2).
- Exercises: Population numbers B/C and Pigs F move to the tidyr exercises; Pigs dose coding and deprecated code
  fixed; all solutions evaluated; new exercises on joins, `case_when()`/`if_else()`, `.by` and counting.
- Proposed (to be confirmed with the go-ahead): base-R comparisons move to ch. 9 as a "dplyr ↔ base R" table;
  tibble/pipe parts shortened to a recap; `group_map/modify/walk` replaced by `reframe()`; rowwise section shortened.
- Follow-up (same day): the four proposals above are taken as accepted (the user replied without objecting). **Currency rule** (user): use current mainstream
  dplyr (R4DS 2nd ed.), no superseded functions, newest 1.2 additions at most as a note — list of what is used and
  dropped is in the session answer and CLAUDE.md. **Ch. 9 becomes an appendix** (only ch. 9; base R needed by the
  main text stays). The ch. 9 revision (after tidyr) turns it into `9x-appendix-…` with a "dplyr ↔ base R" table.

### 2026-12-11 — Step "ch. 10 (dplyr) + new ch. 10b" done
- **Ch. 10 rewritten** as "Data wrangling with dplyr" (`#dplyr`, file name unchanged, ~480 lines): learning goals;
  verb overview table; data: built-in `penguins` (as `penguins_tbl`) and `dose_response_long`, now built visibly
  with readr + `pivot_longer()` (names `dose` (integer) and `response`, as in ch. 5); pipelines (`|>`, one note on
  `%>%`); rows: `filter()` (incl. the NA pitfall), `arrange()`, `distinct()`, `slice_*()`; columns: `select()` +
  tidyselect table, `rename()`, `rename_with()`, `relocate()`, `mutate()` (`.keep`, `.before`; correct z-score;
  table of helper functions with verified examples), `pull()`; groups: `summarise()`, `n()`, `n_distinct()`,
  **`.by =`** (and `by =` in `slice_*()`), grouped mutate (ChickWeight `lag()` per chick), `group_by()` with the
  regrouping message and `.groups = "drop"`; counting (`count()`, proportions, `sum()`/`mean()` of conditions,
  `add_count()`); key points + reference table.
- **New ch. 10b** `10b-dplyr-advanced.Rmd` "Combining data and advanced dplyr" (`#dplyr-advanced`): `if_else()`
  (`missing =`), `case_when()` (`.default`, first match wins; note on `recode_values()` and superseded `recode()`);
  `across()` with `\(x)`, named lists, `.names` (note on deprecated `...` and `*_if/_at/_all`); `if_any()`/`if_all()`;
  per-row calculations (vectorised, `rowMeans(pick())`, `pmax()`, `rowwise()` + `c_across()` as last resort);
  `reframe()`; joins with `join_by()` (left/inner/full/right, different key names, key check and many-to-many
  warning), `semi_join()`/`anti_join()`, `bind_rows(.id =)`; key points + reference table.
- Dropped: tibble details (ch. 4), `group_map/modify/walk`, `group_split/keys`, window-function list with chunks,
  all superseded functions, base-R comparisons (`subset`, `aggregate`, `apply`, `merge`) — **to do in the ch. 9
  appendix step: a "dplyr ↔ base R" table**.
- Links: ch. 4 (joins) and ch. 7 (`if_else`/`case_when`, `across()`) now point to ch. 10b.
- Exercises: ch. 10 = Global temperature A–D (read with `read_csv()`, backticks), Pigs A–E (dose coding 1/2/3
  explained), new Penguins A–E (counting, `.by`, `slice_max` ties). Ch. 10b = new Size classes (`case_when`,
  `if_else`), Many columns at once (`across`, `if_any/if_all`), Global temperature per decade (old E/F, decade via
  `%/% 10 * 10`, no deprecated `across(..., na.rm)`), new Patients and lab results (joins, `anti_join`).
  **Moved to the tidyr exercises:** Population numbers (whole exercise: D–F build on B/C; solutions still
  `eval = FALSE`, to evaluate in the tidyr step) and Pigs (wide) (new evaluated solution). All dplyr solutions
  evaluated; `library(readr)` added to the solutions setup. Catalog "used in" updated.

### 2026-12-11 — Decisions: readr everywhere, chunk IDs, build checks
- Audit: unnamed chunks remain in ch. 9 (4), 12 (1), 15 (42 of 54), 16 (1), 17 (1) and the later exercise sections,
  plus 5 display chunks added in the ch. 7 exercises (fix now). Visible base-R reading in revised parts: ch. 2
  (R Markdown example), ch. 5 (`dose_response`), Quarto appendix (2), ch. 5 exercise solutions (diauxic growth,
  global temperature); hidden helper chunks in ch. 3, ch. 5 (2), ch. 2 heatmap, Datasets appendix.
- **Decision:** readr for all reading code (exceptions: base-R section of ch. 4b, base-R appendix ch. 9 + exercises).
  A small separate step now for the revised chapters; unrevised chapters follow in their own steps.
- **Decision:** `tools/build_book.R` reports unnamed chunks, base-R reading outside the allowed files, and lifecycle
  warnings in the build summary (report only).

### 2026-12-14 — New issue: exam delivery / offline rendered book
- Finding: the rendered `_book/` is not fully offline. (1) Search loads `search_index.json` with `$.getJSON`
  (`libs/gitbook-2.6.7/js/plugin-search.js`), which browsers block under `file://` (search silently returns nothing;
  not yet tested in a browser). (2) MathJax 2.7.9 comes from a CDN: formulas in ch. 2, 3, 15, 18 show raw LaTeX offline.
  (3) Every page loads `fuse.js` from jsdelivr.
- **Decisions:** exam delivery = local folder / zip on the exam PCs (`file://`); MathJax bundled locally; the fix is
  done at the end together with proposal K. It includes inlining the search index, removing CDN links, a build check for
  http(s) script/CSS links in `_book/`, and a browser test via `file://`.
- Found: the live site `michielnoback.github.io/rbook` is `bs4_book` (bookdown 0.29, built 2024-03-25), copied into a
  separate repo `rbook`. The global setup step had removed the `bs4_book` entry from `_output.yml` as "unused"; that was
  wrong. The live bs4_book also uses CDN scripts (fuse, autocomplete, mark, clipboard, Font Awesome) and `fetch('search.json')`.
- **Decision:** HTML theme = `bs4_book`. **Decision:** publishing via a sibling clone of `rbook` + `tools/publish.sh`
  (clean build, `rsync --delete`, confirm, commit/push), instead of the nested-`.git` setup of the pesticides docs
  (a clean build would delete its `.git` file). Done with proposal K.

### 2026-12-14 — Step "readr + chunk IDs + build checks + bs4_book" done
- **readr** in the revised parts: ch. 2 (R Markdown example, hidden heatmap chunk), ch. 3 (operators table), ch. 5
  (two helper tables; `dose_response` now `read_delim(..., col_types = "cfiiii")`, `library(readr)` in the setup),
  ch. 5 exercise prep + solutions (diauxic growth, global temperature), Quarto appendix (2 examples), Datasets appendix
  (catalog + example in the text), exercises intro. Note: `monod_diauxic_growth.csv` and the measles file use `;` with
  `.` decimals, so `read_delim(delim = ";")`, not `read_csv2()` (which would read 2.5 as 25). Results checked against base R.
- **Chunk IDs**: the 5 display chunks of the ch. 7 exercises are named (`*-template`).
- **Build checks**: `tools/book_checks.R` (sourced by `tools/build_book.R`, also runnable alone): unnamed chunks,
  base-R reading outside the allowed sections (04b "Reading text files with base R", ch. 9, the "Old school data
  mangling" exercises/solutions), lifecycle warnings in the HTML (`lifecycle_verbosity = "warning"` in the build).
  Findings → `logs/build-checks.txt`, one line per check in `logs/build-summary.txt`. Report only.
  Current findings, all in unrevised parts: 54 unnamed chunks (ch. 9, 12, 15, 16, 17, regex exercises, solutions of
  Basic R (1) and old-school (3)); 20 base-R reads (ch. 8, 12, 13, 14, 15, tidyr solutions, date-time solution);
  6 lifecycle warnings (ch. 12 `size`, ch. 15 external vector in `select()`).
- **bs4_book**: `_output.yml` = bs4_book (css, repo link to davur_ebook) + epub; `downlit` added to DESCRIPTION and
  renv.lock (with brio, desc, fansi); `_build.sh` and the build script default to bs4_book. `style.css` works unchanged
  (info/definitions boxes render). Build: bs4_book OK, 1.9 min, 699/700 chunks.

### 2026-12-14 — Review of ch. 8 (tidyr) — review done, decisions pending
(232 lines; tidyr 1.3.2. Exercises: Small examples (5), Lung cancer, Diauxic (tidy), Virginia (tidy), Population
numbers (moved from dplyr), Pigs (wide).)

**Structure / order (blocking)**
- `08-tidyr.Rmd` still sorts before 09 and 10, so the book renders tidyr as ch. 9, *before* dplyr (ch. 11) and base R
  (ch. 10); the tidyr exercises/solutions also sit before the dplyr ones in ch. 18/19. The decision "dplyr → tidyr,
  tidyr may use dplyr" is not yet true in the rendered book. Renumbering was postponed, so this needs a file move.
- Shared session: ch. 8 reuses the name `dose_response_long` for the two-variable demo (ch. 10 uses it for the real
  dose-response data) and re-reads `dose_response` (already read in ch. 5).

**Currency (tidyr 1.3)**
- `separate()` is superseded → `separate_wider_delim()` / `_regex()` / `_position()`, `separate_longer_delim()`.
- Missing: `complete()`, `fill()`, `replace_na()`, explicit vs implicit missing values; `pivot_longer()` arguments
  `names_prefix`, `names_transform`, `values_drop_na` and `pivot_wider()` `names_prefix`, `values_fill` (several are
  used in the solutions but never taught). `nest()`/`unnest()` absent (advanced; fine).
- All reading is `read.table()`, incl. a `quote = ""` note that is only needed for base R.

**Correctness**
- Text says `"(T.).(Control|Treated)"`, code uses `"(T.)_(Control|Treated)"`; "random single underscore".
- "More sophisticated techniques ... chapter on package dplyr (\@ref(mangling))" points to base R.
- Rubella is announced ("combine two files") but never used; the file `rubella_cases_by_month.csv` exists.
- "In a later presentation"; typos ("prided", "dealt are with", "character character", "datset"); `echo=F`, `eval = F`.
- `tidyselect-helpers` chunk is a list of fragments with trailing commas.
- Lung cancer prep has a stale commented check (`male_deaths`, ...).

**Didactics / exam usability**
- No learning-goals box, no key points, no function overview; headings are fine but generic.
- The tidy-data definition duplicates ch. 5 (`#ggplot-tidy-data`), which already introduces `pivot_longer()`.
- Regex (`names_pattern`) is used before the regex chapter (ch. 11); `names_sep` is the simpler first tool.
- Display via `knitr::kable()` of long tables is OK; `show_table()` is not needed here.

**Exercises**
- Small examples: solutions `eval = FALSE`, base R reading; nice readr teaching points (`untidy1` IDs `001` → col_types;
  `untidy3` has a `#` comment line; `untidy5` is `;` + decimal comma → `read_csv2()`).
- Diauxic growth (tidy) is now trivial: the ch. 5 exercise shows the full prep code.
- Population numbers: solutions `eval = FALSE`, use stringr/regex (ch. 11 comes later) and `read.csv` names
  (`X2000..YR2000.`). With readr the names are `2000 [YR2000]`, `Series Code`; a regex-free solution exists:
  `drop_na(`Series Code`)` (footer), `names_transform = parse_number`, `separate_wider_delim(`Series Code`, ".")`
  (with `too_few`), readr trims the region names.
- Nothing yet on separating/uniting, `complete()`/`fill()`, or combining two pivoted files.

**Decisions (2026-12-14)**
- **Move:** `08-tidyr.Rmd` → `10c-tidyr.Rmd` (renders after ch. 10b, before regex); its exercise and solution sections
  move after "Combining data and advanced dplyr" in ch. 18/19. Label `#tidyr` unchanged.
- Tidy rules: compact definitions box stays in the tidyr chapter + "first seen in ch. 5"; "Why" box shortened.
- New content: `separate_wider_delim/_position/_regex`, `separate_longer_delim` (replace `separate()`), `unite()`;
  a "Missing values" section (explicit vs implicit; `drop_na`, `replace_na`, `fill`, `complete`). No `nest()`.
- **Arguments (global, user's design choice):** only the most important arguments are taught; students are
  encouraged to read the documentation. Exercises may need e.g. `names_prefix` / `names_transform`, with a hint
  to look it up. A short "read the help page" tip in the chapter.
- Main example: measles + rubella case study at the end (tidy both, `bind_rows(.id =)`, date, plot per month).
- Exercises: Population numbers rewritten regex-free (readr names, `drop_na`, `parse_number`, `separate_wider_delim`),
  all evaluated; Diauxic (tidy) replaced by a new missing-values exercise; Small examples with readr, evaluated.
- Outline approved: longer → two variables in names → wider → splitting/combining → missing values → case study →
  function overview (`#tidyr-overview`) → key points.

### 2026-12-14 — Step "ch. 8 (tidyr)" done
- **Moved:** `08-tidyr.Rmd` → `10c-tidyr.Rmd`; renders as ch. 12, after "Combining data and advanced dplyr" and before
  regex. Exercise and solution sections moved to the same place in ch. 18/19 (label `#tidyr` unchanged).
- **Chapter rewritten** ("Tidying data with tidyr"): learning goals; tidy rules box ("first seen in ch. 5"); tip box
  "read the help page"; `pivot_longer()` (measles, readr); two variables in names (`names_sep`, `names_pattern` as a
  note → ch. regex); `pivot_wider()` incl. a report table; `separate_wider_delim()` (+ `_position`, `_regex` as
  notes, `too_few`/`too_many`), `separate_longer_delim()`, `unite()`; missing values (explicit vs implicit:
  `drop_na()`, `replace_na()`, `fill()`, `complete()` on real measles gaps, Luxembourg 2021-2023); case study
  measles + rubella in the WHO European Region (`bind_rows(.id)`, pivot, summarise, date, log-scale plot);
  function overview `#tidyr-overview`; key points. `separate()` and the `quote = ""` note are gone.
- **Exercises:** Small examples A–E with readr (col types, `comment = "#"`, `read_csv2()`) and help-page hints;
  Lung cancer (tibble, `slice_max()`, date via `match(month, month.abb)`); new **Missing values** exercise
  (`fill`, `complete`, counting measured values, why not 0) replaces Diauxic (tidy); Virginia (tidy); Population
  numbers rewritten regex-free (`drop_na`, `names_transform = parse_number`, `separate_wider_delim(too_few =)`,
  `case_when`; footer warning explained with `problems()`); Pigs (wide). **All solutions evaluated.**
- Catalog "used in": measles (toolbox; tidyr), rubella (tidyr case study).
- Build: bs4_book OK. Checks: no findings in the tidyr chapter or its exercises; base-R reads 20 → 10.

### 2026-12-14: note, the `here` package in ch. 4b (open, not yet decided)
User's idea: a paragraph on `here` in `04b-reading-writing-data.Rmd`, section `#rstudio-projects`.
The problem it solves is already in the chapter: when you knit, the working directory is the folder of the `.Rmd`,
so `"data/x.csv"` breaks as soon as a report lives in a subfolder (`reports/`, `analysis/`). Right now the chapter
avoids this with "keep your .Rmd next to data/".
Proposal (Claude):
- A short paragraph plus one display-only chunk (`eval = FALSE`, because `here()` prints the author's own path):
  `read_csv(here::here("data", "whales.csv"))`. Plain relative paths stay the default for everything else.
- Alternatives, each in at most one line: the RStudio setting "Knit Directory → Project Directory" (works only in
  RStudio and is invisible in the code, so the same file knits differently elsewhere); `"../data/x.csv"` (breaks when
  the file moves); Quarto's `execute-dir: project` (Quarto only, so it belongs in appendix 91); `rprojroot` (the
  lower-level package that `here` is built on, too much for this course).
- Consequences: add `here` to DESCRIPTION and renv.lock; it must be installed on the exam PCs (check this with proposal K);
  one key point and one row in the function overview.
Done 2026-12-14 (user: "add it now"): subsection `### Paths from the project folder: here {#here-package}` in ch. 4b
(after the setwd() box), a key point, a row "Working directory while rendering" in the appendix 91 table,
`here` in DESCRIPTION + renv.lock (with rprojroot). Build OK (bs4_book, 707/708 chunks), cross-references resolve.

### 2026-12-14: review of ch. 9 (Old school data mangling → appendix)
Findings:
- **Book-wide side effects**: `women$bmi <- ...` and `airquality$Temp_factor <- ...` create modified copies of built-in
  datasets that persist into all later chapters (one R session). The solutions define `mean_sd()`, which overwrites the
  `mean_sd()` from ch. 7.
- **Incorrect claim**: "Looping with for is highly discouraged because it's inefficient". Not true in current R:
  `apply()` is itself a loop; the gain is readability, and vectorised code is what is fast. It also clashes with ch. 7.
- **Outdated / wrong references**: ends with `group_by() %>% summarise()` "the topic of the next part of this chapter"
  (dplyr is now ch. 10); "In this presentation"; claims `cbind()/rbind()/subset()` were "already seen".
- **Gotchas not mentioned**: `apply()` on a data frame converts it to a matrix (mixed types → all character);
  `aggregate()` with a formula silently drops rows with NA (`na.action = na.omit`); `sapply()` returns a list or a vector
  depending on the input (`vapply()` is the safe variant).
- **Missing for a "dplyr ↔ base R" appendix**: `merge()`, `order()`, `subset()`/`transform()`, `do.call(rbind, ...)`,
  `with()`, `\(x)` lambdas; and the table itself.
- **Hygiene**: 4 unnamed chunks; `####` headings without `##`/`###` parents (nothing in the TOC); camelCase,
  `=` assignment, `T`; typos (te, weigth, its, build in); base `boxplot()`; no goals box / key points.
- **Exercises/solutions** ("Old school data mangling", 18/19): note that `read.table()` can read URLs (against the local-data
  rule); whale E (inline `print(paste())`) has nothing to do with apply; whale D uses `apply()` row-wise where `/` is
  vectorised; solutions A–D of whale are `eval = FALSE`; unnamed chunks; `T`.
Decisions (2026-12-14): `git mv` to `93-appendix-base-wrangling.Rmd` (last appendix); the "Old school data mangling"
exercises and solutions move **into the appendix** (user's choice), as `## Exercises` and `## Solutions` at its end;
content = trimmed reference + pitfalls + "dplyr ↔ base R" table + key points; "Many roads lead to Rome" is folded
into the table; whale exercise E is replaced by a pitfall exercise.
Step "ch. 9 → appendix" done (2026-12-14): `git mv` to `93-appendix-base-wrangling.Rmd`, rewritten as
"Base R data wrangling" `{#base-wrangling}`: goals box; apply family (table, for-vs-apply note, `apply()` matrix
pitfall, `sapply()`/`vapply()`, `\(x)`), `split()` + `do.call(rbind)`, `merge()`, `aggregate()` (NA pitfall + fix,
`with()`), the "dplyr ↔ base R" table (with the "many roads" example), key points, `## Exercises` + `## Solutions`
(whale A–E with a new E on the apply pitfall, D vectorised; urine A–D, D with `na.action = na.pass`); all solutions
evaluated. Built-in datasets are no longer modified; `mean_sd()` from ch. 7 is no longer overwritten. Removed the
"Old school data mangling" sections from ch. 18/19; ch. 7 reference updated; `BASE_R_READ_ALLOWED` updated;
datasets catalog `used_in` updated. Build: bs4_book OK (1.6 min, 702/703 chunks), appendix 0 errors, 4 intended
warnings (solution E), cross-references resolve; unnamed chunks 54 → 47.

### 2026-12-14: review of ch. 11 (Text processing with regex)
Findings:
- **Errors**: quantifiers listed as `{n, }` and `{ ,n}`: with a space they fail in stringr (ICU: `U_REGEX_BAD_INTERVAL`,
  tested), and `{,n}` fails in stringr too (works in base R); use `{n,}` and `{0,n}`. `[[:alpha:]]` is not
  `[a-zA-Z]`: it also matches accented letters (tested: `é`). The "Anchoring" section says "Now the date matching is
  correct" *before* the Dutch-dates example that shows the problem; the metacharacter example has no anchors and matches
  the wrong date. Prosite B solution has a stray space (`.{2} [DE]`), copied from a typo in the exercise text.
- **Missing essentials**: escaping (`\\.`, `\\d`: why two backslashes in an R string) is never explained; no groups /
  `str_match()` / backreferences in the chapter (`str_match()` appears only in the exercise intro); no greedy vs lazy
  (`.+?` is used in the fasta solutions); no `str_view()` (the best tool to learn regex); no `str_length()`,
  `str_trim()`/`str_squish()`, `str_remove()`, `str_starts()`, `regex(ignore_case = TRUE)`, `fixed()`;
  nothing on strings in data frames (`filter(str_detect())`, `mutate(str_replace())`, link to `separate_wider_regex()`).
- **Leftovers from lecture slides**: "This is the last presentation in the tidyverse series", "course DAVuR1",
  "Two of them will be dealt with in the exercises"; the pattern-matching definition appears twice.
- **Order**: base R regex functions first, stringr second (the global decisions put the tidyverse first, base R alongside).
- **Exercises inside the chapter text** ("Exercise: Postal codes", "Exercise: Prosite patterns" with `data/hit_proteins.txt`)
  have no solutions anywhere.
- **Offline / links**: stringr cheat sheet link `graphics/stringr.pdf` is broken (no such file, no local copy);
  Prosite links are online only.
- **Locale section**: vague ("we will stick to US English ... times only"); locale is covered in ch. 4b.
- **Hygiene**: `####` headings (only 2 `##` in the TOC), no goals box / key points, camelCase (`dateRegex`), `=`
  assignment, `results = "hold"`, Pulp Fiction quote as example text, setup chunk label typo `setup-stringrr`.
- **Exercises (18/19)**: restriction-enzyme and Prosite solutions `eval = FALSE`, variable `pacI_re` holds a sequence
  (not a regex); fasta intro has 2 unnamed chunks; all fasta solutions `eval = FALSE`; `./data/` paths.
Decisions (2026-12-14): stringr first, base R regex functions in one section with a "stringr ↔ base R" table;
the in-text exercises "Postal codes" and "Prosite patterns" (`data/hit_proteins.txt`) move to ch. 18 with evaluated
solutions in ch. 19; additions: `str_view()` + escaping, groups / `str_match()` / backreferences / greedy vs lazy,
cleaning helpers **as a table** (`str_length()`, `str_trim()`/`str_squish()`, `str_remove()`, `str_starts()`,
`regex(ignore_case = TRUE)`, `fixed()`, ...), strings in data frames on the measles country names (+ pointer to
`separate_wider_regex()`); locale becomes a short note; local copy of Posit's stringr cheat sheet in `figures/`.
(The additions question was re-asked once because the user's selection was in doubt; confirmed in plain text.)
Step "ch. 11 (regex)" done (2026-12-14): chapter rewritten as "Text processing with stringr and regex" `{#regex}`:
goals box; why patterns; `str_view()`; regex syntax (overview table, character classes incl. `[[:alpha:]]` note,
quantifiers with the stringr brace rules, anchors with the date example in the right order, alternatives/groups,
escaping with `writeLines()` and `fixed()`); stringr function table + `_all` variants + `ignore_case`; groups,
`str_match()`, backreferences; greedy vs lazy (FASTA header); combine/split/substrings (`str_split_1()`); cleaning
helpers **as a table** + locale note; strings in data frames on the measles country names (`filter(str_detect())`,
`str_remove()`, `str_match()` in `mutate()`, `separate_wider_regex()`); "stringr ↔ base R" table; key points.
Local Posit stringr cheat sheet `figures/stringr_cheatsheet.pdf` (also listed in ch. 2). Exercises: new Postal codes
and The HIT motif (moved from the chapter text, with `prosite_to_regex()` as new Prosite C), Prosite B typo fixed,
fasta intro shortened; all solutions evaluated. Catalog `used_in` updated. Build: bs4_book OK (1.6 min, 705/706),
regex page and its solutions 0 errors / 0 warnings; unnamed chunks 47 → 45.

### 2026-12-14: review of ch. 12 (Package ggplot2 revisited)
Findings:
- **Book-wide side effects**: `airquality <- airquality %>% mutate(Month_f = ...)` overwrites the built-in dataset for all
  later chapters; `mean_sd()` from ch. 7 is overwritten (different signature); `data <- data.frame(...)` masks `utils::data`.
- **Deprecated / superseded**: `size` in `element_line()`/`element_rect()` and in `annotate("segment")` (→ `linewidth`;
  these are the lifecycle findings), `gather()`, `aes_string()` (shown as the "rule"), `!!sym()` (current: `.data[[var]]`),
  `geom_bar(stat = "identity")` (→ `geom_col()`), `%>%`, `summarize(.groups)`, `T`, `ordered = T`.
- **Errors**: "I carried out a log2-transformation" but `scale_y_log10()` is used; "`geom_rectangle()`" does not exist
  (`geom_rect()`; its alpha "problem" is one rectangle per data row); the polar-plot error bars use the SE of all values
  (meaningless); the for-loop section's closing "rules" say to use `aes_string()` and `do.call()`, which the code above
  no longer does; `par(mfrow)` is shown with ggplot (has no effect); the PTSD text says tidying is "in the next chapter"
  (tidyr now comes before).
- **Overlap with ch. 5**: labels (empty "Labels" section), themes, log scales, `theme_set()`; panels with gridExtra
  (global decision: patchwork).
- **Reproducibility**: simulated data (hex, secondary axis) without `set.seed()`; the secondary-axis example uses dummy data.
- **Missing**: ordering categories in plots (forcats: `fct_reorder()`, `fct_infreq()`, `fct_relevel()`) is taught nowhere
  in the book; plots for many variables the tidy way (`pivot_longer()` + `facet_wrap()`); `.data[[var]]` in functions.
- **Base-R reading**: `read.delim(system.file(... ggpubr))`, `read.table(..., dec = ",")` for the distress data.
- **Hygiene**: unnamed setup chunk; `####`/`#####` headings; no goals box / key points; DT/kableExtra loaded but unused;
  STHDA text "copied and adapted"; `M =`, `DF`; typos (caried, surprisingle, explicitely, tweeking).
- **Exercises (18/19)**: Eye colors: the data file is `;`-separated and has a 12th column `location`, but the text shows
  commas and 11 columns and the solution reads it with `read_csv()` and an 11-letter `col_types` (would fail; all
  solutions `eval = FALSE`); `recode_factor()` (superseded) with `~ .x`; base-heavy `majority()`; typo "obesrved".
  Bacterial growth: the exercise is in "Package ggplot2 revisited" (ch. 18), its solution in "Working with date-time
  data" (ch. 19); `read.table()`; `hour(seconds_to_period(...))` drops whole days (wrong after 24 h).
Decisions (2026-12-14): "Plot panels from for loops" → "Plots for many variables" (pivot_longer + facet_wrap, then a
plot function with `.data[[var]]` + `patchwork::wrap_plots()`; no gridExtra, no base R); additions: ordering categories
with forcats and labels on points (`geom_text()`/`geom_label()`; ggrepel only mentioned) — not stat_summary, not lines
per subject (confirmed); extension packages kept, modernised (+ ggplot-native balloon plot); polar example dropped
(one sentence), secondary axis on real data (airquality) with a caution box + facet alternative; Eye colors exercise
fixed and modernised, all evaluated; section move: Bacterial growth exercise → new "Working with date-time data"
section in ch. 18 (fixed in the ch. 13 step).
Step "ch. 12 (ggplot2 revisited)" done (2026-12-14): chapter rewritten: goals box; binning (`set.seed()`, points vs hex
with patchwork); many values per x (lines per chick, boxplots, `geom_pointrange()` + `position_dodge()` on
`factor(Time)`; the log2/log10 error fixed); ordering categories with forcats (table + `fct_reorder()`,
`fct_rev(fct_infreq())`); labels on points (`geom_label()` on a subset; ggrepel mentioned); plots for many variables
(`pivot_longer()` + `facet_wrap(scales = "free")`, plot function with `.data[[var]]`, loop + `wrap_plots()`);
categorical data (`geom_col(position = "dodge")`, native balloon plot with `scale_size_area()`); extension packages
(ggpubr, corrplot, GGally, ggExtra; with `pkg::fun`); secondary axis on airquality with a caution box and a faceted
alternative (polar example dropped); theme elements table + `linewidth`; annotations (`geom_rect()` vs `annotate()`
explained); PTSD case study with readr (decimal comma), `pivot_longer()`, `mean_plus_minus_sd()` (no longer overwrites
ch. 7's `mean_sd()`), conclusion checked against the data; key points. Built-in datasets are no longer modified
(local `aq`, `car_models`). Exercises: Eye colors rewritten A–F (readr with `;` and `na = "-"`, pivot, `case_when()`,
majority vote with `slice_max()`, `geom_count()`, `fct_infreq()` bar chart), all evaluated; Bacterial growth moved
under a new "Working with date-time data" heading in ch. 18 (fix in the ch. 13 step). Build: bs4_book OK (1.6 min,
697/698), ch. 12 and the Eye colors solutions 0 errors / 0 warnings; lifecycle 6 → 3 (rest in ch. 15); base-R reading
10 → 8; unnamed chunks 45 → 44.

### 2026-12-14: review of ch. 13 (Working with date-time data)
Findings:
- **Data not used as designed**: `time_series_drug_test.txt` was generated (data step) around the end of summer time
  (Sun 26 Oct 2025, Europe/Amsterdam: the night of 25/26 is one hour longer) and with one missing response; the chapter
  ignores both. Time zones / DST are not covered at all, and the missing value silently gives `NA` means.
- **Bugs**: `summarize(mean = median(response))`; `lag()` without `arrange()`; `mutate(date = dmy(ts$date))`
  (`ts$` inside mutate); `error = TRUE` on chunks that give no error; `linetype = subject` with 12 subjects;
  "doesn't care I have a typo in my format string" presented as a feature; the setup chunk is called `setup-stringr`.
- **Book-wide**: the object `ts` masks `stats::ts()` and persists into later chapters.
- **Reading**: `read.table(..., as.is = 2:3)` → readr (base-R check finding); `as_tibble()` afterwards.
- **Missing**: Date vs date-time (POSIXct) types; `make_date()` / `make_datetime()`; time spans (difftime and its
  automatic units — a classic pitfall; `time_length()`, durations vs periods), only mentioned as "outside the scope";
  `floor_date()` / `round_date()` for grouping; date axes (`scale_x_datetime(date_breaks, date_labels)`); base R
  equivalents (`as.Date()`, `as.POSIXct()`, `format()`, `difftime()`).
- **Text**: "expensive package" (extensive), "baser R", "I included a library statement at the top of this document";
  an in-text exercise ("As practice, you could try ... corrected values") without solution; `fast_strptime(lt = F)`
  detail; `%>%`, `group_by()`+`summarize()`, `T`; no goals box / key points. Broken cheat sheet link `graphics/lubridate.pdf`.
- **Exercise Bacterial growth** (ch. 18/19, now under "Working with date-time data"): `read.table()`; `unite(sep = "@")` +
  `dmy_hm()`; `hour(seconds_to_period(...))` keeps only the hour component (drops days and minutes; the data span 14 h,
  so it happens to work); secondary axis with `coeff <- 1`; all `eval = FALSE`. It is the only date-time exercise.
Decisions (2026-12-14): additions = time spans (difftime units pitfall, `time_length()`, durations vs periods),
building & reading dates (Date vs POSIXct, `make_date()`/`make_datetime()`, readr `col_date()`), and time zones &
summer time (added after a check: the drug test data spans the end of summer time); not: rounding & date axes.
"lubridate ↔ base R" table in the chapter. No lubridate cheat sheet (broken link removed). Exercises: Bacterial growth
fixed and evaluated + a new drug-test exercise (hours since the first measurement across the summer-time change,
treated response corrected by the control mean).
Step "ch. 13 (date-time)" done (2026-12-14): chapter rewritten: goals box; Date vs POSIXct; drug test data read with
readr (`time` becomes `<time>`, so `dmy_hms(paste(date, time))`), with a deliberate "mutate order" pitfall example;
`ymd()` family, `parse_date_time(orders = )` with the format letters, `make_date()`, readr `col_date(format = )`;
time zones and summer time on the drug test data (UTC 8.8 h vs Europe/Amsterdam 9.8 h across 25/26 Oct),
`with_tz()` / `force_tz()`; parts table; difftime units pitfall + `time_length()`; hours since start per subject;
durations vs periods (`ddays(1)` vs `days(1)` across the DST change, `months(1)` → NA); "lubridate ↔ base R" table;
key points. `ts` renamed to `drug_test`; missing response handled with `na.rm`. Exercises: Bacterial growth rewritten
(readr, `dmy_hms()` with tz, `time_length()`, two-axis plot + panels) and new Drug test A–D (gaps per night showing
the extra hour, control-corrected responses via a join, plot); all evaluated. Build: bs4_book OK (1.5 min, 700/701),
date-time page only the intended warning, solutions 0 errors / 0 warnings; base-R reading 8 → 6.

### 2026-12-14: review of ch. 14 + 15 (EDA I + II) — review done, decisions pending
Findings (data claims checked with readr on the local files):
- **Errors in ch. 15**: smoker percentage `length / sum` = 6.98 shown as "%" (correct: 123 of 845 answered = 14.6 %);
  "the zero-years smoking is absent" is an artifact of `ylim(0, 50)`, which drops the bar of 722 zeros; "packs per year
  ... cannot be" ignores the standard unit **pack-years** (smokers: median 1.2, max 37, plausible); `my_outlier()` uses
  median + 1.5 IQR, not the boxplot rule Q3 + 1.5 IQR (114 vs 68 "outliers"), so the jittered points do not match the
  boxplot; the four targets are called "explanatory variables" (they are dependent; ch. 14 says "dependent or
  explanatory"); "read as Factor" (character since R 4.0); "tidyverse reading was not dealt with in this course" (ch. 4b
  now); broken inline code `{r nrow(data)}`; broken chunk header `{r \nmap`; hard-coded "row 4 is dodgy".
- **Missed EDA points in the data**: 799 of 858 rows have at least one NA (the STD time columns are 92 % NA), so a
  blanket `drop_na()` is a trap; `STD_cervical.cond` and `STD_aids` are constant (all 0); `STDs.number` has 105 NA.
- **Errors in ch. 14**: "9 attributes + class label" vs "8 attributes" (the file has name + 8 + class = 10 columns);
  R² claim not computed (mcg/gvh: r = 0.58, R² = 0.34); `options(digits = 2)` inside the chapter (global rule).
- **Unfinished (ch. 15)**: contingency table "TO BE DONE", empty k-means, hierarchical clustering "TO BE DONE";
  `ggbiplot` (only use; DESCRIPTION); xor simulation without `set.seed()`.
- **Outdated code**: base-R reading (ch. 14: 2×, ch. 15: 3×), base `boxplot()` loop, `aggregate()`, `!!sym()`, gridExtra,
  `gather()`, `summarise_at()`, external vector in `select()` (lifecycle warning), `%>%`, `T`, `ylim()` that drops data,
  `for` loop with `as.logical()` instead of readr `col_types`; object `data` masks `utils::data()`, `df`, `tmp`.
- **Overlap with ch. 12**: binning (`geom_hex`/`geom_bin2d`), `GGally::ggpairs()`, correlation matrices, plots for many
  variables (pivot_longer + facet_wrap): the EDA chapter should apply these, not re-teach them.
- **Didactics / exam**: no explicit EDA workflow or checklist; two chapters split on "base R vs tidyverse" (weak);
  `####` headings, 42 unnamed chunks (ch. 15), no goals box / key points, "Wikipedia" quote; no EDA exercises in ch. 18/19.
Decisions (2026-12-14): one chapter `14-eda.Rmd` (`#eda`, title "Exploratory Data Analysis"; 15-eda-2.Rmd deleted,
ch. 5 link updated); cervical cancer = main case study, yeast = shorter second case study (numeric predictors vs a
class); `## An EDA checklist {#eda-checklist}` reference table right after the introduction; advanced part = short PCA
(`prcomp()` + ggplot of scores + explained variance; ggbiplot removed from DESCRIPTION), clustering one sentence;
variable engineering = `cut()`, log transform, min-max and `scale()` with `mutate(across())`, dummy coding one sentence;
binning section dropped (link to ch. 12 #binning); density plots per class on the yeast data, XOR problem as a caution
box with `set.seed()` (iris dropped); no EDA exercises; gridExtra → patchwork, then gridExtra out of DESCRIPTION.
Step "EDA (ch. 14 + 15)" done (2026-12-14): one chapter `14-eda.Rmd` (`#eda`); 14-eda-1.Rmd and 15-eda-2.Rmd deleted,
ch. 5 link updated. Goals box; introduction (EDA serves the research question, domain knowledge, EDA report in R
Markdown); `## An EDA checklist` (10 steps × questions × functions). Cervical cancer case study: codebook (rewritten in
snake_case: `name`, `type`, `full_name`), readr in iterations (26 text columns → `na = "?"`, codebook names), 0/1 check
with `if_any()` before `as.logical()`, labels from the codebook (named vector, `as_labeller()`); verification (codebook
"int" columns hold fractions, constant columns removed); missing data per column, missing in blocks, the `drop_na()`
trap (59 of 858 rows); one variable at a time (boxplot + jitter, extreme values, `is_outlier()` with the boxplot rule,
only outliers jittered per group); smoking (14.6 %, consistency check, `ylim()` vs `coord_cartesian()` caution,
pack-years: packs per day median 0.25); recoding (`cut()` with `(-Inf, 0]` = never, log10, min-max and z-score with
`across()` + named list; dummy coding as a note); targets (counts, phi correlation heatmap, contingency table; biopsy
chosen); relations (overplotting, jitter + alpha, reusable layer list, the effect of one extreme point, r = -0.15 /
-0.12; binning → link to ch. 12); vs the dependent variable (boxplots via pivot_longer + facets, percentages per group).
Yeast case study: readr (`read_delim(":")` + `col_names`), verification (documentation error: EXC 35 vs 37, sum 1486;
22 exact duplicates removed with `distinct()`), histograms per variable, erl/pox almost constant, ggpairs (R² = 0.34),
boxplots per class with `fct_infreq()`, class means, density per class with `fct_lump_n()`, XOR caution box with
`set.seed()`, PCA (`prcomp(scale. = TRUE)`, scree plot, loadings, scores plot; clustering one sentence). Key points.
`%+%` (deprecated in ggplot2 4.0) avoided. Data: leading space removed from the `erl` label in
`yeast_attribute_info.txt`; catalog "used in" → EDA. DESCRIPTION: gridExtra and ggbiplot removed, renv.lock
re-snapshotted (ggbiplot, ggarrow, polyclip out; gridExtra stays as an indirect dependency). Build: bs4_book OK
(1.4 min, 690/690), EDA page 0 warnings / 0 errors, all cross-references resolve; unnamed chunks 44 → 3 (ch. 16, 17,
solutions), base-R reading 6 → 0, lifecycle 3 → 0 (the 3 reported came from the stale `_book/eda-2.html`, now removed).

### 2026-12-15: review of ch. 16 (Adding interactivity) — review done, decisions pending
Findings:
- **Bugs in the Shiny examples**: the slider "Bandwidth adjustment" is passed to `bw =` (the bandwidth itself; should be
  `adjust =`); `selectInput()` returns text, so `bins = input$n_breaks` gets `"20"`; `..density..` (→ `after_stat()`);
  `print(plt)` inside `renderPlot()` is not needed; `shinyAppDir("./autoimmune_cohort_analysis/")` points to a folder
  that exists nowhere (the demo repo has `app-3-autoimmune_cohort_analysis`); `formula = "y ~ x"` as a string;
  `output$x = ` (style); "regression method" offers `glm` (same line as `lm` here).
- **Unfinished text**: empty link "download the markdown [here]()", "`runtime: shiny` (instead of )", `$input$bw_adjust`;
  typos (toherwise, rather then, "a widgets"); the claim that only the inline app can be run as a separate chunk.
- **Missing / outdated**: `ggplotly()` (turn an existing ggplot interactive: the obvious route in a ggplot book) is not
  mentioned; DT tables (used throughout the book via `show_table()`) are never explained; the standard standalone app
  (`app.R` with `ui` + `server` + `shinyApp()`, Run App) is not shown, only `runtime: shiny` documents (niche) and inline
  apps; `reactive()` is not covered; current layouts (bslib `page_sidebar()`) not mentioned; Quarto `server: shiny` /
  shinylive not mentioned.
- **Material outside the book**: the working examples live in the external repo `MichielNoback/davur_shiny_material`
  (app-0 … app-6); the chapter names only app-1 and app-2. Not available offline.
- **Hygiene**: no chapter ID (`#adding-interactivity` by default), `##` headings without IDs, one unnamed chunk,
  misnamed chunk `tabsets`; setup chunk loads shiny although no Shiny chunk is evaluated; no goals box / key points;
  no exercises. Screenshots (2024) will change if the examples change (shot list).
- **Offline**: plotly's JS is bundled in `_book/libs` (works under `file://`); links to GitHub and Mastering Shiny are
  further reading only.
Decisions (2026-12-15): chapter ID `#interactivity`. Order: interactive plots (`ggplotly()` first with custom tooltips,
`plot_ly()` short) → interactive tables (DT) → crosstalk (linked plotly + DT, no server) → ggiraph (added to
DESCRIPTION) → htmlwidgets overview table (heatmaply, visNetwork, leaflet, dygraphs, reactable; no examples) → Shiny in
a document (`runtime: shiny`, inputs/outputs/reactivity, old example fixed; inline `shinyApp()` and `shinyAppDir()`
merged in as a ### subsection) → standalone app last ("for the curious"; not a learning outcome) with its example app
in this repo (copied into `_book` for offline download) → `## Further reading` (merges "More examples" and "Mastering
Shiny"; external repo with all apps listed) → key points; shinylive one note (needs internet). Exercises: two small
ones in ch. 18/19 (ggplotly with a tooltip; extend the example app with one input, solution `eval = FALSE`).
Step "ch. 16 (interactivity)" done (2026-12-15): chapter rewritten (`#interactivity`): goals box; widgets vs Shiny;
penguins data; `ggplotly()` with custom tooltips (`text` in the `aes()` of `ggplot()`: no unknown-aesthetic warning),
`plot_ly()` short; DT (`rownames`, `filter = "top"`, `pageLength`, `formatRound()`); crosstalk (`SharedData`, `bscols()`,
`highlight()`, `filter_select()` mentioned); ggiraph (`geom_point_interactive()`, `tooltip`, `data_id`, `girafe()`);
htmlwidgets table (heatmaply, visNetwork, leaflet, dygraphs, reactable; not installed); Shiny in a document
(`runtime: shiny`, Quarto `server: shiny`, inputs/outputs/reactivity, faithful example fixed: `adjust =`,
`as.numeric(input$n_breaks)`, `after_stat()`, no `print()`); inline `shinyApp()` + `shinyAppDir()` as a ### subsection;
standalone app last, with the example app `shiny/faithful-app/app.R` (bslib `page_sidebar()`, `reactive()`, shown
via `readLines()`; tested with `testServer()`) linked so bookdown copies it into `_book`; shinylive note; Further
reading; key points. Widgets in the book use a display chunk (`eval = FALSE`) + a hidden `show_interactive()` /
`show_table()` chunk, so students see plain code. DESCRIPTION: ggiraph added (renv.lock: ggiraph 0.9.9 + font deps).
`figures/shiny_example_3.png` removed (no longer used). Exercises: new section "Adding interactivity" in ch. 18/19:
Interactive air quality A–B (evaluated) and Extend the Shiny app A (checkbox; solution `eval = FALSE`, tested with
`testServer()` on a copy). Build: bs4_book OK (1.8 min, 710/710), ch. 16 page 0 warnings / 0 errors, 8 widgets
rendered; unnamed chunks 3 → 2 (ch. 17, solutions), base-R reading 0, lifecycle 0. Stale `_book/adding-interactivity.html`
removed.

**Shot list for ch. 16** (same file names, so no code change is needed; general rules as in the index + ch. 2 list)
1. `figures/shiny_example_1.png` — the Shiny document of section "Inputs, outputs and reactivity" (faithful, the fixed
   code: light green bars, `adjust`), run with "Run Document"; both inputs and the plot visible.
2. `figures/shiny_example_2.png` — the inline CO2 app (label "Smoothing method", choices loess/lm) in a running document.
3. `figures/shiny_input_output.png` — keep (the input ids `n_breaks` / `bw_adjust` are unchanged); optionally redo with
   the new light-green plot.
Optional (new; I add it to the text when it exists):
4. `figures/shiny_faithful_app.png` — the standalone app `shiny/faithful-app` running (sidebar with three inputs, text and plot).
Ch. 16 screenshots made by Claude (2026-12-15, user's request): `tools/screenshots/make_shiny_screenshots.R` runs the
Shiny documents `tools/screenshots/faithful_document.Rmd` and `co2_inline_app.Rmd` (same code as the chapter) and
`shiny/faithful-app` in background R processes and photographs them with chromote (headless Chrome, device pixel
ratio 2, so the Shiny plots are sharp). Lessons: `rmarkdown::run()` serves the whole folder (ask for the document by
name, else you get the alphabetically first one); webshot2's `zoom` enlarges the page but Shiny still draws its plot at
1x (blurry), hence chromote with `setDeviceMetricsOverride(deviceScaleFactor = 2)` + `screenshot(scale = 2)`.
chromote/webshot2 are installed in the project library but not in DESCRIPTION/renv.lock (tooling). Shots 1, 2 and 4
of the ch. 16 shot list are done (4 added to the standalone-app section); shot 3 (`shiny_input_output.png`) kept.
The RStudio screenshots (index + ch. 2) still need the user (real RStudio GUI).

### 2026-12-15: review of ch. 17 (Packages) — review done, decisions pending
User: optional chapter, a cursory introduction; the subject is covered in depth by the book *R Packages* (r-pkgs.org).
Findings:
- **Errors**: "one of them your own" (none); the text says the data documentation ends with an `@export` tag, but it
  has none, and datasets must not be exported that way (`LazyData` does it); `License: use_mit_license()` copied into
  DESCRIPTION literally is invalid (run `usethis::use_mit_license()`); tidyr in `Imports` although only `data-raw/`
  (build-ignored) uses it; `ggplot::` typo; `.gitignore` advice includes `*.Rproj`; `Version: 0.0.1.000`; `.Rd` called
  "LaTeX format"; "which package I the function", "files.folders".
- **Package code**: `plot_growth_curves()` prints the plot and returns nothing (`@returns Nothing`); returning the ggplot
  is the convention (users can add layers); bare column names in `aes()` give an R CMD check NOTE ("no visible binding")
  — `.data$minutes` is the package way; `se = F`, formula as a string.
- **Missing (workflow)**: `usethis::use_r()`, `use_package()` (instead of editing Imports by hand), `use_mit_license()`,
  `devtools::check()`, testing (`use_testthat()`, `use_test()`), `devtools::install()`; installing from GitHub with
  `pak::pak()` / `remotes::install_github()` (devtools works too); `use_git()` / `use_github()` shown only as an aside.
  No overview table of the development cycle (load_all → document → check), which would be the findable summary.
- **renv**: not taught anywhere in the book (proposal G); ch. 4b has RStudio projects and `here`.
- **Hygiene**: one unnamed chunk; `##` headings without IDs; no goals box / key points; `RoxygenNote: 7.2.3`; two
  screenshots (`growth_data_help.png`, `growth_data_plot.png`) of 2024; no exercises.
Decisions (2026-12-15): trimmed walkthrough of the growth-curve demo package as the thread, fixed, with the usethis
helpers and pointers to R Packages per step; a `##` reference table of usethis/devtools functions; order: creating a
package (Prerequisites merged in) → function + documentation → data (moved after functions) → check & test
(`devtools::check()`, NOTE/WARNING/ERROR, the `.data` fix; `use_testthat()` + one `test_that()`) → sharing → reference
table → `## Reproducible package versions: renv` (init, install, snapshot, restore, status, what to commit) → key
points; title "Packages and renv"; one-sentence pointer to renv from ch. 4b's RStudio-projects section. Figures: the
growth plot generated live in the book; the help page photographed headless from the rendered Rd (tools/screenshots).
No exercises.
Step "ch. 17 (packages + renv)" done (2026-12-15): chapter rewritten as "Packages and renv" (cursory; links to the
R Packages chapters per step): goals box; creating a package (devtools/usethis install merged in, `create_package()`,
folder structure, `use_mit_license()`); a function (`use_r()`, three rules: no `library()` / `use_package()` +
`pkg::fun()`, return values, don't change settings; returns the ggplot) and roxygen documentation (`@export`,
`document()`, `load_all()`); data (`use_data_raw()`, `use_data()`, tidyr not in Imports, data documented without
`@export`; help page screenshot; plot generated live in the book); checking (`check()`, ERROR/WARNING/NOTE, the real
"no visible binding" NOTE fixed with `.data` via `use_package_doc()` + `use_import_from("rlang", ".data")`) and
testing (`use_testthat()`, `use_test()`, one `test_that()`); sharing (`install()`, GitHub with `use_git()`/
`use_github()`, `pak::pak()` / `remotes::install_github()`, CRAN one line); function reference table; renv section
(why, `init/install/snapshot/status/restore`, what to commit, projects vs packages note); key points. All package code
verified by building the package (check: 1 NOTE → 0 notes; tests PASS 3). New tool
`tools/screenshots/make_package_screenshots.R` (builds the demo package in a temp folder, check + test, photographs
`?growth_data` from `Rd2HTML`); `figures/growth_data_plot.png` removed (plot is live). Ch. 4b: one sentence pointing to
renv in the RStudio-projects section. Tooling packages (usethis, devtools, testthat, chromote, webshot2) installed in
the project library, not in DESCRIPTION/renv.lock. Build: bs4_book OK (3.1 min, 716/716), ch. 17 page 0 warnings /
0 errors; unnamed chunks 2 → 1 (Basic R solutions), base-R reading 0, lifecycle 0.
Fix (2026-12-15, user: generated screenshots ran out of the text column): bs4_book (Bootstrap 4) does not limit plain
images, and the generated screenshots are 1800–2200 px (device pixel ratio 2). `style.css` now has
`img { max-width: 100%; height: auto; }`. Measured in headless Chrome at a 1300 px window: text column 720 px, all
images ≤ 674 px (also `RStudio_screen3.png`, 1400 px, which overflowed before). Build OK (716/716).

### 2026-12-15: file renumbering
Decided: file number = chapter number, names match the chapter titles; `index.Rmd` stays; appendices stay 90-93.
Renamed with `git mv` (history kept). Earlier log entries use the old names.

| Old | New |
|-----|-----|
| 03-R-basics.Rmd | 03-basic-r.Rmd |
| 04-complex-datatypes.Rmd | 04-factors-lists-dataframes.Rmd |
| 04b-reading-writing-data.Rmd | 05-reading-writing-data.Rmd |
| 05-ggplot-first.Rmd | 06-ggplot2-basics.Rmd |
| 06-build-in-functions.Rmd | 07-statistics-functions.Rmd |
| 07-flow-control-scripting.Rmd | 08-flow-control.Rmd |
| 10-data-mangling-dplyr.Rmd | 09-dplyr.Rmd |
| 10b-dplyr-advanced.Rmd | 10-dplyr-advanced.Rmd |
| 10c-tidyr.Rmd | 11-tidyr.Rmd |
| 11-regex-text-processing.Rmd | 12-regex.Rmd |
| 12-advanced-ggplot.Rmd | 13-ggplot2-revisited.Rmd |
| 13-date-time.Rmd | 14-date-time.Rmd |
| 14-eda.Rmd | 15-eda.Rmd |
| 17-packages.Rmd | 17-packages-renv.Rmd |
| 18-exercises_base.Rmd | 18-exercises.Rmd |
| 19-exercises_base-solutions.Rmd | 19-solutions.Rmd |

Unchanged: index.Rmd, 02-toolbox.Rmd, 16-interactivity.Rmd, 90-93. Updated with it: `tools/book_checks.R` (base-R
reading allowed in 05-…), the download link in ch. 18, README, CLAUDE.md. HTML page names come from the chapter IDs
and titles, so the URLs of the published book do not change.

### 2026-12-15: investigation "floating menus" (book TOC left, "On this page" right)
- bs4_book already makes both sidebars sticky: `.sidebar-book` (left, the book TOC) from 992 px window width,
  `.sidebar-chapter` (right, "On this page") from 768 px (`libs/bs4_book-1.0.0/bs4_book.css`). Below 992 px the book
  TOC is a collapsible menu at the top (by design); below 768 px both are collapsed.
- The live site (michielnoback.github.io/rbook, 2024) behaves like that: measured in headless Chrome, both sidebars
  `position: sticky`, top 0 after scrolling.
- **Regression in the current build**: both sidebars are `position: relative` and scroll away. Cause: crosstalk's
  `bscols()` (ch. 16, commit d790a2a) adds the HTML dependency `bootstrap-grid-3.4.1/bootstrap-grid.min.css` (a
  Bootstrap 3 grid); bs4_book puts every dependency on every page, and this file loads after `bs4_book.css`, so its
  `.col-md-3 { position: relative }` (same specificity) overrides the sticky rule. It also shifts the layout a little
  (left sidebar 41 vs 31 px from the edge).
- Both fixes tested on a copy of `dplyr.html` at 1300/1000/800 px: removing the grid stylesheet, or re-asserting
  `position: sticky` in `style.css` (loaded last), make both sidebars sticky again.
Fix (2026-12-15, user's choice "remove the grid + CSS guard"):
- Ch. 16 crosstalk example: the hidden render chunk stacks plot and table with `htmltools::tagList()` instead of
  `bscols()` (the displayed code still shows `bscols()`, with a sentence why the book stacks them). The Bootstrap 3
  grid stylesheet is no longer referenced by any page.
- `style.css`: guard rules that keep `.sidebar-book` (>= 992 px) and `.sidebar-chapter` (>= 768 px) sticky if a future
  widget brings such CSS again.
- Wide content found while checking: DT tables now scroll horizontally (`show_table()` adds `scrollX = TRUE` by default;
  the DT options example in ch. 16 shows it too); the Datasets appendix file names get zero-width spaces after `_` so
  they can wrap. Tried and rejected: `main td { overflow-wrap: anywhere }` (squeezed narrow columns).
- New tool `tools/check_layout.R`: headless Chrome at 1300 px over every `_book` page; reports whether both menus are
  sticky and whether any widget/table/image is wider than the text column. Result: all 24 pages OK.
  Narrower windows: at 1000 px both menus are sticky; below 992 px the book TOC becomes bs4_book's collapsed top menu
  (by design) and "On this page" stays sticky down to 768 px.

### 2026-12-15: body font size
bs4_book sets `body` to 18px from 992 px, next to 14.4px menus. Decided (user): the middle part gets the browser default,
`main { font-size: 1rem; }` in `style.css` (text 16px, code 14px; menus unchanged). Layout check: all pages OK.

### 2026-12-15/16: figure annotation scan (done 2026-12-16)
User's request: scan all generated plots and suggest improvements: caption (`fig.cap`), x- and y-axis labels with
quantity and unit, overlapping x-axis labels. The step-by-step build-ups are intentionally unannotated at first.
Scan: 123 generated PNGs of the 2026-12-15 build (contact sheets, script in the session scratchpad; older PNGs of
removed chunks linger in `_book/DAVuR_files/figure-html/`). 33 had a caption.

Decisions (user, 2026-12-15):
- **Captions**: every standalone figure in the main text (ch. 2-17, appendices) gets a `fig.cap`. Not: build-up steps
  (first ch. 6 plots before `labs()`, PTSD case study steps, first base-graphics plots), reference charts (color names,
  palette, shapes) and solution plots (existing solution captions stay).
- **Axis labels**: quantity + unit on axes and legend titles, in the main text **and** the solutions. Toy data
  (dose/response, simulated x/y) keeps generic quantities (but known units, e.g. "Dose (mg)", are added).
  Not: build-up steps and the deliberate mistake `color-scope-1`.
- **Overlapping category labels**: `guides(x = guide_axis(angle = 45))`.
- **Log-axis ticks**: `scales::label_number(drop0trailing = TRUE)` instead of 1e-01.
- Other fixes (agreed as defaults): yeast histograms fewer breaks; yeast pairs plot larger with smaller tick text;
  duplicate legends merged (`many-y-lines-boxes`, `ggpubr-balloon`); ch. 16 `plot_ly()`/linked plot axis titles.

Done:
- **ch. 6 + its solutions** (2026-12-15): 27 new captions (31 numbered figures); labels/units on dose-response
  (`dr_plot` now carries `labs()`), density, bar positions, color scales (`penguin_plot` legend "Species");
  `barplot1` genus names rotated + one sentence on `guide_axis()`; `scales-log` with `label_number()` + one sentence on
  scales label functions; both added to the function table. Solutions: Theoph legend no longer clipped (taller
  figure; the exercise asks for color = Dose, linetype = Subject, so the cluttered legend is the point), Dose unit
  (mg/kg); orchard sprays labels (help page gives no unit: "Decrease in solution volume"); global temperature
  "Temperature anomaly (°C)". Known cosmetic point: in `barplot1` the left x title "Island" sits as low as the
  rotated right axis (patchwork aligns the panels).
- **ch. 13** (2026-12-15): 18 new captions (22 numbered figures; the PTSD steps already had theirs). A named vector
  `air_labels` (new chunk `air-labels`) holds the airquality labels with units; used by `facet_wrap(labeller =
  as_labeller(air_labels))` (many-vars, secondary-axis panels), by the plot function (new argument `x_label`) and by
  `ggpairs(columnLabels = , labeller = label_wrap_gen(12))`. `fct-reorder-demo`: feed names at 45° (`&` on the
  patchwork), "Weight (g)". `many-y-lines-boxes`: units, one Diet legend (`guides(color = "none")` on the lines).
  Hair/eye plots: "Number of students", axis titles. `ggpubr-balloon`: size and fill merged into one legend
  (same title + `guide_legend(reverse = TRUE)` for both) and axis titles switched on again (ggballoonplot blanks
  them), with two sentences of explanation. Key points mention `as_labeller()`.
- **ch. 15** (2026-12-15): `eda-xor` got the only missing caption (inside the attention box) and labels.
  Facet tick labels of neighbouring panels touched at 1.0|0.0: `eda-yeast-histograms` breaks 0.25/0.5/0.75,
  `eda-yeast-pairs` breaks 0.25/0.75 (added to the ggmatrix, applies to every panel; `message = FALSE` hides the
  "Scale for x is already present" messages), smaller tick text, variable labels from `yeast_labels` wrapped
  (`label_wrap_gen(10)`). Labels: log-transform histograms, smoking histograms ("Number of smokers"), yeast boxplots
  and density ("Mitochondrial score").
- **ch. 16** (2026-12-15): `plot_ly()` axis titles via `layout(xaxis = list(title = ...))` (+ one sentence),
  linked crosstalk plot gets `labs()`. Checked in the widget JSON of `_book/interactivity.html` (all four plotly
  widgets have "Bill length (mm)" / "Bill depth (mm)"). No captions: the figures are htmlwidgets (knitr gives them
  no `fig.cap` numbering) and each is introduced by its section text.
- **Remaining captions + solution labels** (2026-12-16): captions in ch. 4 (2), 5, 7 (3), 8, 9, 14, 17 and appendix 92
  (8; not the bare first `base-plot-1` and the `base-parameters` reference chart). `eye-color-3` got `labs()`.
  Solutions: lung deaths ("Deaths of", "Deaths per month"), bacterial growth: "Glucose concentration" (the fictitious
  data file gives no unit, so none is shown), facet labels via `as_labeller()`. `base-barplot-2`: y label, and
  `ylim = c(0, 16)` so the legend no longer covers the chemistry bar. Not captioned by policy: solution plots
  (incl. `sol-whale-d` in appendix 93), build-up steps, reference charts, htmlwidgets.
  Result: 96 numbered figures (ch. 2: 3, 4: 2, 5: 1, 6: 31, 7: 3, 8: 1, 9: 1, 11: 1, 13: 22, 14: 1, 15: 16, 17: 1,
  92: 8, solutions: 8 existing).

### 2026-12-16: publishing to GitHub Pages (`rbook`, branch `gh-pages`)
- Decisions (user): old page names of the 2024 site get no redirects (they 404); publish now, the offline fixes come
  later with the exam copy; clone path `../rbook_site` with env override `RBOOK_SITE_DIR`; only `gh-pages` is
  updated (`main` of `rbook` is a stale 2023 copy, left alone); every build is tagged for an easy rollback.
- `tools/publish.sh prepare | commit | push | status`: clean build (detached, with watcher), `rsync --delete` into the
  clone (keeps `.git`, adds `.nojekyll`, drops `.DS_Store`), change summary; commit and push each ask for "yes".
  Site files are committed byte for byte (`core.autocrlf=false`, `core.safecrlf=false` for the clone only: the user's
  global `safecrlf=true` refused CRLF data files).
- First publish: `publish-20261216-1044` (site commit 1299a60, source 5147a31); the 2024 site is tagged
  `site-before-publish-20261216-1044`. 474 files changed; 11 old pages removed, 11 new. Checked live: index and eda
  200, old `flow-control-and-scripting.html` 404, 31 figure captions on the ggplot2 page.

### 2026-12-17: offline exam copy, step 1 (offline book) done
- Decisions (user): own template (one build = website + exam copy); MathJax 3 local; external function links stay,
  Datasets appendix keeps linking file names to the local `data/` copy (was already so); exam zip to `dist/`
  (git-ignored); JS libraries downloaded at build time into the git-ignored cache `.vendor-cache/`; no CI and the
  Dockerfile is removed (step 2); automated browser test plus a manual check by the user.
- Found: the remote loads were 4 cdnjs scripts (clipboard 2.0.6, fuse 6.4.6, autocomplete 0.38.0, mark 8.11.1), the
  Font Awesome kit (kit.fontawesome.com) and MathJax 2.7.9; search `fetch('search.json')`. The downloaded files'
  hashes equal the SRI values in bookdown 0.48's template, so the book uses exactly the same library files as before.
- Built: `templates/bs4_book.html` (`template:` in `_output.yml`; header lists the 3 changes), `tools/offline_book.R`
  (pinned URLs + SHA-256, cache, Font Awesome 6 from the R package fontawesome 0.5.3, `search_index.js`), a `file://`
  fetch shim in the template (lazy-loads `search_index.js` on the first search; over http the normal fetch is used),
  MathJax 3.2.2 tex-svg with a MathJax 3 port of bookdown's footnote-popover code, build checks template-drift,
  offline-html and local-links (`tools/book_checks.R`), `tools/test_offline.R` (chromote, network off).
- Verified: clean bs4_book build OK (717/717 chunks), all checks OK; the checks find planted faults (CDN script,
  protocol-relative CSS, missing data file). Browser test ALL OK: 23 pages, 0 network requests, 0 JS errors,
  35 formulas on 6 pages rendered, Font Awesome loaded, search hits for 3 queries; on a deliberately broken copy
  (no search index, no mark.js, no fonts) it fails on each. Over http (local server) search still fetches
  `search.json` and no external request is made.
- Note: the first search right after focusing the box returns nothing if typed before the index is loaded (same as
  stock bs4_book); the next keystroke gives results.

### 2026-12-17: offline exam copy, step 2 (zip, Docker, republish) done
- `tools/publish.sh zip`: `git archive` of the committed site clone at its publish tag into
  `dist/davur-book-<YYYYMMDD-HHMM>.zip` (one top folder, without `.nojekyll`), then unpacks it into a temporary folder
  and runs `tools/test_offline.R` on it; a failing zip is removed. Trial on the old 2026-12-16 site: rejected (CDN
  requests, no math, no search), as expected.
- Dockerfile removed; README: reproducibility = renv.lock, no Docker, no CI; exam copy section.
- Bug found in the site diff (already in the 2026-12-16 publish): the build script's objects lived in the global
  environment the book is knitted in, so ch. 3's `ls()` listed ~35 build internals, and its `now()` masked
  `lubridate::now()` (ch. 14 showed `class(now())` = "character"). First attempt (`render_book(envir = new.env())`)
  changed ch. 8's `source()` demo (x = 100 instead of 42, because `source()` assigns globally): reverted. Fix:
  `tools/build_book.R` runs inside `local()` (helpers sourced with `local = TRUE`) and renders with
  `envir = globalenv()`. Verified in the site diff: only template changes, dates, widget IDs, the `ls()` output and
  the corrected `class(now())`; `x = 42` unchanged.
- Published `publish-20261217-1038` (site 85da67e, source 0621fd1); exam zip `dist/davur-book-20261217-1038.zip`
  (26 MB, 328 files), offline test of the unpacked zip ALL OK. Pending: the user's manual check in their browser(s).
- Ch. 3 `ls()` also listed objects of earlier chapters and `scripts/utils.R` (aq, bib_new, demo, measles,
  show_table, ...). Decision (user): static output. `workspace-demo` is now display-only (`eval = FALSE`) with the
  output of a fresh session below it; a hidden chunk `workspace-demo-run` makes the objects, `workspace-demo-rm`
  removes `n_patients` as before. Build OK (719/719). Not yet published (goes with the next publish).
- User checked the exam zip `davur-book-20261217-1038.zip` (quick scan): OK.
- Last unnamed chunk fixed: `19-solutions.Rmd` "Math in the console" → `math-console-sol` (also `^` instead of `**`,
  operator spacing per the style rule; output unchanged). Check unnamed-chunks: OK, build 719/719.

### 2026-12-17: screenshot status (shot lists of index + ch. 2 and ch. 16)
- Done: shot 1 `RStudio_screen3.png` (user, 2026-12-11); ch. 16 shots 1, 2, 4 and ch. 17 `growth_data_help.png`
  (generated, 2026-12-15); `shiny_input_output.png` kept on purpose.
- Remaining (ch. 2): shots 2 + 3 `R_code_plain.png` / `R_code_highlighted.png` (2023; the comparison still works,
  but the code is old style: `##` comments, `data.frame` with `[1:12, "meanWght"]`); shot 4 `markdownOverview.png`
  (2023, RStudio of ~2012: "Knit HTML", separate "Preview HTML" window, setext heading). Optional shots 5 + 6 never
  made, not referenced. Other old images (logos, ggplot layer diagrams, exercise figures) are not screenshots.
- Note (user): after the next deploy, address the examination (style and contents).
- Decisions (user): shots 2-4 become text, shots 5 + 6 dropped. Ch. 2: the plain-vs-highlighted comparison is a
  `text` block and a display-only R chunk (`syntax-highlighting-demo`) with a beginner BMI snippet; the Markdown
  overview is a "You write | You get" table (headings, emphasis, code, super/subscript, link, image, lists, quote,
  code block, horizontal line, paragraph) plus a short example as source (`md` block) and rendered result in a framed
  `div.md-result` (style.css). The three PNGs are removed. Build OK (720/720, all checks OK); checked visually in
  headless Chrome. All screenshots of the shot lists are now done.

### 2026-12-17: deploy publish-20261217-1651 + exam zip
- Contents since publish-20261217-1038: ch. 2 code/Markdown examples as text (3 PNGs removed), ch. 3 static `ls()`,
  named solutions chunk. Site diff checked with code-block IDs, widget IDs and bytecode addresses normalized: only
  toolbox, basic-r, solutions, the `now()` time and plotly IDs differ.
- Published (site 78ed378, source 0307e8e); exam zip `dist/davur-book-20261217-1651.zip` (26 MB, 325 files), offline
  test of the unpacked zip ALL OK. The older zip `davur-book-20261217-1038.zip` is still in `dist/`.
- Next (user): the examination, style and contents.

