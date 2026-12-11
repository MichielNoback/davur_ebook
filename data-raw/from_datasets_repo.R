## Copy datasets that originally lived in https://github.com/MichielNoback/datasets into data/,
## so the book and its exercises work offline. Files are copied unchanged.
## Run from the project root: Rscript data-raw/from_datasets_repo.R
##
## Sources of the data themselves (see the Datasets appendix):
##   urine.csv                 Andrews & Herzberg (1985); R package boot, data set `urine`
##   dietox.csv                Lauridsen et al. (1999) J. Anim. Sci. 77:906-916; R package geepack, `dietox`
##   monod_diauxic_growth.csv  digitised from Monod's 1941 diauxic growth figure (OD in Klett units)
##   yeast.data                UCI Machine Learning Repository, Yeast protein localization

## Hard-coded on purpose: pinned to the commit that was copied (2026-12-11).
REPO_RAW <- "https://raw.githubusercontent.com/MichielNoback/datasets/4c2260c"
FILES <- c("urine/urine.csv"                          = "urine.csv",
           "pigs/dietox.csv"                          = "dietox.csv",
           "diauxic_growth/monod_diauxic_growth.csv"  = "monod_diauxic_growth.csv",
           "UCI_yeast_protein_loc/yeast.data"         = "yeast.data")

message("Run on ", Sys.Date(), " from ", REPO_RAW)
for (src in names(FILES)) {
    dest <- file.path("data", FILES[[src]])
    download.file(paste(REPO_RAW, src, sep = "/"), dest, quiet = TRUE, mode = "wb")
    message(dest, ": ", length(readLines(dest, warn = FALSE)), " lines")
}
## urine.csv was written by R with an empty name for the row-number column; name it ID
urine <- readLines("data/urine.csv")
urine[1] <- sub('^""', '"ID"', urine[1])
writeLines(urine, "data/urine.csv")
