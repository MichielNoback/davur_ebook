## Download WHO provisional monthly measles and rubella case counts and write them in the
## "one row per country and year, one column per month" layout that ch. 8 (tidyr) pivots.
## Run from the project root: Rscript data-raw/measles_rubella.R
##
## Source: WHO Immunization Data portal, "Provisional measles and rubella data",
## table 404 "Distribution of cases by country, year, month and final classification".
## WHO asks to cite these as provisional data, dated by download.
##
## Writes (semicolon-separated, like the original WHO Excel export):
##   data/measles_cases_by_month.csv   Region;ISO3;Country;Year;January;...;December  (total measles cases)
##   data/rubella_cases_by_month.csv   same layout, total rubella cases
## Months that a country did not report are left empty (NA).

## Hard-coded on purpose: these fix the published files; change only deliberately and rerun.
WHO_URL   <- "https://immunizationdata.who.int/docs/librariesprovider21/measles-and-rubella/404-table-web-epi-curve-data.xlsx"
LAST_YEAR <- 2025   # last complete year at the time of download (2026-12)

suppressPackageStartupMessages({library(dplyr); library(tidyr)})
message("Run on ", Sys.Date(), " with LAST_YEAR = ", LAST_YEAR)

xlsx <- tempfile(fileext = ".xlsx")
download.file(WHO_URL, xlsx, mode = "wb", quiet = TRUE)
raw <- readxl::read_excel(xlsx, sheet = "WEB", col_types = "text")
names(raw) <- gsub("\\s+", " ", names(raw))          # headers contain "\r\n"

cases <- raw |>
    transmute(Region, ISO3, Country,
              Year    = as.integer(Year),
              Month   = month.name[as.integer(Month)],
              measles = as.integer(`Measles total`),
              rubella = as.integer(`Rubella Total`)) |>
    filter(Year <= LAST_YEAR)

write_wide <- function(disease, file) {
    wide <- cases |>
        select(Region, ISO3, Country, Year, Month, Cases = all_of(disease)) |>
        pivot_wider(names_from = Month, values_from = Cases) |>
        select(Region, ISO3, Country, Year, any_of(month.name)) |>
        arrange(Region, Country, Year)
    stopifnot(identical(names(wide)[5:16], month.name))
    write.table(wide, file, sep = ";", row.names = FALSE, quote = FALSE, na = "")
    message(file, ": ", nrow(wide), " rows, years ", min(wide$Year), "-", max(wide$Year))
}
write_wide("measles", "data/measles_cases_by_month.csv")
write_wide("rubella", "data/rubella_cases_by_month.csv")
