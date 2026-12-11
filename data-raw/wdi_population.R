## Download World Bank population data (World Development Indicators, CC BY 4.0) and write it in the
## layout of a World Bank DataBank CSV export, with all its untidiness kept on purpose:
## years as columns named like "2000 [YR2000]", ".." for missing values, metadata columns,
## regional/income aggregates mixed with countries, and footer lines below the data.
## Run from the project root: Rscript data-raw/wdi_population.R
##
## Writes
##   data/wdi_population.csv  one row per economy and series; series = population total / female / male,
##                            and per sex the age groups 0-14, 15-64 and 65+ (absolute numbers)
##   data/wdi_countries.csv   economy metadata: code, name, region, income group
##                            (region "Aggregates" marks the non-country rows)

## Hard-coded on purpose: these fix the published files; change only deliberately and rerun.
FIRST_YEAR <- 2000
LAST_YEAR  <- 2025   # last year with WDI population estimates at the time of download (WDI update 2026-11-11)
SERIES <- c("SP.POP.TOTL", "SP.POP.TOTL.FE.IN", "SP.POP.TOTL.MA.IN",
            "SP.POP.0014.FE.IN", "SP.POP.1564.FE.IN", "SP.POP.65UP.FE.IN",
            "SP.POP.0014.MA.IN", "SP.POP.1564.MA.IN", "SP.POP.65UP.MA.IN")
API <- "https://api.worldbank.org/v2"

message("Run on ", Sys.Date(), " with years ", FIRST_YEAR, "-", LAST_YEAR,
        " and series ", paste(SERIES, collapse = ", "))

options(timeout = 300)   # the World Bank API is slow at times
get_json <- function(url, tries = 4) {
    for (i in seq_len(tries)) {
        tmp <- tempfile(fileext = ".json")
        ok <- tryCatch({download.file(url, tmp, quiet = TRUE); TRUE},
                       error = function(e) {message("  attempt ", i, " failed: ", conditionMessage(e)); FALSE})
        if (ok) return(jsonlite::fromJSON(tmp, flatten = TRUE))
        Sys.sleep(10 * i)
    }
    stop("download failed after ", tries, " attempts: ", url)
}

## Economy metadata
meta <- get_json(sprintf("%s/country?format=json&per_page=500", API))[[2]]
countries <- data.frame(Country.Code = meta$id, Country.Name = meta$name,
                        Region = meta$region.value, Income.Group = meta$incomeLevel.value)
countries$Income.Group[countries$Region == "Aggregates"] <- NA
countries <- countries[order(countries$Region == "Aggregates", countries$Country.Name), ]
write.csv(countries, "data/wdi_countries.csv", row.names = FALSE, na = "")

## Values, one series at a time
years <- FIRST_YEAR:LAST_YEAR
one_series <- function(code) {
    d <- get_json(sprintf("%s/country/all/indicator/%s?format=json&date=%d:%d&per_page=30000",
                          API, code, FIRST_YEAR, LAST_YEAR))[[2]]
    d <- d[, c("countryiso3code", "country.value", "indicator.value", "indicator.id", "date", "value")]
    names(d) <- c("code", "name", "series", "series_code", "year", "value")
    d <- d[d$code != "", ]                       # a few rows lack an ISO3 code
    w <- reshape(d, idvar = c("code", "name", "series", "series_code"), timevar = "year",
                 direction = "wide", v.names = "value")
    w <- w[, c("code", "name", "series", "series_code", paste0("value.", years))]
    w
}
all <- do.call(rbind, lapply(SERIES, one_series))
stopifnot(all(paste0("value.", years) %in% names(all)))

## DataBank export layout
out <- data.frame(`Country Name` = all$name, `Country Code` = all$code,
                  `Series Name` = all$series, `Series Code` = all$series_code, check.names = FALSE)
vals <- all[, paste0("value.", years)]
vals[] <- lapply(vals, function(v) ifelse(is.na(v), "..", format(round(v), scientific = FALSE, trim = TRUE)))
names(vals) <- sprintf("%d [YR%d]", years, years)
out <- cbind(out, vals)
out <- out[order(out$`Country Name`, match(out$`Series Code`, SERIES)), ]

con <- file("data/wdi_population.csv", "w")
write.csv(out, con, row.names = FALSE)
writeLines(c("", "", "Data from database: World Development Indicators",
             paste0("Last Updated: ", format(Sys.Date(), "%m/%d/%Y"))), con)
close(con)
message("wdi_population.csv: ", nrow(out), " rows; wdi_countries.csv: ", nrow(countries), " rows")
