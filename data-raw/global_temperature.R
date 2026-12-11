## Download the global temperature anomaly data used in the book.
## Run from the project root: Rscript data-raw/global_temperature.R
##
## Writes
##   data/global_temp_gistemp.csv  NASA GISTEMP v4 table: one row per year, months + seasons as columns,
##                                 missing values as "***" (as published by NASA; first title line removed).
##   data/global_temp_annual.csv   long format: Source, Year, Mean (GISTEMP and NOAA "GCAG")
##   data/global_temp_monthly.csv  long format: Source, Date, Mean (first day of the month)
##
## Note: the two sources use different base periods (GISTEMP: 1951-1980, NOAA: 1901-2000),
## so the NOAA series lies systematically higher. That difference is part of the exercise.

## Hard-coded on purpose: these fix the published files; change only deliberately and rerun.
FIRST_YEAR <- 1880   # first year both sources cover
LAST_YEAR  <- 2025   # last complete year at the time of download (2026-12)
GISTEMP_URL <- "https://data.giss.nasa.gov/gistemp/tabledata_v4/GLB.Ts+dSST.csv"
NOAA_BASE   <- "https://www.ncei.noaa.gov/access/monitoring/climate-at-a-glance/global/time-series/globe/tavg/land_ocean"
NOAA_ANNUAL_URL  <- sprintf("%s/12/12/%d-%d/data.csv", NOAA_BASE, FIRST_YEAR, LAST_YEAR)
NOAA_MONTHLY_URL <- sprintf("%s/1/0/%d-%d/data.csv", NOAA_BASE, FIRST_YEAR, LAST_YEAR)

message("Run on ", Sys.Date(), " with FIRST_YEAR = ", FIRST_YEAR, ", LAST_YEAR = ", LAST_YEAR)

## GISTEMP wide table
gis_lines <- readLines(GISTEMP_URL, warn = FALSE)
gis_lines <- gis_lines[-1]                                  # drop the title line "Land-Ocean: Global Means"
year <- suppressWarnings(as.integer(sub(",.*", "", gis_lines)))
keep <- c(TRUE, !is.na(year[-1]) & year[-1] >= FIRST_YEAR & year[-1] <= LAST_YEAR)
writeLines(gis_lines[keep], "data/global_temp_gistemp.csv")

gis <- read.csv("data/global_temp_gistemp.csv", na.strings = "***", check.names = FALSE)
stopifnot(min(gis$Year) == FIRST_YEAR, max(gis$Year) == LAST_YEAR)

## NOAA series (comment lines start with #)
noaa_annual  <- read.csv(NOAA_ANNUAL_URL, comment.char = "#")
noaa_monthly <- read.csv(NOAA_MONTHLY_URL, comment.char = "#")
names(noaa_annual)  <- c("Year", "Mean")
names(noaa_monthly) <- c("Date", "Mean")

## Annual, long format
annual <- rbind(
    data.frame(Source = "GCAG",    Year = noaa_annual$Year, Mean = noaa_annual$Mean),
    data.frame(Source = "GISTEMP", Year = gis$Year,         Mean = gis$`J-D`))
annual <- annual[annual$Year >= FIRST_YEAR & annual$Year <= LAST_YEAR, ]
annual <- annual[order(-annual$Year, annual$Source), ]
write.csv(annual, "data/global_temp_annual.csv", row.names = FALSE, quote = FALSE)

## Monthly, long format
months <- month.abb
gis_long <- data.frame(
    Source = "GISTEMP",
    Date   = as.Date(sprintf("%d-%02d-01", rep(gis$Year, each = 12), rep(1:12, nrow(gis)))),
    Mean   = as.vector(t(as.matrix(gis[, months]))))
noaa_long <- data.frame(
    Source = "GCAG",
    Date   = as.Date(paste0(noaa_monthly$Date, "01"), format = "%Y%m%d"),
    Mean   = noaa_monthly$Mean)
monthly <- rbind(noaa_long, gis_long)
monthly <- monthly[format(monthly$Date, "%Y") >= FIRST_YEAR & format(monthly$Date, "%Y") <= LAST_YEAR, ]
monthly <- monthly[order(monthly$Date, monthly$Source, decreasing = c(TRUE, FALSE), method = "radix"), ]
write.csv(monthly, "data/global_temp_monthly.csv", row.names = FALSE, quote = FALSE)

message("annual: ", nrow(annual), " rows; monthly: ", nrow(monthly), " rows; gistemp: ", nrow(gis), " rows")
