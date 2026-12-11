## Generate the fictitious datasets used in the book chapters and exercises.
## Run from the project root: Rscript data-raw/generate_book_data.R
## Every dataset has its own fixed seed, so rerunning reproduces the files exactly
## and changing one generator does not change the others.
##
## Writes
##   data/dose_response.txt          patient;sex;age;dose10mg;dose50mg;dose100mg  (ch. 5, 8, 10)
##   data/time_series_drug_test.txt  subject;date;time;control;response          (ch. 13)
##   data/hit_proteins.txt           multi-line FASTA, Prosite HIT motif exercise (ch. 11)
##   data/untidy4.csv, untidy5.csv   extra tidying exercises                     (ch. 18/19)

message("Run on ", Sys.Date())

## ---------------------------------------------------------------------------------------------
## Dose-response: the original 26 patients keep their 10 and 100 mg responses (dose_response2.txt);
## 14 patients are added. Women respond more at higher doses, men less (the original pattern).
SEED_DOSE  <- 101
N_PATIENTS <- 40
set.seed(SEED_DOSE)
orig <- data.frame(
    sex       = c("f","f","m","m","f","f","f","m","f","m","m","m","m","f","m","f","f","m","m","f","f","f","m","m","m","f"),
    dose10mg  = c(12,11,54,71,19,22,23,68,30,83,72,48,67,13,73,20,22,40,57,26,17,29,54,61,57,11),
    dose100mg = c(88,54,14,21,89,99,69,31,85,18,37,28,16,79,22,84,96,14,12,63,89,77,21,10,36,80))
n_new <- N_PATIENTS - nrow(orig)
new_sex <- sample(c("f", "m"), n_new, replace = TRUE)
new <- data.frame(
    sex       = new_sex,
    dose10mg  = round(ifelse(new_sex == "f", rnorm(n_new, 20, 6),  rnorm(n_new, 62, 11))),
    dose100mg = round(ifelse(new_sex == "f", rnorm(n_new, 80, 13), rnorm(n_new, 22, 8))))
dr <- rbind(orig, new)
dr$dose50mg <- round((dr$dose10mg + dr$dose100mg) / 2 + rnorm(nrow(dr), 0, 8))
dr[, c("dose10mg", "dose50mg", "dose100mg")] <- lapply(dr[, c("dose10mg", "dose50mg", "dose100mg")],
                                                       function(x) pmin(pmax(x, 1), 100))
dr$age <- sample(19:74, nrow(dr), replace = TRUE)
dr$patient <- sprintf("%03d", seq_len(nrow(dr)))
dr <- dr[, c("patient", "sex", "age", "dose10mg", "dose50mg", "dose100mg")]
write.table(dr, "data/dose_response.txt", sep = ";", row.names = FALSE, quote = FALSE)

## ---------------------------------------------------------------------------------------------
## Drug test time series: 12 subjects (4 controls), 4 measurements a day for 4 days,
## Fri 24 - Mon 27 October 2025 in Europe/Amsterdam: summer time ends on Sunday 26 October
## (03:00 -> 02:00), so the night of 25/26 October is one hour longer. One measurement is missing.
SEED_TS    <- 102
N_SUBJECTS <- 12
N_CONTROLS <- 4
DAYS       <- as.Date("2025-10-24") + 0:3
SLOTS      <- c(7, 12, 17, 22)         # measurement hours; minutes vary per measurement
MISSING    <- c(subject = "S007", day = 3, slot = 2)
set.seed(SEED_TS)
ts <- expand.grid(slot = seq_along(SLOTS), day = seq_along(DAYS), subject = sprintf("S%03d", 1:N_SUBJECTS))
ts$control <- ifelse(ts$subject %in% sprintf("S%03d", seq_len(N_CONTROLS)), "y", "n")
ts$date <- format(DAYS[ts$day], "%d/%m/%Y")
ts$time <- sprintf("%02d:%02d", SLOTS[ts$slot], sample(0:59, nrow(ts), replace = TRUE))
## response: low in the morning, peak in the afternoon; treated subjects respond more and decline over days
base  <- c(5, 60, 105, 85)[ts$slot]
treat <- ifelse(ts$control == "n", 1, 0.35) * (1 - 0.08 * (ts$day - 1))
ts$response <- round(pmax(0, base * treat + rnorm(nrow(ts), 0, 8)))
ts$response[ts$subject == MISSING[["subject"]] & ts$day == as.integer(MISSING[["day"]]) &
            ts$slot == as.integer(MISSING[["slot"]])] <- NA
ts <- ts[, c("subject", "date", "time", "control", "response")]
write.table(ts, "data/time_series_drug_test.txt", sep = ";", row.names = FALSE, quote = FALSE, na = "")

## ---------------------------------------------------------------------------------------------
## hit_proteins.txt: random protein sequences, some carrying the Prosite HIT signature (PS00892)
## [NQAR]-x(4)-[GSAVY]-x-[QFLPA]-x-[LIVMY]-x-[HWYRQ]-[LIVMFYST]-H-[LIVMFT]-H-[LIVMF]-[LIVMFPT]-[PSGAWN]
## Hits: HP002, HP005, HP007 (HP007 twice). Near misses (one position wrong): HP004, HP009.
SEED_HIT <- 103
set.seed(SEED_HIT)
aa <- strsplit("ACDEFGHIKLMNPQRSTVWY", "")[[1]]
pattern <- list("NQAR", "*", "*", "*", "*", "GSAVY", "*", "QFLPA", "*", "LIVMY", "*", "HWYRQ",
                "LIVMFYST", "H", "LIVMFT", "H", "LIVMF", "LIVMFPT", "PSGAWN")
motif <- function(wrong_pos = NA) {
    s <- vapply(pattern, function(p) {
        pool <- if (p == "*") aa else strsplit(p, "")[[1]]
        sample(pool, 1)
    }, character(1))
    if (!is.na(wrong_pos)) s[wrong_pos] <- sample(setdiff(aa, strsplit(pattern[[wrong_pos]], "")[[1]]), 1)
    paste(s, collapse = "")
}
random_seq <- function(n) paste(sample(aa, n, replace = TRUE), collapse = "")
insert <- function(seq, m) { at <- sample(20:(nchar(seq) - 20), 1); paste0(substr(seq, 1, at), m, substr(seq, at + 1, nchar(seq))) }
proteins <- lapply(1:10, function(i) random_seq(sample(110:220, 1)))
proteins[[2]] <- insert(proteins[[2]], motif())
proteins[[5]] <- insert(proteins[[5]], motif())
proteins[[7]] <- insert(insert(proteins[[7]], motif()), motif())
proteins[[4]] <- insert(proteins[[4]], motif(wrong_pos = 14))   # the first H is wrong
proteins[[9]] <- insert(proteins[[9]], motif(wrong_pos = 1))    # the first position is wrong
## a random sequence could contain the motif by chance; make sure only the intended ones do
hit_re <- paste0("[NQAR].{4}[GSAVY].[QFLPA].[LIVMY].[HWYRQ][LIVMFYST]H[LIVMFT]H[LIVMF][LIVMFPT][PSGAWN]")
stopifnot(identical(grepl(hit_re, unlist(proteins)), seq_along(proteins) %in% c(2, 5, 7)),
          lengths(gregexpr(hit_re, proteins[[7]])) == 2)
fasta <- unlist(lapply(seq_along(proteins), function(i) {
    s <- proteins[[i]]
    c(sprintf(">HP%03d hypothetical protein, screening hit %d", i, i),
      substring(s, seq(1, nchar(s), 60), pmin(seq(60, nchar(s) + 59, 60), nchar(s))))
}))
writeLines(fasta, "data/hit_proteins.txt")

## ---------------------------------------------------------------------------------------------
## untidy4.csv: two variables in one column (sex_age) and units inside the values.
## untidy5.csv: column names hold two variables (treatment_time), decimal commas.
SEED_UNTIDY <- 104
set.seed(SEED_UNTIDY)
u4 <- data.frame(patient = sprintf("%03d", 1:6),
                 sex_age = paste(sample(c("F", "M"), 6, replace = TRUE), sample(21:68, 6), sep = "_"),
                 creatinine = paste(round(rnorm(6, 75, 12)), "umol/L"),
                 calcium = paste(sprintf("%.2f", rnorm(6, 2.4, 0.12)), "mmol/L"))
write.csv(u4, "data/untidy4.csv", row.names = FALSE, quote = FALSE)
u5 <- data.frame(plant = paste0("P", 1:5),
                 control_week1 = rnorm(5, 4.2, 0.5), control_week4 = rnorm(5, 11.5, 1.2),
                 drought_week1 = rnorm(5, 4.0, 0.5), drought_week4 = rnorm(5, 7.1, 1.1))
u5[-1] <- lapply(u5[-1], function(x) sub(".", ",", sprintf("%.1f", x), fixed = TRUE))
write.table(u5, "data/untidy5.csv", sep = ";", row.names = FALSE, quote = FALSE)

message("dose_response: ", nrow(dr), " patients; time series: ", nrow(ts), " rows; ",
        "hit_proteins: ", length(proteins), " sequences; untidy4/5 written")
