## Generate the fictitious lecture datasets in data/lectures/ (not used in the book chapters).
## Run from the project root: Rscript data-raw/generate_lecture_data.R
## Every dataset has its own fixed seed, so rerunning reproduces the files exactly.
##
## Writes to data/lectures/
##   plate_reader_export.txt  raw 96-well OD600 export: metadata header, one plate grid per cycle (13 h)
##   plate_layout.csv         what is in each well: strain, ampicillin concentration, blank
##   growth_curves.csv        OD600 every 30 min for 24 h: 4 strains x 2 media, replicates as columns
##   qpcr_ct_values.txt       qPCR export: header lines starting with *, Ct per well, "Undetermined"
##   qpcr_sample_sheet.csv    sample metadata: donor, treatment, time
##   trial_patients.csv       clinical trial patients: mixed weight units, dd-mm-yyyy birth dates
##   trial_visits.csv         trial visits: missing visits, blood pressure as "sys/dia", unknown patient ids

message("Run on ", Sys.Date())
dir.create("data/lectures", showWarnings = FALSE)
logistic <- function(t, n0, k, r, lag) n0 + (k - n0) / (1 + exp(-r * (t - lag - 4)))

## ---------------------------------------------------------------------------------------------
## Plate reader: 4 strains (2 rows each) x ampicillin 2-fold series in columns 1-10, columns 11-12 blanks.
SEED_PLATE <- 201
set.seed(SEED_PLATE)
strains  <- c("WT", "dAcrB", "isolate_17", "isolate_42")
mic      <- c(WT = 4, dAcrB = 1, isolate_17 = 64, isolate_42 = 16)      # ug/mL
amp      <- c(0, 0.5 * 2^(0:8))                                          # columns 1-10
cycles   <- 0:12                                                         # hours
blank_od <- 0.085
layout <- expand.grid(column = 1:12, row = LETTERS[1:8], stringsAsFactors = FALSE)
layout$well <- paste0(layout$row, layout$column)
layout$strain <- ifelse(layout$column <= 10, strains[(match(layout$row, LETTERS) + 1) %/% 2], NA)
layout$ampicillin_ug_ml <- ifelse(layout$column <= 10, amp[pmin(layout$column, 10)], NA)
layout$content <- ifelse(layout$column <= 10, "sample", "blank")
write.csv(layout[, c("well", "row", "column", "content", "strain", "ampicillin_ug_ml")],
          "data/lectures/plate_layout.csv", row.names = FALSE, na = "")

inhibition <- with(layout, ifelse(content == "blank", 0, 1 / (1 + (ampicillin_ug_ml / mic[strain])^3)))
well_k <- 1.05 * inhibition * rnorm(96, 1, 0.04)
lines <- c("Application:;PlateReader Control v3.2", "Device:;Absorbance reader A-96",
           "Date:;14-11-2025", "Start Time:;09:12:44", "User:;student",
           "Plate:;96 Flat Transparent", "Mode:;Absorbance", "Wavelength:;600;nm",
           "Number of Flashes:;25", "Kinetic cycles:;13", "Interval:;3600;s",
           "Shaking (Orbital) Duration:;60;s", "")
for (cyc in cycles) {
    od <- blank_od + ifelse(well_k > 0.01, logistic(cyc, 0.01, well_k, 0.9, 1), 0) + rnorm(96, 0, 0.004)
    od <- sprintf("%.4f", od)
    if (cyc == 5)  od[layout$well == "E7"] <- "1.9873"   # air bubble
    if (cyc == 11) od[layout$well == "A1"] <- "OVER"      # out of range
    lines <- c(lines, sprintf("Cycle Nr.;%d", cyc + 1), sprintf("Time [s];%d", cyc * 3600),
               sprintf("Temp. [°C];%.1f", 37 + rnorm(1, 0, 0.1)), paste(c("<>", 1:12), collapse = ";"))
    for (r in LETTERS[1:8]) lines <- c(lines, paste(c(r, od[layout$row == r]), collapse = ";"))
    lines <- c(lines, "")
}
lines <- c(lines, "End Time:;14-11-2025 21:13:02")
writeLines(lines, "data/lectures/plate_reader_export.txt", useBytes = TRUE)

## ---------------------------------------------------------------------------------------------
## Growth curves: OD600 every 30 min for 24 h; replicates in separate columns (needs pivoting).
SEED_GROWTH <- 202
set.seed(SEED_GROWTH)
params <- expand.grid(strain = c("WT", "dPtsG", "dLacZ", "dArcA"), medium = c("LB", "M9_glucose"),
                      stringsAsFactors = FALSE)
params$k   <- ifelse(params$medium == "LB", 1.8, 1.1) * c(WT = 1, dPtsG = 0.85, dLacZ = 1, dArcA = 0.9)[params$strain]
params$r   <- ifelse(params$medium == "LB", 1.1, 0.6) * c(WT = 1, dPtsG = 0.55, dLacZ = 1, dArcA = 0.8)[params$strain]
params$lag <- ifelse(params$medium == "LB", 1, 3) + c(WT = 0, dPtsG = 2, dLacZ = 0, dArcA = 1)[params$strain]
times <- seq(0, 24, by = 0.5)
growth <- do.call(rbind, lapply(seq_len(nrow(params)), function(i) {
    p <- params[i, ]
    reps <- sapply(1:3, function(rep) {
        k <- p$k * rnorm(1, 1, 0.05); r <- p$r * rnorm(1, 1, 0.07)
        round(pmax(0.001, logistic(times, 0.02, k, r, p$lag) + rnorm(length(times), 0, 0.01)), 3)
    })
    data.frame(time_h = times, strain = p$strain, medium = p$medium, rep1 = reps[, 1], rep2 = reps[, 2], rep3 = reps[, 3])
}))
growth$rep3[growth$strain == "dArcA" & growth$medium == "LB" & growth$time_h >= 19.5] <- NA   # contaminated, stopped
write.csv(growth, "data/lectures/growth_curves.csv", row.names = FALSE, na = "")

## ---------------------------------------------------------------------------------------------
## qPCR: 3 donors x (control, LPS) x (2 h, 6 h) + 2 no-template controls; 5 genes in triplicate.
SEED_QPCR <- 203
set.seed(SEED_QPCR)
sheet <- expand.grid(time_h = c(2, 6), treatment = c("control", "LPS"), donor = c("D1", "D2", "D3"),
                     stringsAsFactors = FALSE)
sheet$sample_id <- sprintf("S%02d", seq_len(nrow(sheet)))
sheet <- rbind(sheet[, c("sample_id", "donor", "treatment", "time_h")],
               data.frame(sample_id = c("NTC1", "NTC2"), donor = NA, treatment = "no template", time_h = NA))
write.csv(sheet, "data/lectures/qpcr_sample_sheet.csv", row.names = FALSE, na = "")

genes <- c(GAPDH = 18.5, ACTB = 17.2, IL6 = 30.5, TNF = 28.0, IL1B = 27.0)   # baseline Ct
fold  <- list(IL6 = c(`2` = 2^3.5, `6` = 2^6), TNF = c(`2` = 2^5, `6` = 2^2.5), IL1B = c(`2` = 2^4, `6` = 2^5))
qpcr <- expand.grid(rep = 1:3, gene = names(genes), sample_id = sheet$sample_id, stringsAsFactors = FALSE)
qpcr <- merge(qpcr, sheet, by = "sample_id", sort = FALSE)
donor_shift <- c(D1 = 0, D2 = 0.4, D3 = -0.3)
ct <- genes[qpcr$gene] + ifelse(is.na(qpcr$donor), 0, donor_shift[qpcr$donor]) + rnorm(nrow(qpcr), 0, 0.15)
lps <- qpcr$treatment == "LPS" & qpcr$gene %in% names(fold)
ct[lps] <- ct[lps] - log2(mapply(function(g, t) fold[[g]][[as.character(t)]], qpcr$gene[lps], qpcr$time_h[lps]))
ct <- sprintf("%.3f", ct)
ct[qpcr$treatment == "no template"] <- "Undetermined"
ct[qpcr$sample_id == "NTC2" & qpcr$gene == "GAPDH" & qpcr$rep == 2] <- "36.912"   # contamination
ct[qpcr$sample_id == "S07" & qpcr$gene == "TNF" & qpcr$rep == 3] <- "Undetermined"   # failed well
wells <- paste0(rep(LETTERS[1:16], each = 24), 1:24)[seq_len(nrow(qpcr))]
qpcr_out <- data.frame(Well = wells, `Sample Name` = qpcr$sample_id, `Target Name` = qpcr$gene,
                       Task = ifelse(qpcr$treatment == "no template", "NTC", "UNKNOWN"),
                       Reporter = "SYBR", CT = ct, check.names = FALSE)
header <- c("* Block Type = 384-Well Block", "* Chemistry = SYBR_GREEN", "* Experiment Run End Time = 2025-11-20 16:41:09",
            "* Instrument Type = real-time PCR 384", "* Passive Reference = ROX", "")
con <- file("data/lectures/qpcr_ct_values.txt", "w")
writeLines(header, con)
write.table(qpcr_out, con, sep = "\t", row.names = FALSE, quote = FALSE)
close(con)

## ---------------------------------------------------------------------------------------------
## Clinical trial: 60 patients, 3 arms, 2 sites (one reports weight in lb), visits at weeks 0, 4, 8, 12.
SEED_TRIAL <- 204
N_TRIAL    <- 60
set.seed(SEED_TRIAL)
pat <- data.frame(patient_id = sprintf("P%03d", 1:N_TRIAL),
                  site = sample(c("Groningen", "Boston"), N_TRIAL, replace = TRUE, prob = c(0.6, 0.4)),
                  sex = sample(c("F", "M"), N_TRIAL, replace = TRUE),
                  arm = rep(c("placebo", "low_dose", "high_dose"), length.out = N_TRIAL)[sample(N_TRIAL)])
birth <- as.Date("1950-01-01") + sample(0:(30 * 365), N_TRIAL)
enrol <- as.Date("2025-01-06") + sample(0:120, N_TRIAL)
height <- round(ifelse(pat$sex == "F", rnorm(N_TRIAL, 166, 6), rnorm(N_TRIAL, 180, 7)))
weight_kg <- round(ifelse(pat$sex == "F", rnorm(N_TRIAL, 74, 11), rnorm(N_TRIAL, 88, 12)))
pat$birth_date <- format(birth, "%d-%m-%Y")
pat$enrollment_date <- format(enrol, "%Y-%m-%d")
pat$height_cm <- height
pat$weight <- ifelse(pat$site == "Boston", paste(round(weight_kg * 2.20462), "lb"), paste(weight_kg, "kg"))
write.csv(pat, "data/lectures/trial_patients.csv", row.names = FALSE)

effect <- c(placebo = 0.02, low_dose = 0.15, high_dose = 0.30)   # fractional LDL reduction at week 12
visits <- expand.grid(week = c(0, 4, 8, 12), patient_id = pat$patient_id, stringsAsFactors = FALSE)
visits <- merge(visits, data.frame(patient_id = pat$patient_id, arm = pat$arm, enrol = enrol), sort = FALSE)
ldl0 <- setNames(round(rnorm(N_TRIAL, 4.1, 0.6), 1), pat$patient_id)
visits$ldl_mmol_l <- round(ldl0[visits$patient_id] * (1 - effect[visits$arm] * visits$week / 12) +
                           rnorm(nrow(visits), 0, 0.2), 1)
sys <- round(rnorm(nrow(visits), 132, 12)); dia <- round(sys * 0.62 + rnorm(nrow(visits), 0, 5))
visits$blood_pressure <- paste(sys, dia, sep = "/")
visits$visit_date <- format(visits$enrol + visits$week * 7 + sample(-3:3, nrow(visits), replace = TRUE), "%Y-%m-%d")
visits$visit <- ifelse(visits$week == 0, "baseline", paste0("week", visits$week))
visits$adverse_event <- ""
ae <- sample(which(visits$week > 0), 9)
visits$adverse_event[ae] <- sample(c("headache", "nausea", "muscle pain", "Headache", "fatigue"), 9, replace = TRUE)
dropouts <- sample(pat$patient_id, 6)                             # stop after week 4
visits <- visits[!(visits$patient_id %in% dropouts & visits$week > 4), ]
visits <- visits[-sample(which(visits$week == 8), 3), ]          # missed visits
typo <- sample(which(visits$week == 4), 2)                       # ids that do not exist in trial_patients.csv
visits$patient_id[typo] <- c("P061", "P106")
visits <- visits[order(visits$patient_id, visits$week), c("patient_id", "visit", "visit_date", "blood_pressure",
                                                          "ldl_mmol_l", "adverse_event")]
write.csv(visits, "data/lectures/trial_visits.csv", row.names = FALSE)

message("plate: 13 cycles; growth: ", nrow(growth), " rows; qpcr: ", nrow(qpcr_out), " wells; trial: ",
        nrow(pat), " patients, ", nrow(visits), " visits")
