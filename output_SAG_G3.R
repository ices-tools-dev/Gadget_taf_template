## Write the SAG upload file

## Before: output/assessment/tab_summary.csv, model/forecast/forecast.rds
##         (optional), data/model.R, boot/data/stock_info.csv,
##         reference_points.csv
## After: output/sag/<stock>_sag_upload.csv

# The file is written, not uploaded. To upload, after checking it:
# icesSAG::uploadStock("output/sag/<stock>_sag_upload.csv", upload = TRUE)

library(TAF)
library(icesSAG)

source("utilities_model_G3.R")
source("data/model.R") # model definitions

mkdir("output/sag")

info_path <- taf.data.path("stock_info.csv")
refpts_path <- taf.data.path("reference_points.csv")
if (file.exists(info_path)) {
  info <- as.list(read.taf(info_path))
} else {
  ## Stock information (PLACEHOLDERS, replace with the stock's)
  info <- list(StockCode = "fish.27.sim", AssessmentYear = 2026,
               ContactPerson = "assessor@example.org", StockCategory = 1,
               ModelType = "A", ModelName = "Gadget3", Purpose = "Advice",
               CatchesLandingsUnits = "t", RecruitmentUnits = "NE3",
               StockSizeUnits = "t", ConfidenceIntervalDefinition = "95%")
}
if (file.exists(refpts_path)) {
  refpts <- read.taf(refpts_path)
} else {
  ## Reference points (PLACEHOLDERS, replace with the stock's)
  refpts <- data.frame(Fmsy = 0.12, Fpa = 0.18, Flim = 0.25,
                       Blim = 90000, Bpa = 125000, MSYBtrigger = 125000)
}

info$RecruitmentAge <- g3_min_age(stocks)
info$Fage <- paste(range(fbar_ages), collapse = "-")
info$Blim <- refpts$Blim
info$Bpa <- refpts$Bpa
info$MSYBtrigger <- refpts$MSYBtrigger
# NB: No Flim, the DATSU AA record has no field for it
info$Fpa <- refpts$Fpa
info$FMSY <- refpts$Fmsy

# Model estimates (point estimates: the model gives no confidence intervals)
summ <- read.taf("output/assessment/tab_summary.csv")
fishdata <- data.frame(
  Year = summ$Year,
  Recruitment = summ[[2]],
  StockSize = summ$SSB,
  TBiomass = summ$TSB,
  FishingPressure = summ[[5]],
  # Observed landings; the model has no discards
  Catches = summ$Landings,
  Landings = summ$Landings
)

# Intermediate year: recruitment (geometric mean assumption) and SSB from the
# forecast, when it was run
if (file.exists("model/forecast/forecast.rds")) {
  fc <- readRDS("model/forecast/forecast.rds")
  det <- fc$scenarios[[1]]$deterministic
  int <- det[det$year == fc$int.yr, ]
  fishdata <- merge(fishdata, data.frame(
    Year = fc$int.yr, Recruitment = int$rec / 1e3, StockSize = int$ssb),
    all = TRUE)
}

# DATSU (dataset 126, which uploadStock() screens the file against) reads the
# fields of each record by position, in this order
aa_fields <- c(
  "StockCode", "AssessmentYear", "AssessmentComponent", "StockCategory",
  "BMGT_lower", "BMGT", "BMGT_upper", "BMGTrange_low", "BMGTrange_high",
  "FMGT_lower", "FMGT", "FMGT_upper", "FMGTrange_low", "FMGTrange_high",
  "HRMGT", "MSYBtrigger", "FMSY", "MSYBesc", "Fcap", "Blim", "Bpa", "Fpa",
  "Fage", "Flength", "RecruitmentAge", "RecruitmentLength",
  "CatchesLandingsUnits", "RecruitmentDescription", "RecruitmentUnits",
  "FishingPressureDescription", "FishingPressureUnits",
  "StockSizeDescription", "StockSizeUnits", "NameSystemProducedFile",
  "ContactPerson", "ConfidenceIntervalDefinition",
  paste0("CustomLimitValue", 1:5), paste0("CustomLimitName", 1:5),
  paste0("CustomLimitNotes", 1:5), paste0("CustomSeriesName", 1:20),
  paste0("CustomSeriesType", 1:20), paste0("CustomSeriesUnits", 1:20),
  "Purpose", "ModelType", "ModelName", "BMSY")
# icesSAG's stockFishdata() puts the given columns first, the rest after, so
# reorder them as stockFishdata() lists them all (the DATSU AF order)
af_fields <- names(icesSAG:::stockFishdata(1))

# stockInfo() / stockFishdata() check the values
aa <- do.call(icesSAG:::stockInfo, info)
unknown <- setdiff(names(info), aa_fields)
if (length(unknown) > 0) {
  warning("No field in the DATSU AA record for: ", toString(unknown))
}
aa <- lapply(setNames(aa_fields, aa_fields), function(f) {
  if (!is.null(aa[[f]])) aa[[f]] else if (!is.null(info[[f]])) info[[f]] else NA
})
af <- do.call(icesSAG:::stockFishdata, fishdata)[af_fields]

file <- file.path("output/sag", paste0(info$StockCode, "_sag_upload.csv"))
# icesSAG::writeSAG() 1.6.6 overwrites the AA record with the AF records and
# writes row names, so the two records are written here: one AA line, then a
# line for each year
write.table(cbind("AA", as.data.frame(aa)), file = file,
            sep = ",", col.names = FALSE, row.names = FALSE)
write.table(cbind("AF", af), file = file, sep = ",", col.names = FALSE,
            row.names = FALSE, append = TRUE)
