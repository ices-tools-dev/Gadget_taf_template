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
info$Fage <- paste(range(g3_settings$fbar_ages), collapse = "-")
info$Blim <- refpts$Blim
info$Bpa <- refpts$Bpa
info$MSYBtrigger <- refpts$MSYBtrigger
info$Flim <- refpts$Flim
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

file <- file.path("output/sag", paste0(info$StockCode, "_sag_upload.csv"))
# icesSAG::writeSAG() 1.6.6 overwrites the AA record with the AF records and
# writes row names, so the two records are written here with its own checks
write.table(cbind("AA", do.call(icesSAG:::stockInfo, info)), file = file,
            sep = ",", col.names = FALSE, row.names = FALSE)
write.table(cbind("AF", do.call(icesSAG:::stockFishdata, fishdata)),
            file = file, sep = ",", col.names = FALSE, row.names = FALSE,
            append = TRUE)
