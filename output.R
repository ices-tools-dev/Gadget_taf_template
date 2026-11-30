## Extract results of interest, write TAF output tables

## Before: model/assessment, model/forecast
## After: output/assessment: partab, tab_summary, natage, fatage, catage,
##        wstock, wcatch, maturity, mohns_rho, modtab, liktab, qtab (csv);
##        output/forecast; FLStock object; output/sag: SAG upload file;
##        output/asd: ASD upload file; output/qc: DATSU checks of the upload
##        files

library(TAF)

mkdir("output")

source("output_assessment_G3.R")
source("output_forecast_G3.R")
source("output_FLStock_G3.R")
source("output_SAG_G3.R")
source("output_ASD_G3.R")
source("output_qc.R")
