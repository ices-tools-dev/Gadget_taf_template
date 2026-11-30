## Prepare plots and tables for report

## Before: model/assessment, output/assessment, output/forecast, data
## After: report/assessment, report/forecast: plots (png) and tables (csv)

library(TAF)

mkdir("report")

source("report_assessment_G3.R")
source("report_forecast_G3.R")
