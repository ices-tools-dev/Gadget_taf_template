## Run analysis, write model results

## Before: data/g3_data.rds
## After: model/assessment/params.rds, fit.rds, retro_fit.rds (and
##        leaveout.rds, jitter.rds if run), model/forecast/forecast.rds,
##        forecast_hr_range.rds

library(TAF)

mkdir("model")

source("model_assessment_G3.R")
source("model_forecast_G3.R")
