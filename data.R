# Prepare data, write TAF data tables

# Before: g3_data/, model.R (boot/data)
# After:  input tables (CSV), g3_data.rds and model.R (data)

library(TAF)

mkdir("data")

source("data_G3.R")
