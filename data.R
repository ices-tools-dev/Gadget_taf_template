# Prepare data, write TAF data tables

# Before: g3_data/ (boot/data)
# After:  input tables (CSV) and g3_data.rds (data)

library(TAF)

mkdir("data")

source("data_G3.R")
