## Extract results of interest, write TAF output tables

## Before: output/assessment: natage, fatage, catage, wstock, wcatch,
##         maturity (csv); model/assessment/params.rds; data/model.R;
##         boot/data/stock_info.csv
## After: output/<stock>_FLStock_object_model_estimates.Rdata

# The model is fitted to length distributions and age-length keys, not to
# catch at age, so there is one FLStock: the model estimates at age

library(TAF)
library(FLCore)

source("utilities_model_G3.R")
source("data/model.R") # model definitions

info_path <- taf.data.path("stock_info.csv")
if (file.exists(info_path)) {
  stock_code <- read.taf(info_path)$StockCode
} else {
  stock_code <- "fish.27.sim" # PLACEHOLDER, the stock code
}
file_code <- gsub(".", "_", stock_code, fixed = TRUE)

flq <- function(name, units) {
  x <- read.taf(file.path("output/assessment", paste0(name, ".csv")))
  m <- t(as.matrix(x[-1]))
  FLQuant(m, dimnames = list(age = rownames(m), year = x$Year), units = units)
}

catch.n <- flq("catage", "thousands")
catch.wt <- flq("wcatch", "kg")
stock <- FLStock(catch.n = catch.n, catch.wt = catch.wt,
                 landings.n = catch.n, landings.wt = catch.wt,
                 discards.n = catch.n * 0, discards.wt = catch.wt,
                 stock.n = flq("natage", "thousands"),
                 stock.wt = flq("wstock", "kg"),
                 mat = flq("maturity", ""),
                 harvest = flq("fatage", "f"))

# Natural mortality by age from the model parameters (<stock>.M.<age>; where
# stocks share an age, that of the first stock)
params <- readRDS("model/assessment/params.rds")
ages <- dimnames(stock)$age
m_par <- params[grepl("\\.M\\.[0-9]+$", params$switch), ]
m_age <- sub(".*\\.M\\.", "", m_par$switch)
m <- vapply(ages, function(a) m_par$value[[match(a, m_age)]][1], numeric(1))
m(stock)[] <- m
units(m(stock)) <- "m"
harvest.spwn(stock)[] <- 0
m.spwn(stock)[] <- 0

catch(stock) <- computeCatch(stock)
landings(stock) <- computeLandings(stock)
discards(stock) <- computeDiscards(stock)
stock(stock) <- computeStock(stock)
range(stock)[c("minfbar", "maxfbar")] <- range(g3_settings$fbar_ages)
range(stock)["plusgroup"] <- g3_max_age(stocks)

stock@name <- stock_code
stock@desc <- paste(stock_code, "- FLStock created from Gadget3 model estimates")

save(stock, file = file.path("output", paste0(file_code,
                                              "_FLStock_object_model_estimates.Rdata")))
