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

stock_code <- read.taf(taf.data.path("stock_info.csv"))$StockCode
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

model_def <- util_model_def(environment())

params <- readRDS("model/assessment/params.rds")
ages <- dimnames(stock)$age

# Natural mortality by age from the model parameters. An FLStock has one M by
# age, so only an M shared by the stocks can be reproduced: by age (the
# default, <species>.M.<age>) or a single value (<species>.M)
m_forms <- list(
  by_age = g3_parameterized("M", by_stock = stocks, by_age = TRUE),
  single = g3_parameterized("M", by_stock = stocks)
)
m_form <- unique(vapply(model_def$stock_settings, function(x) {
  c(names(Filter(function(f) identical(f, x$M), m_forms)), NA)[[1]]
}, character(1), USE.NAMES = FALSE))

if (identical(m_form, "single")) {
  m_switch <- paste0(gadget3:::stock_common_part(stocks), ".M")
} else if (identical(m_form, "by_age")) {
  m_switch <- paste0(gadget3:::stock_common_part(stocks), ".M.", ages)
} else {
  stop("M in stock_settings can't be reproduced in an FLStock: it should be ",
       "shared by the stocks, either g3_parameterized(\"M\", by_stock = ",
       "stocks, by_age = TRUE) or g3_parameterized(\"M\", by_stock = stocks)")
}
m(stock)[] <- vapply(rep_len(m_switch, length(ages)), function(s) {
  params$value[[match(s, params$switch)]]
}, numeric(1))
units(m(stock)) <- "m"
harvest.spwn(stock)[] <- 0
m.spwn(stock)[] <- 0

catch(stock) <- computeCatch(stock)
landings(stock) <- computeLandings(stock)
discards(stock) <- computeDiscards(stock)
stock(stock) <- computeStock(stock)
range(stock)[c("minfbar", "maxfbar")] <- range(util_fbar_ages())
range(stock)["plusgroup"] <- util_max_age(stocks)

stock@name <- stock_code
stock@desc <- paste(stock_code, "- FLStock created from Gadget3 model estimates")

save(stock, file = file.path("output", paste0(file_code,
                                              "_FLStock_object_model_estimates.Rdata")))
