## Extract results of interest, write TAF output tables

## Before: model/assessment/params.rds, fit.rds, retro_fit.rds,
##         data/g3_data.rds, data/model.R, boot/data/maturity.csv (only
##         without a mature stock)
## After: csv tables of assessment output in output/assessment

library(TAF)
taf.library(gadget3) # boot/SOFTWARE.bib
library(icesAdvice)

source("utilities_model_G3.R")
source("data/model.R") # model definitions

mkdir("output/assessment")

data <- readRDS("data/g3_data.rds")
params <- readRDS("model/assessment/params.rds")
fit <- readRDS("model/assessment/fit.rds")
retro_fit <- readRDS("model/assessment/retro_fit.rds")
# Maturity ogive by length, for SSB in a model without a mature stock
mat <- if (is.null(stocks$mat)) read.taf(taf.data.path("maturity.csv"))
end_year <- util_end_year(data)

# Rerun the fitted model for its detailed report
model <- util_model_build(data, end_year)
report <- function(params) {
  p <- util_params_update(model$tmb_param, params)
  p$value$report_detail <- 1
  attributes(model$r_model(p))
}
r <- report(params)
atage <- util_model_atage(r, mat$mat_l50, mat$mat_alpha)
summ <- util_model_summary(r, mat$mat_l50, mat$mat_alpha)

#==================================================================
# Make tables - assessment
#==================================================================

# Model parameters
partab <- data.frame(
  Parameter = params$switch,
  Value = vapply(params$value, function(x) x[1], numeric(1)),
  Lower = params$lower, Upper = params$upper, Estimated = params$optimise
)

# Summary table: recruitment in thousands, biomass and catch in tonnes. The
# model has no confidence intervals (see the README)
landings <- read.taf("data/catch.csv")
landings <- aggregate(landings ~ year, landings, sum)
tab.summary <- data.frame(
  Year = summ$year,
  Recruitment = summ$rec / 1e3,
  SSB = summ$ssb,
  TSB = summ$tsb,
  Fbar = summ$fbar,
  Catch = summ$catch,
  Landings = landings$landings[match(summ$year, landings$year)]
)
names(tab.summary)[2] <- paste0("Recruitment (age ", util_min_age(stocks), ")")
fbar_ages <- util_fbar_ages()
names(tab.summary)[5] <- paste0("Fbar (", min(fbar_ages), "-",
                                max(fbar_ages), ")")

# At age: numbers (thousands) and weights (kg) at the start of the year, F,
# catch (thousands) and weights in the catch, proportion mature
by_year <- function(x, scale = 1) {
  data.frame(Year = as.integer(rownames(x)), x * scale, check.names = FALSE)
}
natage <- by_year(atage$n, 1e-3)
fatage <- by_year(atage$f)
catage <- by_year(atage$c, 1e-3)
wstock <- by_year(atage$sw)
wcatch <- by_year(atage$cw)
maturity <- by_year(atage$mat)

# Mohn's rho of the retrospective, lag 0 and 1, as in the SAM template
retro <- lapply(retro_fit, function(f) {
  util_model_summary(report(f$params), mat$mat_l50, mat$mat_alpha)
})
rho <- function(var, lag) {
  x <- sapply(c(list(summ), retro), function(s) {
    s[[var]][match(summ$year, s$year)]
  })
  rownames(x) <- summ$year
  x <- x[rownames(x) <= end_year - lag, , drop = FALSE]
  # icesAdvice::mohn compares the last year of each peel with the base run
  mohn(x)
}
mohns_rho <- do.call(rbind, lapply(c(0, 1), function(lag) {
  data.frame(lag = lag, R = rho("rec", lag), SSB = rho("ssb", lag),
             Fbar = rho("fbar", lag))
}))

# The retrospective runs: recruitment (thousands), SSB (t) and Fbar by peel
retro_summary <- do.call(rbind, lapply(seq_along(retro), function(i) {
  s <- retro[[i]]
  data.frame(peel = i, Year = s$year, Recruitment = s$rec / 1e3,
             SSB = s$ssb, Fbar = s$fbar)
}))

# Likelihood components: weight and unweighted negative log-likelihood
nll <- names(r)[grepl("^nll_.*__(num|wgt)$", names(r))]
liktab <- data.frame(
  Component = sub("__(num|wgt)$", "", sub("^nll_", "", nll)),
  Type = sub(".*__", "", nll),
  Value = vapply(nll, function(x) sum(r[[x]]), numeric(1)),
  row.names = NULL
)
weights <- partab[grepl("_weight$", partab$Parameter), ]
liktab$Weight <- weights$Value[match(paste0(liktab$Component, "_weight"),
                                     weights$Parameter)]

# Model table: total objective, number of estimated parameters
modtab <- data.frame(nll = as.numeric(model$r_model(params)),
                     npar = sum(params$optimise))

# Survey indices: intercept and slope of the log-linear regression
qtab <- unique(as.data.frame(fit$sidat)[c("fleet", "intercept", "slope")])
names(qtab) <- c("Index", "Intercept", "Slope")

write.taf(c("partab", "tab.summary", "natage", "fatage", "catage", "wstock",
            "wcatch", "maturity", "mohns_rho", "retro_summary", "liktab",
            "modtab", "qtab"),
          dir = "output/assessment")
