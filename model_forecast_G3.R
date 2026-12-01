# Short-term forecast with the Gadget3 model

# Before:
#   data/g3_data.rds, data/model.R
#   model/assessment/params.rds
#   boot/data/reference_points.csv, tac.csv, maturity.csv
# After:
#   model/forecast/forecast.rds
#   model/forecast/forecast_F_range.rds

# The fitted model is projected over the intermediate year, the advice year
# and the year after. The commercial fleets take a harvest rate in each
# projection year (hr.<year>), split among the fleets by their recent
# landings (<fleet>.quota.prop). For each catch
# scenario the harvest rate in the advice year is solved (uniroot) so that
# Fbar, or SSB at the start of the following year, meets the target, with
# recruitment at the geometric mean of rec.years. The scenario is then rerun
# nosim times with recruitment resampled from rec.years, for the probability
# of SSB below Blim and the confidence intervals. The catch options are the
# deterministic values.

library(TAF)
taf.library(gadget3) # boot/SOFTWARE.bib

source("utilities_model_G3.R")
source("data/model.R") # model definitions

# Number of simulations in each scenario: few for a quick test run, more for
# advice
nosim <- 10 # 1000

## housekeeping
mkdir("model/forecast")

data <- readRDS("data/g3_data.rds")
params <- readRDS("model/assessment/params.rds")
end_year <- g3_end_year(data)

# update according to assessment/forecast specifics
base.yr <- end_year
int.yr <- base.yr + 1
advice.yr <- base.yr + 2
advice.yrp1 <- base.yr + 3
proj_years <- c(int.yr, advice.yr, advice.yrp1)
stopifnot(project_years == length(proj_years))

# Years whose recruitment estimates are resampled (the last years are poorly
# estimated, so left out); adjust accordingly
rec.years <- (base.yr - 10):(base.yr - 1)

# Years of landings that split the projected harvest rate among the commercial
# fleets: each keeps its share of the landings in these years
share.years <- base.yr

# load reference points, TAC and maturity
refpts_path <- taf.data.path("reference_points.csv")
TAC_path <- taf.data.path("tac.csv")
if (file.exists(refpts_path)) {
  refpts <- read.taf(refpts_path)
  for (rp in names(refpts)) assign(rp, refpts[[rp]])
} else {
  ## Reference points input values (PLACEHOLDERS, replace with the stock's)
  Fmsy <- 0.12; Fmsy_lw <- 0.09; Fmsy_up <- 0.15; Fpa <- 0.18; Flim <- 0.25
  Blim <- 90000; MSYBtrigger <- 125000; Bpa <- 125000
}
if (file.exists(TAC_path)) {
  TAC <- read.taf(TAC_path)
  TAC <- TAC$TAC[TAC$Year == int.yr]
} else {
  TAC <- 36000 # PLACEHOLDER, TAC of the intermediate year
}
mat <- read.taf(taf.data.path("maturity.csv"))

# ====================================================================
# Projection model
# ====================================================================

model <- util_model_build(data, end_year, params = params)
p <- model$tmb_param
p$value$project_years <- length(proj_years)
p$value$report_detail <- 1

# Shares of the commercial fleets in the projected harvest rate
comm <- util_comm_fleets(fleets, fleet_settings)
comm_landings <- vapply(comm, function(f) {
  x <- data[[paste0(f, "_landings")]]
  sum(x$weight[x$year %in% share.years])
}, numeric(1))
p$value[paste0(comm, ".quota.prop")] <-
  as.list(comm_landings / sum(comm_landings))

# The species of the stocks (the first part of their names): the forecast's
# recruitment parameters are by species, so it handles one
species <- unique(vapply(stocks, function(st) st$name_parts[[1]], character(1)))
if (length(species) != 1) {
  stop("stocks of more than one species: ", paste(species, collapse = ", "))
}
rec_hist <- unlist(p$value[paste0(species, ".rec.", rec.years)])
rec_gm <- exp(mean(log(rec_hist)))

# Run the model with harvest rates hr and recruitment multipliers rec (one per
# projection year), return the yearly summary
project <- function(hr, rec = rep(rec_gm, length(proj_years))) {
  pp <- p
  pp$value[paste0("hr.", proj_years)] <- as.list(hr)
  pp$value[paste0(species, ".rec.proj.", proj_years)] <- as.list(rec)
  r <- attributes(model$r_model(pp))
  util_model_summary(r, mat$mat_l50, mat$mat_alpha)
}
value <- function(res, var, year) res[[var]][match(year, res$year)]

# Harvest rate in year y (later years at the same rate) such that var in year
# var_year equals target; NA if the target cannot be reached
solve_hr <- function(hr, y, var, var_year, target, upper = 2) {
  i <- match(y, proj_years):length(proj_years)
  f <- function(x) {
    hr[i] <- x
    value(project(hr), var, var_year) - target
  }
  ends <- c(f(0), f(upper))
  if (prod(ends) > 0) return(NA)
  hr[i] <- stats::uniroot(f, c(0, upper), f.lower = ends[1], f.upper = ends[2],
                          tol = 1e-6)$root
  hr
}

# ====================================================================
# Intermediate year
# ====================================================================

# define intermediate year Fsq assumption; adjust accordingly
hist <- project(rep(0, length(proj_years)))
Flast3 <- value(hist, "fbar", base.yr - 2:0)
if (all(diff(Flast3) < 0) | all(diff(Flast3) > 0)) {
  Fsq <- Flast3[3]
} else {
  Fsq <- mean(Flast3)
}

hr_base <- solve_hr(rep(0, length(proj_years)), int.yr, "fbar", int.yr, Fsq)
Fsq_catch_int.yr <- value(project(hr_base), "catch", int.yr)
if (Fsq_catch_int.yr > TAC) {
  hr_base <- solve_hr(hr_base, int.yr, "catch", int.yr, TAC)
}
# baseline: intermediate year done, advice year onwards still at Fsq
baseline <- project(hr_base)
ssb_advice_yr <- value(baseline, "ssb", advice.yr)
F_int_yr <- value(baseline, "fbar", int.yr)

## compute F values (ICES Harvest Control Rule)
F_MSY_approach <- Fmsy * min(1, ssb_advice_yr / MSYBtrigger)
F_MSY_lw_approach <- Fmsy_lw * min(1, ssb_advice_yr / MSYBtrigger)

# ====================================================================
# Catch scenarios
# ====================================================================

### define catch options (adjust accordingly)
f_targets <- c(
  MSY_approach = F_MSY_approach, Fmsy = Fmsy,
  MSY_approach_lw = F_MSY_lw_approach, Fmsy_lower = Fmsy_lw,
  Fmsy_upper = Fmsy_up, "F=0" = 0, Fpa = Fpa, Flim = Flim,
  "F=Fint" = F_int_yr
)
ssb_targets <- c(
  "SSBintplus2=Blim" = Blim, "SSBintplus2=Bpa" = Bpa,
  "SSBintplus2=MSYBtrigger" = MSYBtrigger
)

# Targets without a value (e.g. no Fmsy_lower for the stock) are dropped
f_targets <- f_targets[!is.na(f_targets)]
ssb_targets <- ssb_targets[!is.na(ssb_targets)]
hr_scenarios <- c(
  lapply(f_targets, function(f) {
    if (f == 0) {
      hr <- hr_base
      hr[-1] <- 0
      hr
    } else {
      solve_hr(hr_base, advice.yr, "fbar", advice.yr, f)
    }
  }),
  lapply(ssb_targets, function(b) {
    solve_hr(hr_base, advice.yr, "ssb", advice.yrp1, b)
  })
)
# Targets that cannot be reached (e.g. SSB = Blim above SSB at F = 0) are
# dropped
hr_scenarios <- Filter(function(hr) !anyNA(hr), hr_scenarios)

## wrapper to make sure the same seed for random number generation is used
simulate <- function(hr) {
  set.seed(123)
  sims <- lapply(seq_len(nosim), function(i) {
    res <- project(hr, sample(rec_hist, length(proj_years), replace = TRUE))
    res$sim <- i
    res[res$year >= base.yr, ]
  })
  do.call(rbind, sims)
}

ls.forecast <- lapply(hr_scenarios, function(hr) {
  list(hr = setNames(hr, proj_years), deterministic = project(hr),
       sims = simulate(hr))
})

forecast <- list(
  base.yr = base.yr, int.yr = int.yr, advice.yr = advice.yr,
  rec.years = rec.years, rec_gm = rec_gm, Fsq = Fsq, TAC = TAC,
  hr_base = hr_base, scenarios = ls.forecast
)
saveRDS(forecast, "model/forecast/forecast.rds")

### explore range of F options: harvest rates in the advice year, and the
### resulting Fbar
hr_range <- seq(0, 1, 0.01)
forecast_F_range <- do.call(rbind, lapply(hr_range, function(x) {
  hr <- hr_base
  hr[-1] <- x
  res <- project(hr)
  data.frame(hr = x, res[res$year %in% proj_years, ])
}))
saveRDS(forecast_F_range, "model/forecast/forecast_F_range.rds")
