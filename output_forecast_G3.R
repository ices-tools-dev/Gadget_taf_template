## Extract results of interest, write TAF output tables

## Before: model/forecast/forecast.rds, forecast_F_range.rds,
##         boot/data/reference_points.csv
## After: output/forecast: tab_fc_<scenario>.csv, tab_forecasts.txt,
##        ssb_blim_prob.csv, catch_options.csv, Large_F_range_forecast.csv

# The tables have the same names and columns as in the SAM template, so the
# SAG, ASD and report scripts read them the same way

library(TAF)

mkdir("output/forecast")

forecast <- readRDS("model/forecast/forecast.rds")
F_range <- readRDS("model/forecast/forecast_F_range.rds")
FC <- forecast$scenarios

refpts_path <- taf.data.path("reference_points.csv")
if (file.exists(refpts_path)) {
  Blim <- read.taf(refpts_path)$Blim
} else {
  Blim <- 90000 # PLACEHOLDER, just need Blim for this script
}

assess.yr <- forecast$int.yr
advice.yr <- forecast$advice.yr
years <- forecast$base.yr:(advice.yr + 1)

#==================================================================
# Write out forecast scenario tables
#==================================================================

# Median and 95% interval of the simulations, and the deterministic value
scenario_table <- function(x) {
  vars <- c(rec = "rec", ssb = "ssb", fbar = "fbar", catch = "catch")
  tab <- data.frame(year = years)
  for (v in names(vars)) {
    q <- sapply(years, function(y) {
      stats::quantile(x$sims[[vars[v]]][x$sims$year == y],
                      c(0.5, 0.025, 0.975), names = FALSE)
    })
    det <- x$deterministic[[vars[v]]][match(years, x$deterministic$year)]
    tab[paste0(v, c(":median", ":low", ":high", ":deterministic"))] <-
      cbind(t(q), det)
  }
  tab$hr <- c(NA, x$hr)[match(years, c(forecast$base.yr, names(x$hr)))]
  tab
}

writeLines("", con = "output/forecast/tab_forecasts.txt", sep = "\t")
for (i in seq_along(FC)) {
  fc_lab <- names(FC)[i]
  fc_tab <- scenario_table(FC[[i]])
  fname <- paste0("tab_fc_", gsub(" ", "_", fc_lab, fixed = TRUE), ".csv")
  write.taf(fc_tab, file.path("output/forecast", fname))
  write.table(x = paste("\n", fc_lab), file = "output/forecast/tab_forecasts.txt",
              append = TRUE, row.names = FALSE, col.names = FALSE,
              quote = FALSE, sep = "\t")
  # NB: The header is written separately, write.table() warns when appending
  # column names
  cat(paste(names(fc_tab), collapse = "\t"), "\n", sep = "",
      file = "output/forecast/tab_forecasts.txt", append = TRUE)
  write.table(x = fc_tab, file = "output/forecast/tab_forecasts.txt",
              append = TRUE, row.names = FALSE, col.names = FALSE,
              quote = FALSE, sep = "\t")
}

#==================================================================
# Calculate probability of falling below Blim
#==================================================================

ssb_blim_prob <- do.call(rbind, lapply(names(FC), function(x) {
  s <- FC[[x]]$sims
  data.frame(scenario = x, year = assess.yr:(assess.yr + 2),
             prob = sapply(assess.yr:(assess.yr + 2), function(y) {
               mean(s$ssb[s$year == y] < Blim)
             }))
}))

write.taf(c("ssb_blim_prob"), dir = "output/forecast", row.names = FALSE,
          quote = TRUE)

#==================================================================
# Catch options table, as in the advice sheet
#==================================================================

TAC <- forecast$TAC
catch_options <- do.call(rbind, lapply(names(FC), function(x) {
  d <- FC[[x]]$deterministic
  v <- function(var, y) d[[var]][d$year == y]
  prob <- ssb_blim_prob$prob[ssb_blim_prob$scenario == x &
                             ssb_blim_prob$year == advice.yr + 1]
  data.frame(scenario = x,
             catch = v("catch", advice.yr),
             # The model has no discards: all catch is landed
             landings = v("catch", advice.yr),
             discards = 0,
             fbar = v("fbar", advice.yr),
             ssb = v("ssb", advice.yr + 1),
             ssb_change = 100 * (v("ssb", advice.yr + 1) / v("ssb", advice.yr) - 1),
             tac_change = 100 * (v("catch", advice.yr) / TAC - 1),
             prob_below_blim = prob)
}))
names(catch_options)[-1] <- c(paste0(c("catch_", "landings_", "discards_",
                                       "fbar_"), advice.yr),
                              paste0("ssb_", advice.yr + 1),
                              "ssb_change_pct", "tac_change_pct",
                              paste0("prob_ssb_below_blim_", advice.yr + 1))
write.taf(catch_options, dir = "output/forecast")

#==================================================================
# Range of harvest rates in the advice year
#==================================================================

frange <- F_range[F_range$year == advice.yr, ]
ssb_next <- F_range[F_range$year == advice.yr + 1, c("hr", "ssb")]
Large_F_range_forecast <- data.frame(
  scenario = paste0("hr=", frange$hr), year = frange$year, hr = frange$hr,
  "fbar:median" = frange$fbar, "catch:median" = frange$catch,
  "ssb:median" = ssb_next$ssb[match(frange$hr, ssb_next$hr)],
  check.names = FALSE
)
write.taf(Large_F_range_forecast,
          file = file.path("output/forecast", "Large_F_range_forecast.csv"))
