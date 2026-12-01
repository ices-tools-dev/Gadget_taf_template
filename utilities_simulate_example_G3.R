# Simulate the example data in boot/initial/data/g3_data

# Not part of the assessment: run once, by hand, to (re)create the example.
# The example is a simulated stock, so the template holds no real data. Replace
# boot/initial/data/g3_data with your own stock's data and delete this script.

# Before: boot/initial/data/model.R (model definitions),
#         utilities_model_G3.R (settings)
# After:  boot/initial/data/g3_data/*.csv, boot/initial/data/maturity.csv,
#         boot/initial/data/g3_data_truth.csv (the simulated stock, to compare
#         the fit with)

library(TAF)
taf.library(gadget3) # boot/SOFTWARE.bib
source("utilities_model_G3.R")
source("boot/initial/data/model.R") # model definitions

set.seed(20261130)
s <- g3_settings
end_year <- 2025
years <- start_year:end_year
out_dir <- "boot/initial/data/g3_data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Operating model: the stock of model.R, fished by its commercial fleet at a
# known harvest rate, and its survey, which removes (almost) nothing
stock <- fish
actions <- list(
  g3a_time(start_year, end_year, step_lengths = step_lengths),
  g3a_initialconditions_normalcv(
    stock, run_f = quote(cur_time == 0L && age > stock__minage)
  ),
  g3a_renewal_normalcv(stock, run_step = 1),
  g3a_growmature(stock, g3a_grow_impl_bbinom(maxlengthgroupgrowth = mlgg)),
  g3a_naturalmortality(stock),
  g3a_age(stock),
  g3a_predate(
    comm, list(stock), suitabilities = g3_suitability_exponentiall50(),
    catchability_f = g3a_predate_catchability_linearfleet(
      g3_parameterized("hr", by_year = TRUE, by_predator = TRUE)
    )
  ),
  g3a_predate(
    surv, list(stock), suitabilities = g3_suitability_exponentiall50(),
    catchability_f = g3a_predate_catchability_linearfleet(1e-6),
    run_f = quote(cur_step == 1L)
  )
)
om <- g3_to_r(c(actions, list(g3a_report_detail(actions))))

# Harvest rate: development to a peak in the late 2000s, then a reduction
hr <- c(seq(0.15, 0.5, length.out = 14), seq(0.5, 0.2, length.out = 10),
        rep(0.2, length(years) - 24))
rec <- exp(stats::rnorm(length(years), 0, 0.6) - 0.6^2 / 2)
truth <- attr(om, "parameter_template") |>
  g3_init_val("fish.rec.scalar", 500) |>
  g3_init_val("fish.rec.#", 10 * rec) |>
  g3_init_val("fish.init.scalar", 500) |>
  g3_init_val("fish.init.#", 10) |>
  g3_init_val("init.F", 0.2) |>
  g3_init_val("recage", g3_min_age(stocks)) |>
  g3_init_val("fish.M.#", 0.2) |>
  g3_init_val("fish.Linf", 95) |>
  g3_init_val("fish.K", 0.17) |>
  g3_init_val("fish.t0", -0.3) |>
  g3_init_val("fish.lencv", 0.1) |>
  g3_init_val("fish.bbin", 20) |>
  g3_init_val("fish.walpha", 1e-5) |>
  g3_init_val("fish.wbeta", 3) |>
  g3_init_val("fish.comm.alpha", 0.25) |>
  g3_init_val("fish.comm.l50", 55) |>
  g3_init_val("fish.surv.alpha", 0.3) |>
  g3_init_val("fish.surv.l50", 25) |>
  g3_init_val("comm.hr.#", hr) |>
  g3_init_val("report_detail", 1)
r <- attributes(om(truth))

num <- r$dstart_fish__num            # length, area, age, time
wgt <- r$dstart_fish__wgt
time <- dimnames(num)$time
yr <- as.integer(sub("-.*", "", time))
st <- as.integer(sub(".*-", "", time))
lower <- as.numeric(sub(":.*", "", dimnames(num)$length))
len_group <- sprintf("[%g,%s)", lower, c(lower[-1], "Inf"))

caught_num <- function(fleet) {
  w <- r[[paste0("detail_fish_", fleet, "__cons")]]
  w / ifelse(wgt > 0, wgt, 1)
}
c_comm <- caught_num("comm")
c_surv <- caught_num("surv")

# Landings (kg) by year and step
landings_comm <- data.frame(
  year = yr, step = st,
  weight = round(apply(r$detail_fish_comm__cons, "time", sum))
)

# Length distributions: multinomial samples from the catch in numbers
sample_ldist <- function(cn, n, steps) {
  do.call(rbind, lapply(which(st %in% steps), function(t) {
    p <- rowSums(cn[, 1, , t])
    data.frame(year = yr[t], step = st[t], length = len_group,
               number = as.vector(stats::rmultinom(1, n, p / sum(p))))
  }))
}
ldist_comm <- sample_ldist(c_comm, 1500, 1:2)
ldist_surv <- sample_ldist(c_surv, 1000, fleet_settings$surv$survey_step)

# Age-length key from the survey: 400 aged fish a year
aldist_surv <- do.call(rbind, lapply(which(st == fleet_settings$surv$survey_step), function(t) {
  p <- c_surv[, 1, , t]
  x <- matrix(stats::rmultinom(1, 400, p / sum(p)), nrow(p))
  data.frame(year = yr[t], step = st[t],
             age = rep(g3_min_age(stocks):g3_max_age(stocks), each = nrow(p)),
             length = rep(len_group, ncol(p)), number = as.vector(x))
}))
aldist_surv <- aldist_surv[aldist_surv$number > 0, ]

# Survey indices by length group, in thousands, lognormal error with CV 0.25.
# The numbers are those at the end of the survey step (the start of the next),
# where the model's likelihood compares them
si_groups <- list(c(10, 30), c(30, 50), c(50, Inf))
for (g in si_groups) {
  in_group <- lower >= g[1] & lower < g[2]
  t <- which(st == fleet_settings$surv$survey_step)
  n <- apply(num[in_group, 1, , t + 1, drop = FALSE], 4, sum)
  si <- data.frame(year = yr[t], step = st[t],
                   length = sprintf("[%g,%g)", g[1], g[2]),
                   number = signif(1e-3 * n * exp(stats::rnorm(length(t), 0, 0.25) -
                                                    0.25^2 / 2), 4))
  write.csv(si, file.path(out_dir, sprintf("surv_len%gSI.csv", g[1])),
            row.names = FALSE)
}

write.csv(landings_comm, file.path(out_dir, "comm_landings.csv"), row.names = FALSE)
write.csv(ldist_comm, file.path(out_dir, "comm_ldist.csv"), row.names = FALSE)
write.csv(ldist_surv, file.path(out_dir, "surv_ldist.csv"), row.names = FALSE)
write.csv(aldist_surv, file.path(out_dir, "surv_aldist.csv"), row.names = FALSE)

# Maturity ogive by length, for SSB
mat <- data.frame(mat_l50 = 50, mat_alpha = 0.25)
write.csv(mat, "boot/initial/data/maturity.csv", row.names = FALSE)

# The simulated stock: recruitment, SSB, total biomass, catch and Fbar
truth_summary <- util_model_summary(r, mat$mat_l50, mat$mat_alpha)
write.csv(signif(truth_summary, 6), "boot/initial/data/g3_data_truth.csv",
          row.names = FALSE)
print(truth_summary)
