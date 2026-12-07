# Simulate the example data in boot/initial/data/g3_data

# Not part of the assessment: run once, by hand, to (re)create the example.
# The example is a simulated stock, so the template holds no real data. Replace
# boot/initial/data/g3_data with your own stock's data and delete this script.

# Before: boot/initial/data/model.R (model definitions),
#         utilities_model_G3.R
# After:  boot/initial/data/g3_data/*.csv, boot/initial/data/maturity.csv,
#         boot/initial/data/g3_data_truth.csv (the simulated stock, to compare
#         the fit with)

library(TAF)
taf.library(gadget3) # boot/SOFTWARE.bib
source("utilities_model_G3.R")
source("boot/initial/data/model.R") # model definitions

set.seed(20261130)
end_year <- 2025
years <- start_year:end_year
out_dir <- "boot/initial/data/g3_data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
unlink(dir(out_dir, pattern = "\\.csv$", full.names = TRUE))

# Operating model: the stocks of model.R, with the model's own stock dynamics
# (util_stock_actions()), fished by its commercial fleets at known harvest
# rates, and its survey, which removes (almost) nothing
m <- util_model_def(environment())
survey_step <- 1L  # the step the survey samples in
selection <- g3_suitability_exponentiall50(by_stock = stocks)
actions <- c(
  list(g3a_time(start_year, end_year, step_lengths = step_lengths)),
  util_stock_actions(
    m,
    rec = g3_parameterized("rec", by_stock = stocks, by_year = TRUE,
                           scale = g3_parameterized("rec.scalar",
                                                    by_stock = stocks)),
    M = g3_parameterized("M", by_stock = stocks, by_age = TRUE)
  ),
  lapply(names(fleets), function(f) g3a_predate(
    fleets[[f]], stocks, suitabilities = selection,
    catchability_f = g3a_predate_catchability_linearfleet(
      g3_parameterized("hr", by_year = TRUE, by_predator = TRUE)
    )
  )),
  list(g3a_predate(
    surveys$surv, stocks, suitabilities = selection,
    catchability_f = g3a_predate_catchability_linearfleet(1e-6),
    run_f = bquote(cur_step == .(survey_step))
  ))
)
om <- g3_to_r(c(actions, list(g3a_report_detail(actions))))

# Harvest rate: development to a peak in the late 2000s, then a reduction.
# The longline fleet's share grows from a fifth to a half
hr <- c(seq(0.15, 0.5, length.out = 14), seq(0.5, 0.2, length.out = 10),
        rep(0.2, length(years) - 24))
lln_share <- seq(0.2, 0.5, length.out = length(years))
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
  # Maturation by length, and the proportion mature at age initially
  g3_init_val("fish.mat.alpha", 0.2) |>
  g3_init_val("fish.mat.l50", 55) |>
  g3_init_val("fish.mat_initial_alpha", 1.5) |>
  g3_init_val("fish.mat_initial_a50", 5) |>
  g3_init_val("fish.bmt.alpha", 0.25) |>
  g3_init_val("fish.bmt.l50", 55) |>
  g3_init_val("fish.lln.alpha", 0.2) |>
  g3_init_val("fish.lln.l50", 70) |>
  g3_init_val("fish.surv.alpha", 0.3) |>
  g3_init_val("fish.surv.l50", 25) |>
  g3_init_val("bmt.hr.#", hr * (1 - lln_share)) |>
  g3_init_val("lln.hr.#", hr * lln_share) |>
  g3_init_val("report_detail", 1)
r <- attributes(om(truth))

# By stock: numbers and weight at the start of each step (length, area, age,
# time), and the numbers caught by a fleet
st_names <- vapply(stocks, function(s) s$name, character(1))
num <- lapply(st_names, function(s) r[[paste0("dstart_", s, "__num")]])
wgt <- lapply(st_names, function(s) r[[paste0("dstart_", s, "__wgt")]])
caught_num <- function(fleet) {
  lapply(names(st_names), function(i) {
    w <- r[[paste0("detail_", st_names[[i]], "_", fleet, "__cons")]]
    w / ifelse(wgt[[i]] > 0, wgt[[i]], 1)
  }) |> stats::setNames(names(st_names))
}
time <- dimnames(num[[1]])$time
yr <- as.integer(sub("-.*", "", time))
st <- as.integer(sub(".*-", "", time))
lower <- as.numeric(sub(":.*", "", dimnames(num[[1]])$length))
len_group <- sprintf("[%g,%s)", lower, c(lower[-1], "Inf"))
ages <- g3_min_age(stocks):g3_max_age(stocks)

# Summed over the stocks: by length and time, and by length, age and time
by_length <- function(x) {
  Reduce(`+`, lapply(x, function(a) apply(a, c("length", "time"), sum)))
}
by_length_age <- function(x) {
  out <- array(0, c(length(lower), length(ages), length(time)))
  for (a in x) {
    i <- match(as.integer(sub("^age", "", dimnames(a)$age)), ages)
    out[, i, ] <- out[, i, ] + a[, 1, , ]
  }
  out
}

# Landings (kg) by year and step
for (f in names(fleets)) {
  cons <- Reduce(`+`, lapply(st_names, function(s) {
    apply(r[[paste0("detail_", s, "_", f, "__cons")]], "time", sum)
  }))
  write.csv(data.frame(year = yr, step = st, weight = round(cons)),
            file.path(out_dir, paste0(f, "_landings.csv")), row.names = FALSE)
}

# Length distributions: multinomial samples from the catch in numbers
sample_ldist <- function(cn, n, steps) {
  cl <- by_length(cn)
  do.call(rbind, lapply(which(st %in% steps), function(t) {
    p <- cl[, t]
    data.frame(year = yr[t], step = st[t], length = len_group,
               number = as.vector(stats::rmultinom(1, n, p / sum(p))))
  }))
}
for (f in names(fleets)) {
  write.csv(sample_ldist(caught_num(f), 1000, 1:2),
            file.path(out_dir, paste0(f, "_ldist.csv")), row.names = FALSE)
}
c_surv <- caught_num("surv")
write.csv(sample_ldist(c_surv, 1000, survey_step),
          file.path(out_dir, "surv_ldist.csv"), row.names = FALSE)

# Age-length key from the survey: 400 aged fish a year
cla_surv <- by_length_age(c_surv)
aldist_surv <- do.call(rbind, lapply(which(st == survey_step), function(t) {
  p <- cla_surv[, , t]
  x <- matrix(stats::rmultinom(1, 400, p / sum(p)), nrow(p))
  data.frame(year = yr[t], step = st[t],
             age = rep(ages, each = nrow(p)),
             length = rep(len_group, ncol(p)), number = as.vector(x))
}))
aldist_surv <- aldist_surv[aldist_surv$number > 0, ]
write.csv(aldist_surv, file.path(out_dir, "surv_aldist.csv"), row.names = FALSE)

# Maturity by length from the survey: 500 fish a year, immature or mature
cls_surv <- lapply(c_surv, function(a) apply(a, c("length", "time"), sum))
matp_surv <- do.call(rbind, lapply(which(st == survey_step), function(t) {
  p <- vapply(cls_surv, function(x) x[, t], numeric(length(lower)))
  data.frame(year = yr[t], step = st[t],
             stock = rep(st_names, each = nrow(p)),
             length = rep(len_group, ncol(p)),
             number = as.vector(stats::rmultinom(1, 500, p / sum(p))))
}))
write.csv(matp_surv, file.path(out_dir, "surv_matp.csv"), row.names = FALSE)

# Survey indices by length group, in thousands, lognormal error with CV 0.25.
# The numbers are those at the end of the survey step (the start of the next),
# where the model's likelihood compares them
nl <- by_length(num)
si_breaks <- c(10, 30, 50, Inf)
for (g in seq_len(length(si_breaks) - 1)) {
  in_group <- lower >= si_breaks[g] & lower < si_breaks[g + 1]
  t <- which(st == survey_step)
  n <- colSums(nl[in_group, t + 1, drop = FALSE])
  si <- data.frame(year = yr[t], step = st[t],
                   length = sprintf("[%g,%g)", si_breaks[g], si_breaks[g + 1]),
                   number = signif(1e-3 * n * exp(stats::rnorm(length(t), 0, 0.25) -
                                                    0.25^2 / 2), 4))
  write.csv(si, file.path(out_dir, sprintf("surv_len%gSI.csv", si_breaks[g])),
            row.names = FALSE)
}

# Maturity ogive by length, for SSB in a single stock model
mat <- data.frame(mat_l50 = 55, mat_alpha = 0.2)
write.csv(mat, "boot/initial/data/maturity.csv", row.names = FALSE)

# The simulated stock: recruitment, SSB, total biomass, catch and Fbar
truth_summary <- util_model_summary(r, mat$mat_l50, mat$mat_alpha)
write.csv(signif(truth_summary, 6), "boot/initial/data/g3_data_truth.csv",
          row.names = FALSE)
print(truth_summary)
