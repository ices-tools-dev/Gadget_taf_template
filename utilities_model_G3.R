# Gadget3 model definition, shared by the model, output and report scripts

# The model is code, not a configuration file: edit the settings and the
# functions below to describe your stock. The example is a single stock with
# half-year steps, one commercial fleet (landings data) and one survey fleet,
# fitted to length distributions, age-length keys and length-group survey
# indices.

library(gadget3)

g3_settings <- list(
  species = "fish",
  start_year = 1995,
  step_lengths = c(6, 6),        # months in each step
  min_age = 1,
  max_age = 12,
  lengths = seq(10, 100, 4),     # lower ends of the length groups (cm)
  mlgg = 5,                      # maximum length-group growth in a step
  survey_step = 1,
  fbar_ages = 4:8,
  # Years with no catch at age (the stock is projected after the last data
  # year): the intermediate year, the advice year and the year after
  project_years = 3,
  # Fitting
  reltol = 1e-10,
  maxit = 2000,
  # Likelihood components fitted together in the iterative reweighting
  # (components not listed get their own weight). Grouping the survey indices
  # stops a single index being fitted (almost) exactly by the recruitment
  # parameters, which would give it an extreme weight
  grouping = list(
    si = c("si_surv_10_30", "si_surv_30_50", "si_surv_50_Inf"),
    surv = c("ldist_surv", "aldist_surv")
  ),
  # Lower bound on the variance of the survey index residuals (log scale) in
  # the reweighting
  cv_floor = 0.01
)

g3_stock_def_fish <- function(s = g3_settings) {
  g3_stock(s$species, s$lengths) |>
    g3s_livesonareas(c(area = 1L)) |>
    g3s_age(s$min_age, s$max_age)
}

# Model actions
#
# d: list of data frames from data/g3_data.rds
# end_year: last data year
# s: settings
g3_model_actions <- function(d, end_year, s = g3_settings) {
  stock <- g3_stock_def_fish(s)
  stocks <- list(stock)
  comm <- g3_fleet("comm") |> g3s_livesonareas(c(area = 1L))
  surv <- g3_fleet("surv") |> g3s_livesonareas(c(area = 1L))
  proj_years <- seq(end_year + 1, length.out = s$project_years)
  # A parameter for each projection year (g3_param_table is only available
  # inside model formulas)
  proj_table <- function(name, value) {
    substitute(
      g3_param_table(name, expand.grid(cur_year = years), value = value,
                     optimise = FALSE),
      list(name = name, years = proj_years, value = value)
    )
  }

  # Recruitment by year; in projection years a fixed value per year, set by
  # the forecast (mean or resampled historical recruitment)
  rec <- g3_parameterized(
    "rec", by_stock = TRUE, by_year = TRUE,
    scale = g3_parameterized("rec.scalar", by_stock = TRUE),
    ifmissing = proj_table(paste0(s$species, ".rec.proj"), 1)
  )

  stock_actions <- list(
    g3a_initialconditions_normalcv(
      stock,
      # Ages above the recruitment age; the first year class comes from
      # recruitment
      run_f = quote(cur_time == 0L && age > stock__minage)
    ),
    g3a_renewal_normalcv(stock, factor_f = rec, run_step = 1),
    g3a_growmature(stock, g3a_grow_impl_bbinom(maxlengthgroupgrowth = s$mlgg)),
    g3a_naturalmortality(stock),
    g3a_age(stock)
  )

  landings <- function(name, x) {
    g3_timeareadata(name, x[intersect(c("year", "step", "area", "weight"),
                                      names(x))], "weight")
  }
  # Survey "landings": a nominal 1 kg, so the survey removes nothing
  surv_landings <- data.frame(
    year = s$start_year:end_year, step = s$survey_step, weight = 1
  )
  # Commercial fleet: landings in data years; in projection years a harvest
  # rate by year (a proportion of the suitable biomass a year, spread over the
  # steps by their length), set by the forecast
  hr <- stats::as.formula(call("~", proj_table("comm.hr", 0)))
  attr(hr, "catchability_unit") <- "harvest-rate-year"
  fleet_actions <- list(
    g3a_predate(
      comm, stocks,
      suitabilities = g3_suitability_exponentiall50(),
      catchability_f = g3a_predate_catchability_project(
        quota_f = hr,
        landings_f = landings("landings_comm", d$landings_comm),
        interim_f = NULL,
        unit = "biomass"
      )
    ),
    g3a_predate(
      surv, stocks,
      suitabilities = g3_suitability_exponentiall50(),
      catchability_f = g3a_predate_catchability_totalfleet(
        landings("landings_surv", surv_landings)
      ),
      run_f = quote(!cur_year_projection)
    )
  )

  cdist <- function(name, fleet) {
    g3l_catchdistribution(
      name, d[[name]], fleets = list(fleet), stocks = stocks,
      function_f = g3l_distribution_sumofsquares(),
      report = TRUE, nll_breakdown = TRUE
    )
  }
  si <- names(d)[grepl("^si_", names(d))]
  likelihood_actions <- c(
    list(
      g3l_understocking(stocks, nll_breakdown = TRUE, weight = 1e6),
      cdist("ldist_comm", comm),
      cdist("ldist_surv", surv),
      cdist("aldist_surv", surv)
    ),
    lapply(si, function(name) {
      g3l_abundancedistribution(
        name, d[[name]], stocks = stocks,
        function_f = g3l_distribution_surveyindices_log(alpha = NULL, beta = 1),
        report = TRUE, nll_breakdown = TRUE
      )
    })
  )

  c(
    list(g3a_time(s$start_year, end_year, step_lengths = s$step_lengths)),
    stock_actions, fleet_actions, likelihood_actions
  )
}

# Starting values, bounds and which parameters are estimated
g3_model_params <- function(template, s = g3_settings) {
  midlen <- s$lengths + diff(s$lengths)[1] / 2
  template |>
    g3_init_val("*.rec.scalar", 1e3, optimise = FALSE) |>
    g3_init_val("*.rec.#", 5, lower = 0.01, upper = 50) |>
    g3_init_val("*.rec.proj.#", 1, optimise = FALSE) |>
    g3_init_val("*.init.scalar", 5e3, lower = 10, upper = 1e5) |>
    g3_init_val("*.init.#", 1, optimise = FALSE) |>
    g3_init_val("init.F", 0.3, lower = 0.01, upper = 1.5) |>
    g3_init_val("recage", s$min_age, optimise = FALSE) |>
    g3_init_val("*.M.#", 0.2, optimise = FALSE) |>
    g3_init_val("*.Linf", max(midlen), lower = 0.6 * max(midlen),
                upper = 1.5 * max(midlen)) |>
    g3_init_val("*.K", 0.15, lower = 0.04, upper = 0.6) |>
    g3_init_val("*.t0", -0.5, lower = -2, upper = 0.5) |>
    g3_init_val("*.lencv", 0.1, optimise = FALSE) |>
    g3_init_val("*.bbin", 10, lower = 1, upper = 1000) |>
    g3_init_val("*.walpha", 1e-5, optimise = FALSE) |>
    g3_init_val("*.wbeta", 3, optimise = FALSE) |>
    g3_init_val("*.*.alpha", 0.2, lower = 0.01, upper = 2) |>
    g3_init_val("*.*.l50", stats::median(midlen), lower = min(midlen),
                upper = max(midlen)) |>
    g3_init_val("*_weight", 1, optimise = FALSE) |>
    g3_init_val("comm.hr.#", 0, optimise = FALSE)
}

# Parameter table with the values of params (switch, value) where the
# switches match
g3_params_update <- function(template, params) {
  known <- intersect(params$switch, template$switch)
  i <- match(known, params$switch)
  template$value[match(known, template$switch)] <- as.list(params$value)[i]
  template
}

# TMB model with the bounds penalty, and the matching R model
#
# params: optional data frame (switch, value) of parameter values to use as
# starting values, e.g. last year's estimates
g3_model_build <- function(d, end_year, params = NULL, s = g3_settings) {
  actions <- g3_model_actions(d, end_year, s)
  actions <- c(actions, list(g3a_report_detail(actions)))
  tmb_model <- g3_to_tmb(actions)
  tmb_param <- g3_model_params(attr(tmb_model, "parameter_template"), s)
  if (!is.null(params)) tmb_param <- g3_params_update(tmb_param, params)
  tmb_model <- g3_to_tmb(c(actions, list(g3l_bounds_penalty(tmb_param))))
  list(
    actions = actions,
    tmb_model = tmb_model,
    tmb_param = tmb_param,
    r_model = g3_to_r(attr(tmb_model, "actions"))
  )
}

# Quantities at age by year from a model report (the attributes of an R model
# run with report_detail = 1):
#   n    numbers at the start of the year
#   sw   mean weight (kg) at the start of the year
#   mat  proportion mature at the start of the year, from the length ogive
#   c    numbers caught by the commercial fleet in the year
#   cw   mean weight (kg) in the catch
#   f    F, -log(1 - c / n)
#   rec  numbers recruited in the year
# Matrices with years in rows and ages in columns
#
# mat_l50, mat_alpha: maturity ogive by length, 1 / (1 + exp(-alpha (l - l50)))
g3_model_atage <- function(r, mat_l50, mat_alpha) {
  num <- r$dstart_fish__num            # length, area, age, time
  wgt <- r$dstart_fish__wgt
  cons <- r$detail_fish_comm__cons     # biomass caught
  dn <- dimnames(num)
  year <- as.integer(sub("-.*", "", dn$time))
  step <- as.integer(sub(".*-", "", dn$time))
  years <- unique(year)
  first <- match(years, year)
  lower <- as.numeric(sub(":.*", "", dn$length))
  mid <- lower + c(diff(lower), diff(lower)[length(lower) - 1]) / 2
  ogive <- 1 / (1 + exp(-mat_alpha * (mid - mat_l50)))

  by_age_time <- function(x) apply(x, c("time", "age"), sum)
  n_t <- by_age_time(num)
  b_t <- by_age_time(num * wgt)
  m_t <- by_age_time(sweep(num, 1, ogive, "*"))
  cb_t <- by_age_time(cons)
  cn_t <- by_age_time(cons / ifelse(wgt > 0, wgt, 1))
  per_year <- function(x) rowsum(x, year, reorder = FALSE)
  ages <- sub("^age", "", colnames(n_t))
  fix <- function(x) {
    rownames(x) <- years
    colnames(x) <- ages
    x
  }
  rec <- tapply(apply(r$detail_fish__renewalnum, "time", sum), year, sum)
  # The recruitment age enters during the first step: its numbers are the
  # recruits, and its weight and maturity those at the start of the second
  # step
  at <- function(x, t) fix(x[t, , drop = FALSE])
  n <- at(n_t, first)
  sw <- ifelse(n > 0, at(b_t, first) / n, 0)
  mat <- ifelse(n > 0, at(m_t, first) / n, 0)
  if (length(unique(step)) > 1) {
    t2 <- pmin(first + 1, length(year))
    n2 <- at(n_t, t2)[, 1]
    sw[, 1] <- ifelse(n2 > 0, at(b_t, t2)[, 1] / n2, 0)
    mat[, 1] <- ifelse(n2 > 0, at(m_t, t2)[, 1] / n2, 0)
  }
  n[, 1] <- n[, 1] + rec
  c <- fix(per_year(cn_t))
  cb <- fix(per_year(cb_t))
  list(
    n = n, sw = sw, mat = mat, c = c,
    cw = ifelse(c > 0, cb / c, 0),
    f = -log(pmax(1 - c / ifelse(n > 0, n, 1), 1e-12)),
    rec = rec
  )
}

# Yearly summary from a model report: recruitment (numbers recruited in the
# year), SSB and total biomass (start of the year, tonnes), catch (tonnes) and
# Fbar over g3_settings$fbar_ages
g3_model_summary <- function(r, mat_l50, mat_alpha, s = g3_settings) {
  a <- g3_model_atage(r, mat_l50, mat_alpha)
  data.frame(
    row.names = NULL,
    year = as.integer(rownames(a$n)),
    rec = as.vector(a$rec),
    # Start of the year, so without the year's recruits
    ssb = rowSums((a$n * a$sw * a$mat)[, -1, drop = FALSE]) / 1e3,
    tsb = rowSums((a$n * a$sw)[, -1, drop = FALSE]) / 1e3,
    catch = rowSums(a$c * a$cw) / 1e3,
    fbar = rowMeans(a$f[, as.character(s$fbar_ages), drop = FALSE])
  )
}
