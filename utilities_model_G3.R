# Gadget3 model actions, parameters and summaries, shared by the model, output
# and report scripts

# The model definitions are in data/model.R (boot/initial/data/model.R).
# Scripts source("data/model.R") before calling util_model_build(), which reads
# the definitions from the calling script. The model
# is code, not a configuration file: edit the settings and the functions below
# to describe how the stocks and fleets are modelled. The example is a single
# stock with half-year steps, one commercial fleet (landings data) and one
# survey fleet, fitted to length distributions, age-length keys and
# length-group survey indices.
#
# A fleet with a step in g3_settings$survey_steps is a survey fleet; every
# other fleet is commercial, with <fleet>_landings data. Data sets are named
# <source>_<type> (see data_G3.R); catch distributions are fitted to the catch
# of their fleet. Fleet selection is by species (<species>.<fleet>.alpha,
# .l50), so it is shared by the stocks of a species.

library(gadget3)

g3_settings <- list(
  # Survey fleets and the step each is in (a survey takes a nominal 1 kg)
  survey_steps = c(surv = 1),
  fbar_ages = 4:8,
  # The harvest rate of a projection year is split among the commercial
  # fleets by their share of the landings in the last hr_share_years data
  # years
  hr_share_years = 1,
  # Survey indices whose slope on the model abundance (log scale) is
  # estimated; the others are proportional (slope 1)
  si_free_slope = character(),
  # Fitting
  reltol = 1e-10,
  maxit = 2000,
  # Lower bound on the variance of the survey index residuals (log scale) in
  # the reweighting
  cv_floor = 0.01
)

# A list of stocks or fleets, named by their gadget3 names
g3_by_name <- function(x) {
  stats::setNames(x, vapply(x, function(st) st$name, character(1)))
}

# The species of the stocks (the first part of their names). The template
# models one species: the recruitment parameters are by species
g3_species <- function(stocks) {
  sp <- unique(vapply(stocks, function(st) st$name_parts[[1]], character(1)))
  if (length(sp) != 1) stop("stocks of more than one species: ",
                            paste(sp, collapse = ", "))
  sp
}

# The names of the mature stocks: those with a maturity name part of "mat",
# e.g. g3_stock(c(species = "fish", maturity = "mat"), ...). None in a model
# without separate mature stocks
util_mature_stocks <- function(stocks) {
  mature <- vapply(stocks, function(st) {
    parts <- st$name_parts
    any(names(parts) %in% "maturity" & parts == "mat")
  }, logical(1))
  vapply(stocks[mature], function(st) st$name, character(1))
}

# Youngest and oldest ages of the stocks
g3_min_age <- function(stocks) {
  min(unlist(lapply(stocks, g3_stock_def, "minage")))
}
g3_max_age <- function(stocks) {
  max(unlist(lapply(stocks, g3_stock_def, "maxage")))
}

# Commercial fleets: the names of the fleets that are not surveys
g3_comm_fleets <- function(fleets, s = g3_settings) {
  fleets <- names(g3_by_name(fleets))
  missing <- setdiff(names(s$survey_steps), fleets)
  if (length(missing) > 0) {
    stop("g3_settings$survey_steps: no fleet ", paste(missing, collapse = ", "),
         " in data/model.R")
  }
  setdiff(fleets, names(s$survey_steps))
}

# The model definitions of data/model.R, as sourced into env (the script that
# calls util_model_build())
g3_model_def <- function(env) {
  vars <- c("start_year", "step_lengths", "project_years", "mlgg", "stocks",
            "fleets")
  missing <- vars[!vapply(vars, exists, logical(1), envir = env)]
  if (length(missing) > 0) {
    stop(paste(missing, collapse = ", "), " not found: ",
         "source(\"data/model.R\") before building the model")
  }
  mget(vars, envir = env, inherits = TRUE)
}

# Data sets are named <source>_<type>. The type of each data set: "landings",
# "catch" (a catch distribution: ldist, aldist, matp, sexdist) or "index"
# (a survey index: SI, len<n>SI); NA for other names
g3_data_type <- function(x) {
  type <- ifelse(grepl("_", x), sub("^.*_", "", x), "")
  ifelse(type == "landings", "landings",
         ifelse(type %in% c("ldist", "aldist", "matp", "sexdist"), "catch",
                ifelse(grepl("^(len[0-9]+)?SI$", type), "index", NA)))
}
# The source (fleet or survey) of each data set
g3_data_source <- function(x) sub("_[^_]*$", "", x)

# Last data year: the last year with landings
g3_end_year <- function(d) {
  landings <- d[g3_data_type(names(d)) %in% "landings"]
  max(unlist(lapply(landings, function(x) x$year)))
}

# Model actions
#
# d: list of data frames from data/g3_data.rds
# end_year: last data year
# s: settings
# env: where data/model.R was sourced; by default the caller
g3_model_actions <- function(d, end_year, s = g3_settings,
                             env = parent.frame()) {
  m <- g3_model_def(env)
  stocks <- g3_by_name(m$stocks)
  fleets <- g3_by_name(m$fleets)
  species <- g3_species(stocks)
  comm <- g3_comm_fleets(fleets, s)
  if (length(comm) == 0) stop("no commercial fleet in data/model.R")
  missing <- comm[!paste0(comm, "_landings") %in% names(d)]
  if (length(missing) > 0) {
    stop("no <fleet>_landings data for the commercial fleet ",
         paste(missing, collapse = ", "))
  }
  proj_years <- seq(end_year + 1, length.out = m$project_years)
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
    ifmissing = proj_table(paste0(species, ".rec.proj"), 1)
  )

  # The same actions for each stock. For immature and mature stocks, recruit
  # into the immature stock only and mature it into the mature stock (see the
  # README)
  stock_actions <- lapply(stocks, function(stock) list(
    g3a_initialconditions_normalcv(
      stock,
      # Ages above the recruitment age; the first year class comes from
      # recruitment
      run_f = quote(cur_time == 0L && age > stock__minage)
    ),
    g3a_renewal_normalcv(stock, factor_f = rec, run_step = 1),
    g3a_growmature(stock, g3a_grow_impl_bbinom(maxlengthgroupgrowth = m$mlgg)),
    g3a_naturalmortality(stock),
    g3a_age(stock)
  ))

  landings <- function(name, x) {
    g3_timeareadata(name, x[intersect(c("year", "step", "area", "weight"),
                                      names(x))], "weight")
  }
  suit <- g3_suitability_exponentiall50(
    g3_parameterized("alpha", by_stock = "species", by_predator = TRUE),
    g3_parameterized("l50", by_stock = "species", by_predator = TRUE)
  )
  # Commercial fleets: landings in data years; in projection years the
  # harvest rate of the year (hr.<year>, a proportion of the suitable biomass
  # a year, spread over the steps by their length) times the fleet's share
  # (<fleet>.hr_share), set by the forecast
  comm_fleet <- function(f) {
    hr <- stats::as.formula(call("~", call(
      "*", proj_table("hr", 0),
      g3_parameterized(paste0(f, ".hr_share"), value = 1, optimise = FALSE)
    )))
    attr(hr, "catchability_unit") <- "harvest-rate-year"
    g3a_predate(
      fleets[[f]], stocks,
      suitabilities = suit,
      catchability_f = g3a_predate_catchability_project(
        quota_f = hr,
        landings_f = landings(paste0(f, "_landings"),
                              d[[paste0(f, "_landings")]]),
        interim_f = NULL,
        unit = "biomass"
      )
    )
  }
  # Surveys: a nominal 1 kg in their step, so they remove nothing
  surv_fleet <- function(f) {
    surv_landings <- data.frame(
      year = m$start_year:end_year, step = s$survey_steps[[f]], weight = 1
    )
    g3a_predate(
      fleets[[f]], stocks,
      suitabilities = suit,
      catchability_f = g3a_predate_catchability_totalfleet(
        landings(paste0(f, "_landings"), surv_landings)
      ),
      run_f = quote(!cur_year_projection)
    )
  }
  fleet_actions <- c(lapply(comm, comm_fleet),
                     lapply(names(s$survey_steps), surv_fleet))

  # Catch distributions, fitted to the catch of their fleet
  cdist <- function(name) {
    fleet <- g3_data_source(name)
    if (!fleet %in% names(fleets)) {
      stop(name, ": no fleet ", fleet, " in data/model.R")
    }
    g3l_catchdistribution(
      name, d[[name]], fleets = fleets[fleet], stocks = stocks,
      function_f = g3l_distribution_sumofsquares(),
      report = TRUE, nll_breakdown = TRUE
    )
  }
  si <- names(d)[g3_data_type(names(d)) %in% "index"]
  dists <- names(d)[g3_data_type(names(d)) %in% "catch"]
  likelihood_actions <- c(
    list(g3l_understocking(stocks, nll_breakdown = TRUE, weight = 1e6)),
    lapply(dists, cdist),
    lapply(si, function(name) {
      g3l_abundancedistribution(
        name, d[[name]], stocks = stocks,
        function_f = g3l_distribution_surveyindices_log(
          alpha = NULL, beta = if (name %in% s$si_free_slope) NULL else 1
        ),
        report = TRUE, nll_breakdown = TRUE
      )
    })
  )

  c(
    list(g3a_time(m$start_year, end_year, step_lengths = m$step_lengths)),
    stock_actions, fleet_actions, likelihood_actions
  )
}

# Starting values, bounds and which parameters are estimated
#
# stocks: list of stocks, from data/model.R
g3_model_params <- function(template, stocks, s = g3_settings) {
  midlen <- unlist(lapply(stocks, g3_stock_def, "midlen"))
  template |>
    g3_init_val("*.rec.scalar", 1e3, optimise = FALSE) |>
    g3_init_val("*.rec.#", 5, lower = 0.01, upper = 50) |>
    g3_init_val("*.rec.proj.#", 1, optimise = FALSE) |>
    g3_init_val("*.init.scalar", 5e3, lower = 10, upper = 1e5) |>
    g3_init_val("*.init.#", 1, optimise = FALSE) |>
    g3_init_val("init.F", 0.3, lower = 0.01, upper = 1.5) |>
    g3_init_val("recage", g3_min_age(stocks), optimise = FALSE) |>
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
    g3_init_val("hr.#", 0, optimise = FALSE)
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
# The model definitions are those of data/model.R, which the calling script
# has sourced (or as sourced into env).
#
# params: optional data frame (switch, value) of parameter values to use as
# starting values, e.g. last year's estimates
util_model_build <- function(d, end_year, params = NULL, s = g3_settings,
                             env = parent.frame()) {
  m <- g3_model_def(env)
  actions <- g3_model_actions(d, end_year, s, env)
  actions <- c(actions, list(g3a_report_detail(actions)))
  tmb_model <- g3_to_tmb(actions)
  tmb_param <- g3_model_params(attr(tmb_model, "parameter_template"),
                               m$stocks, s)
  if (!is.null(params)) tmb_param <- g3_params_update(tmb_param, params)
  # Shares of the commercial fleets in the projected harvest rate
  comm <- g3_comm_fleets(m$fleets, s)
  share_years <- end_year - seq_len(s$hr_share_years) + 1
  w <- vapply(comm, function(f) {
    x <- d[[paste0(f, "_landings")]]
    sum(x$weight[x$year %in% share_years])
  }, numeric(1))
  tmb_param$value[paste0(comm, ".hr_share")] <- as.list(w / sum(w))
  tmb_model <- g3_to_tmb(c(actions, list(g3l_bounds_penalty(tmb_param))))
  list(
    actions = actions,
    tmb_model = tmb_model,
    tmb_param = tmb_param,
    r_model = g3_to_r(attr(tmb_model, "actions"))
  )
}

# Quantities at age by year from a model report (the attributes of an R model
# run with report_detail = 1), summed over the stocks of the model:
#   n    numbers at the start of the year
#   sw   mean weight (kg) at the start of the year
#   mat  proportion mature at the start of the year: the share in the mature
#        stocks of a model with mature stocks (util_mature_stocks()), else from
#        the length ogive
#   c    numbers caught by the commercial fleets in the year
#   cw   mean weight (kg) in the catch
#   f    F, -log(1 - c / n)
#   rec  numbers recruited in the year
# Matrices with years in rows and ages in columns
#
# mat_l50, mat_alpha: maturity ogive by length, 1 / (1 + exp(-alpha (l - l50)))
# env: where data/model.R was sourced; by default the caller
util_model_atage <- function(r, mat_l50, mat_alpha, s = g3_settings,
                             env = parent.frame()) {
  mature <- util_mature_stocks(g3_model_def(env)$stocks)
  stocks <- sub("^dstart_(.*)__num$", "\\1",
                grep("^dstart_.*__num$", names(r), value = TRUE))
  time <- dimnames(r[[paste0("dstart_", stocks[1], "__num")]])$time
  year <- as.integer(sub("-.*", "", time))
  step <- as.integer(sub(".*-", "", time))
  years <- unique(year)
  first <- match(years, year)

  # By time and age for each stock, then summed over the stocks by age
  per_stock <- lapply(stocks, function(st) {
    num <- r[[paste0("dstart_", st, "__num")]]  # length, area, age, time
    wgt <- r[[paste0("dstart_", st, "__wgt")]]
    lower <- as.numeric(sub(":.*", "", dimnames(num)$length))
    mid <- lower + c(diff(lower), diff(lower)[length(lower) - 1]) / 2
    ogive <- if (length(mature) == 0) {
      1 / (1 + exp(-mat_alpha * (mid - mat_l50)))
    } else {
      rep(as.numeric(st %in% mature), length(mid))
    }
    # Biomass caught by the commercial fleets (every fleet but the surveys)
    cons_names <- grep(paste0("^detail_", st, "_.*__cons$"), names(r),
                       value = TRUE)
    fleet <- sub(paste0("^detail_", st, "_(.*)__cons$"), "\\1", cons_names)
    cons <- Reduce(`+`, r[cons_names[!fleet %in% names(s$survey_steps)]])
    by_age_time <- function(x) apply(x, c("time", "age"), sum)
    list(
      n = by_age_time(num),
      b = by_age_time(num * wgt),
      m = by_age_time(sweep(num, 1, ogive, "*")),
      cb = by_age_time(cons),
      cn = by_age_time(cons / ifelse(wgt > 0, wgt, 1))
    )
  })
  ages <- sort(unique(unlist(lapply(per_stock, function(x) {
    as.integer(sub("^age", "", colnames(x$n)))
  }))))
  total <- function(what) {
    out <- matrix(0, length(time), length(ages),
                  dimnames = list(time, ages))
    for (x in per_stock) {
      y <- x[[what]]
      out[, sub("^age", "", colnames(y))] <-
        out[, sub("^age", "", colnames(y))] + y
    }
    out
  }
  n_t <- total("n")
  b_t <- total("b")
  m_t <- total("m")
  cb_t <- total("cb")
  cn_t <- total("cn")
  per_year <- function(x) rowsum(x, year, reorder = FALSE)
  fix <- function(x) {
    rownames(x) <- years
    colnames(x) <- ages
    x
  }
  renewal <- grep("^detail_.*__renewalnum$", names(r), value = TRUE)
  rec <- tapply(Reduce(`+`, lapply(r[renewal], function(x) {
    apply(x, "time", sum)
  })), year, sum)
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
util_model_summary <- function(r, mat_l50, mat_alpha, s = g3_settings,
                               env = parent.frame()) {
  a <- util_model_atage(r, mat_l50, mat_alpha, s, env)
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
