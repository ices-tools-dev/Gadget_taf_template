# Gadget3 model actions, parameters and summaries, shared by the model, output
# and report scripts

# The model definitions are in data/model.R (boot/initial/data/model.R).
# Scripts source("data/model.R") before calling util_model_build(), which reads
# the definitions from the calling script. The model is code, not a
# configuration file: edit the functions below to describe how the stocks and
# fleets are modelled. The example has immature
# and mature stocks with half-year steps, two commercial fleets (landings
# data) and one survey fleet, fitted to length distributions, an age-length
# key, maturity by length and length-group survey indices.
#
# Commercial fleets have <fleet>_landings data; surveys take a nominal catch
# where they have catch distributions. Data sets are named <source>_<type>
# (see data_G3.R); catch distributions are fitted to the catch of their fleet
# or survey. Selection is by species (by default <species>.<fleet>.alpha,
# .l50, or the suitability in fleet_settings / survey_settings), so it is
# shared by the stocks of a species. likelihood_settings can change how a
# data set is compared with the model.

taf.library(gadget3) # boot/SOFTWARE.bib

# Youngest and oldest ages of the stocks
util_min_age <- function(stocks) min(unlist(g3_stock_def(stocks, "minage")))
util_max_age <- function(stocks) max(unlist(g3_stock_def(stocks, "maxage")))

# The model definitions of data/model.R, as sourced into env (the script that
# calls util_model_build())
util_model_def <- function(env) {
  vars <- c("start_year", "end_year", "step_lengths", "project_years",
            "stocks", "stock_settings", "fleets", "fleet_settings", "surveys",
            "survey_settings", "likelihood_settings", "init_params")
  missing <- vars[!vapply(vars, exists, logical(1), envir = env)]
  if (length(missing) > 0) {
    stop(paste(missing, collapse = ", "), " not found: ",
         "source(\"data/model.R\") before building the model")
  }
  m <- mget(vars, envir = env, inherits = TRUE)
  # The stocks: a single stock, or immature and mature stocks named imm and mat
  # (util_model_actions() decides each stock's actions by its name)
  if (length(m$stocks) == 1 &&
      isFALSE(names(m$stocks) %in% c("", "imm", "mat"))) {
    # 1-stock model, we'll produce a set of actions for a single stock
  } else if (identical(sort(names(m$stocks)), c("imm", "mat"))) {
    # 2-stock model, with immature/mature
  } else {
    stop(
      "Unknown stock names: ",
      paste(names(m$stocks), collapse = ", "),
      ". There should either be 1 stock, or 2 named imm & mat"
    )
  }
  for (x in c("fleet", "survey")) {
    unknown <- setdiff(names(m[[paste0(x, "_settings")]]),
                       names(m[[paste0(x, "s")]]))
    if (length(unknown) > 0) {
      stop(x, "_settings: no ", x, " ", paste(unknown, collapse = ", "),
           " in data/model.R")
    }
  }

  # The settings of each of items, by name: the defaults, then the unnamed
  # entries of settings (for every item), then the item's own entry
  fill_settings <- function(settings, items, defaults) {
    s_names <- names(settings) %||% rep("", length(settings))
    sapply(names(items), function(n) {
      Reduce(utils::modifyList, c(list(defaults), settings[s_names == ""],
                                  settings[s_names == n]))
    }, simplify = FALSE)
  }

  m$stock_settings <- fill_settings(
    m$stock_settings, m$stocks,
    defaults = list(
      # By age, shared by the stocks (a parameter table by age given the
      # stocks as by_stock covers all their ages, by_stock = "species" would
      # only cover the first stock's)
      M = g3_parameterized("M", by_stock = m$stocks, by_age = TRUE)
    )
  )
  m
}

# Ages over which F is averaged (Fbar), from stock_settings. Fbar is of the
# whole model, so the stocks that give fbar_ages must agree
#
# env: where data/model.R was sourced; by default the caller
util_fbar_ages <- function(env = parent.frame()) {
  stock_settings <- util_model_def(env)$stock_settings
  fbar_ages <- unique(lapply(stock_settings, function(x) x$fbar_ages))
  fbar_ages <- Filter(Negate(is.null), fbar_ages)
  if (length(fbar_ages) != 1) {
    stop("stock_settings: fbar_ages should be given once, ",
         "or the same for every stock")
  }
  fbar_ages[[1]]
}

# Data sets are named <source>_<type>. The type of each data set: "landings",
# "catch" (a catch distribution: ldist, aldist, matp, sexdist) or "index"
# (a survey index: SI, len<n>SI); NA for other names
util_data_type <- function(x) {
  type <- ifelse(grepl("_", x), sub("^.*_", "", x), "")
  ifelse(type == "landings", "landings",
         ifelse(type %in% c("ldist", "aldist", "matp", "sexdist"), "catch",
                ifelse(grepl("^(len[0-9]+)?SI$", type), "index", NA)))
}
# The source (fleet or survey) of each data set
util_data_source <- function(x) sub("_[^_]*$", "", x)

# Last data year: end_year in the model definitions, else the last year with
# landings
#
# d: list of data frames from data/g3_data.rds
# env: where data/model.R was sourced; by default the caller
util_end_year <- function(d, env = parent.frame()) {
  util_model_def(env)$end_year %||% {
    landings <- d[util_data_type(names(d)) %in% "landings"]
    max(unlist(lapply(landings, function(x) x$year)))
  }
}

# Actions of the stocks: initial numbers, recruitment, growth, maturation,
# natural mortality and ageing. The example data are simulated with these
# (utilities_simulate_example_G3.R)
#
# m: the model definitions (util_model_def())
# rec: recruitment by year
util_stock_actions <- function(m, rec) {
  stocks <- m$stocks
  # The actions of each stock depend on its name in the stocks list:
  # - "imm": recruits, and matures and ages into the mature stock;
  # - "mat": takes the fish maturing and ageing out of the immature stock;
  # - any other: a stock of the whole species, which recruits.
  lapply(names(stocks), function(role) {
    stock <- stocks[[role]]
    settings <- m$stock_settings[[role]]
    mature_into <- if (role == "imm") stocks["mat"] else list()

    init_mature_prop <- g3a_mature_constant(
      beta = g3_parameterized("mat_initial_alpha", by_stock = stocks),
      a50 = g3_parameterized("mat_initial_a50", by_stock = stocks)
    )

    c(list(
      g3a_initialconditions_normalcv(
        stock,
        factor_f = g3a_renewal_initabund(
          scalar = g3_parameterized("init.scalar", by_stock = stocks),
          init = g3_parameterized("init", value = 1, by_stock = stocks,
                                  by_age = TRUE),
          M = settings$M %||% stop("stock_settings: no M for stock ", role),
          proportion_f = if (role == "imm") {
            gadget3:::f_substitute(quote(1 - p), list(p = init_mature_prop))
          } else if (role == "mat") {
            init_mature_prop
          } else g3_formula(1)
        ),
        by_stock = stocks, wgt_by_stock = stocks,
        # A stock that recruits starts above the recruitment age; its first
        # year class comes from recruitment
        run_f = if (role != "mat") quote(cur_time == 0L && age > stock__minage)
                else quote(cur_time == 0L)
      )),
      # Every stock but a mature one recruits
      if (role != "mat") list(
        g3a_renewal_normalcv(stock, factor_f = rec, run_step = 1,
                             by_stock = stocks, wgt_by_stock = stocks)
      ),
      list(g3a_growmature(
        stock,
        g3a_grow_impl_bbinom(
          maxlengthgroupgrowth = settings$mlgg %||%
            stop("stock_settings: no mlgg for stock ", role),
          by_stock = stocks
        ),
        maturity_f = if (length(mature_into) > 0) {
          g3a_mature_continuous(by_stock = stocks)
        } else ~0,
        output_stocks = mature_into
      ),
      g3a_naturalmortality(stock, g3a_naturalmortality_exp(settings$M)),
      g3a_age(stock, output_stocks = mature_into)
    ))
  })
}

# Actions of the commercial fleets: landings in data years; in projection
# years the harvest rate of the year (hr.<year>, a proportion of the suitable
# biomass a year, spread over the steps by their length) times the fleet's
# share (<fleet>.quota.prop), both set by the forecast. Selection is the
# suitability in the fleet's settings, else exponential with an l50
# (<species>.<fleet>.alpha, .l50)
#
# m: the model definitions (util_model_def())
# d: list of data frames from data/g3_data.rds
# proj_years: the projection years
util_fleets_actions <- function(m, d, proj_years) {
  fleets <- m$fleets
  if (length(fleets) == 0) stop("no commercial fleet in data/model.R")
  missing <- names(fleets)[!paste0(names(fleets), "_landings") %in% names(d)]
  if (length(missing) > 0) {
    stop("no <fleet>_landings data for the commercial fleet ",
         paste(missing, collapse = ", "))
  }
  hr <- g3_parameterized("hr", by_year = proj_years, value = 0,
                         optimise = FALSE, ifmissing = 0)
  attr(hr, "catchability_unit") <- "harvest-rate-year"
  lapply(names(fleets), function(f) {
    landings <- d[[paste0(f, "_landings")]]
    g3a_predate(
      fleets[[f]], m$stocks,
      suitabilities = m$fleet_settings[[f]]$suitability %||%
        g3_suitability_exponentiall50(by_stock = m$stocks),
      catchability_f = g3a_predate_catchability_project(
        quota_f = hr,
        landings_f = g3_timeareadata(
          paste0(f, "_landings"),
          landings[intersect(c("year", "step", "area", "weight"),
                             names(landings))],
          "weight"
        ),
        interim_f = NULL,
        quota_prop = g3_parameterized("quota.prop", by_predator = TRUE,
                                      value = 1, optimise = FALSE),
        unit = "biomass"
      )
    )
  })
}

# Actions of the surveys: a nominal 1 kg, so they remove nothing, in the years
# and steps of their catch distributions. A survey with none (only indices)
# has no catch. Selection as for the commercial fleets, from the survey's
# settings
#
# m: the model definitions (util_model_def())
# d: list of data frames from data/g3_data.rds
util_surveys_actions <- function(m, d) {
  lapply(names(m$surveys), function(f) {
    dists <- names(d)[util_data_type(names(d)) %in% "catch" &
                        util_data_source(names(d)) == f]
    if (length(dists) == 0) return(list())
    surv_landings <- unique(do.call(rbind, lapply(d[dists], function(x) {
      x[c("year", "step")]
    })))
    surv_landings$weight <- 1
    g3a_predate(
      m$surveys[[f]], m$stocks,
      suitabilities = m$survey_settings[[f]]$suitability %||%
        g3_suitability_exponentiall50(by_stock = m$stocks),
      catchability_f = g3a_predate_catchability_totalfleet(
        g3_timeareadata(paste0(f, "_landings"), surv_landings, "weight")
      ),
      run_f = quote(!cur_year_projection)
    )
  })
}

# Model actions. The stocks are of one species
#
# d: list of data frames from data/g3_data.rds
# end_year: last data year
# env: where data/model.R was sourced; by default the caller
util_model_actions <- function(d, end_year, env = parent.frame()) {
  m <- util_model_def(env)
  stocks <- m$stocks
  fleets <- m$fleets
  surveys <- m$surveys
  proj_years <- seq(end_year + 1, length.out = m$project_years)

  # Recruitment by year; in projection years a fixed value per year, set by
  # the forecast (mean or resampled historical recruitment).
  # NB: TMB's at_def() will evaluate rec even in historical periods, so we need an ifmissing
  # - https://github.com/gadget-framework/gadget3/issues/281
  rec <- g3_parameterized(
    "rec", by_stock = stocks, by_year = TRUE,
    scale = g3_parameterized("rec.scalar", by_stock = stocks),
    ifmissing = g3_parameterized("rec.proj", by_stock = stocks,
                                 by_year = proj_years, value = 1,
                                 optimise = FALSE, ifmissing = NaN)
  )

  # Likelihood components: one for each catch distribution and survey index,
  # compared with the model by the function_f in likelihood_settings, else
  # default. function_f is passed as a variable, which gadget3 names the
  # component after the g3l_distribution_*() function that made it
  # (e.g. cdist_sumofsquares_<name>)
  si <- names(d)[util_data_type(names(d)) %in% "index"]
  dists <- names(d)[util_data_type(names(d)) %in% "catch"]
  unknown <- setdiff(names(m$likelihood_settings), c(dists, si))
  if (length(unknown) > 0) {
    stop("likelihood_settings: no catch distribution or survey index ",
         paste(unknown, collapse = ", "), " in the data")
  }
  lik_function <- function(name, default) {
    f <- m$likelihood_settings[[name]]$function_f
    if (is.null(f)) default else f
  }

  # Catch distributions, fitted to the catch of their fleet or survey
  cdist <- function(name) {
    fleet <- util_data_source(name)
    catchers <- c(fleets, surveys)
    if (!fleet %in% names(catchers)) {
      stop(name, ": no fleet or survey ", fleet, " in data/model.R")
    }
    f <- lik_function(name, g3l_distribution_sumofsquares())
    g3l_catchdistribution(
      name, d[[name]], fleets = catchers[fleet], stocks = stocks,
      function_f = f,
      report = TRUE, nll_breakdown = TRUE
    )
  }
  likelihood_actions <- c(
    list(g3l_understocking(stocks, nll_breakdown = TRUE, weight = 1e6)),
    lapply(dists, cdist),
    lapply(si, function(name) {
      f <- lik_function(name, g3l_distribution_surveyindices_log(
        # Slope on the model abundance (log scale): <index>.sibeta, 1 for a
        # proportional index, NaN for a slope fitted by regression
        alpha = NULL,
        beta = g3_parameterized(paste0(name, ".sibeta"), value = 1,
                                optimise = FALSE)
      ))
      g3l_abundancedistribution(
        name, d[[name]], stocks = stocks,
        function_f = f,
        report = TRUE, nll_breakdown = TRUE
      )
    })
  )

  c(
    list(g3a_time(m$start_year, end_year, step_lengths = m$step_lengths)),
    util_stock_actions(m, rec),
    util_fleets_actions(m, d, proj_years),
    util_surveys_actions(m, d),
    likelihood_actions
  )
}

# Parameter table with the values of params (switch, value) where the
# switches match
util_params_update <- function(template, params) {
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
util_model_build <- function(d, end_year, params = NULL,
                             env = parent.frame()) {
  m <- util_model_def(env)
  actions <- util_model_actions(d, end_year, env)
  actions <- c(actions, list(g3a_report_detail(actions)))
  tmb_model <- g3_to_tmb(actions)
  tmb_param <- m$init_params(attr(tmb_model, "parameter_template"), m$stocks)
  if (!is.null(params)) tmb_param <- util_params_update(tmb_param, params)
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
#        stock (stocks$mat) of a model with one, else from the length ogive
#   c    numbers caught by the commercial fleets in the year
#   cw   mean weight (kg) in the catch
#   f    F, -log(1 - c / n)
#   rec  numbers recruited in the year
# Matrices with years in rows and ages in columns
#
# mat_l50, mat_alpha: maturity ogive by length, 1 / (1 + exp(-alpha (l - l50))),
#   for a model without a mature stock (boot/data/maturity.csv)
# env: where data/model.R was sourced; by default the caller
util_model_atage <- function(r, mat_l50 = NULL, mat_alpha = NULL,
                             env = parent.frame()) {
  m <- util_model_def(env)
  mature <- m$stocks[["mat"]]$name  # NULL without a mature stock
  if (is.null(mature) && (is.null(mat_l50) || is.null(mat_alpha))) {
    stop("A model without a mature stock (stocks$mat) needs the maturity ",
         "ogive by length (boot/data/maturity.csv)")
  }
  comm <- names(m$fleets)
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
    # Biomass caught by the commercial fleets (not the surveys)
    cons_names <- grep(paste0("^detail_", st, "_.*__cons$"), names(r),
                       value = TRUE)
    fleet <- sub(paste0("^detail_", st, "_(.*)__cons$"), "\\1", cons_names)
    cons <- Reduce(`+`, r[cons_names[fleet %in% comm]])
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
  # Recruits: the renewal numbers of the first step, when recruitment happens
  # (util_model_actions()). The report repeats them in the later steps of the
  # year, so these are not summed
  renewal <- grep("^detail_.*__renewalnum$", names(r), value = TRUE)
  rec <- Reduce(`+`, lapply(r[renewal], function(x) {
    apply(x, "time", sum)
  }))[first]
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
# Fbar over the Fbar ages of the model definitions
util_model_summary <- function(r, mat_l50 = NULL, mat_alpha = NULL,
                               env = parent.frame()) {
  fbar_ages <- util_fbar_ages(env)
  a <- util_model_atage(r, mat_l50, mat_alpha, env)
  data.frame(
    row.names = NULL,
    year = as.integer(rownames(a$n)),
    rec = as.vector(a$rec),
    # Start of the year, so without the year's recruits
    ssb = rowSums((a$n * a$sw * a$mat)[, -1, drop = FALSE]) / 1e3,
    tsb = rowSums((a$n * a$sw)[, -1, drop = FALSE]) / 1e3,
    catch = rowSums(a$c * a$cw) / 1e3,
    fbar = rowMeans(a$f[, as.character(fbar_ages), drop = FALSE])
  )
}
