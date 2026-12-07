# Fit the Gadget3 model, write model results

# Before: data/g3_data.rds, data/model.R, config.R,
#         boot/data/g3_config/params.csv (optional)
# After: model/assessment/params.rds, fit.rds, retro_fit.rds,
#        iterative/ (the reweighting runs); leaveout.rds and jitter.rds if run

library(TAF)
taf.library(gadget3) # boot/SOFTWARE.bib
taf.library(gadgetutils) # boot/SOFTWARE.bib
library(dplyr) # gadgetutils::g3_fit() calls dplyr functions without the prefix

source("config.R")
source("utilities_model_G3.R")
source("data/model.R") # model definitions

mkdir("model/assessment")

# Cores for the parallel runs (mclapply, so 1 on Windows)
cores <- if (.Platform$OS.type == "windows") 1 else
  min(8, parallel::detectCores())

# ====================================================================
# Load data and build the model
# ====================================================================

data <- readRDS("data/g3_data.rds")
end_year <- util_end_year(data)

# Optional starting values (switch, value), e.g. last year's estimates as
# written to output/assessment/partab.csv. Without them the starting values
# come from init_params() in the model definitions
params_path <- taf.data.path("g3_config", "params.csv")
start <- if (file.exists(params_path)) read.taf(params_path) else NULL

model <- util_model_build(data, end_year, params = start)
control <- list(maxit = maxit, reltol = reltol)

# ====================================================================
# Fit: iterative reweighting of the likelihood components (Taylor et
# al. 2007), or a single optimisation with the weights in params
# ====================================================================

# The components are weighted in groups, one for each source (fleet or
# survey) of the data (g3_iterative_default_grouping()), unless
# likelihood_settings gives a data set another iter_group. Leave-one-out
# leaves out the same groups
grouping <- g3_iterative_default_grouping(model$tmb_param)
for (name in names(likelihood_settings)) {
  group <- likelihood_settings[[name]]$iter_group
  # NB: The default leaves out components with a weight of 0
  if (is.null(group) || !name %in% unlist(grouping)) next
  grouping <- lapply(grouping, setdiff, name)
  grouping[[group]] <- c(grouping[[group]], name)
}
grouping <- Filter(length, grouping)

if (run_iterative) {
  params <- g3_iterative(
    "model/assessment", wgts = "iterative",
    model = model$tmb_model, params.in = model$tmb_param,
    grouping = grouping,
    cv_floor = cv_floor,
    control = control, use_parscale = TRUE, mc.cores = cores
  )
} else {
  params <- g3_optim(model$tmb_model, model$tmb_param, control = control)
}

# Convergence: the largest absolute gradient of the objective at the
# estimates (on the scale of the estimated parameters)
obj <- g3_tmb_adfun(model$tmb_model, params)
max_gradient <- max(abs(obj$gr(g3_tmb_par(params))))
max_gradient

fit <- g3_fit(model$r_model, params)

saveRDS(params, "model/assessment/params.rds")
saveRDS(fit, "model/assessment/fit.rds")

# ====================================================================
# Diagnostics
# ====================================================================

# Analytical retrospective: refit with the last 1-5 years of data removed,
# likelihood weights fixed
retro_params <- g3_retro(
  "model/assessment", outdir = "retro", model = model$tmb_model,
  params = params, nyears = 5, control = control, mc.cores = cores
)
retro_fit <- lapply(retro_params, function(p) g3_fit(model$r_model, p))
saveRDS(retro_fit, "model/assessment/retro_fit.rds")

# Leave-one-out: refit with each likelihood group left out (run_leaveout in
# config.R)
if (run_leaveout) {
  leaveout_params <- g3_leaveout(
    "model/assessment", outdir = "leaveout", model = model$tmb_model,
    params = params, grouping = grouping,
    control = control, mc.cores = cores
  )
  leaveout <- lapply(leaveout_params, function(p) g3_fit(model$r_model, p))
  saveRDS(leaveout, "model/assessment/leaveout.rds")
}

# Jitter: refit from jittered starting values to check convergence
# (run_jitter in config.R)
if (run_jitter) {
  jitter <- g3_jitter(
    "model/assessment", outdir = "jitter", model = model$tmb_model,
    params = params, njits = 10, control = control, mc.cores = cores
  )
  saveRDS(jitter, "model/assessment/jitter.rds")
}
