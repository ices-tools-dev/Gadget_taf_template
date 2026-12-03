# Gadget3 model definitions
#
# Copied to data/model.R by data.R, and sourced from there by the scripts that
# need the model definitions (util_model_build() reads them from the script that
# calls it).
#
# A fleet with a survey_step in fleet_settings is a survey fleet; every other
# fleet is commercial, with its landings in
# boot/data/g3_data/<fleet>_landings.csv. Catch distributions are fitted to the
# catch of the fleet they are named after (see data_G3.R).
#
# For immature and mature stocks, give each its own g3_stock() with the species
# as the first name part and a maturity name part, e.g.
# g3_stock(c(species = "fish", maturity = "imm"), ...) and maturity = "mat",
# and put both in stocks. SSB is then the mature stock. See the README.
#
# The lists of stocks and fleets are named by their gadget3 names.

taf.library(gadget3) # boot/SOFTWARE.bib

# Time ####################################################################

start_year <- 1995
step_lengths <- c(6, 6)
# Years with no catch at age (the stock is projected after the last data
# year): the intermediate year, the advice year and the year after
project_years <- 3

area <- c(area = 1L)

# Stocks ##################################################################

# A single-stock model
stocks <- list(
  fish = g3_stock(c(species = "fish"), seq(10, 100, 4)) |>  # length groups (cm)
    g3s_livesonareas(area) |>
    g3s_age(1L, 12L)
)

stocks <- list(fish = fish)

# Maximum number of length groups a fish can grow in a time step
mlgg <- 5

# Ages over which F is averaged (Fbar)
fbar_ages <- 4:8

# Fleets ##################################################################

comm <- g3_fleet("comm") |> g3s_livesonareas(area)  # commercial
surv <- g3_fleet("surv") |> g3s_livesonareas(area)  # survey

fleets <- list(comm = comm, surv = surv)

# Settings for each fleet. survey_step: the step a survey fleet is in (it
# takes a nominal 1 kg then)
fleet_settings <- list(
  comm = list(),
  surv = list(survey_step = 1L)
)

# Parameters ##############################################################

# Starting values, bounds and which parameters are estimated, from the
# model's parameter template
init_params <- function(template, stocks) {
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
    # Survey index slopes (log scale): 1 for a proportional index, NaN for a
    # slope fitted by regression
    g3_init_val("*.sibeta", 1, optimise = FALSE) |>
    g3_init_val("hr.#", 0, optimise = FALSE)
}
