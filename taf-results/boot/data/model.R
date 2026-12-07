# Gadget3 model definitions
#
# Copied to data/model.R by data.R, and sourced from there by the scripts that
# need the model definitions (util_model_build() reads them from the script that
# calls it).
#
# Catch distributions are fitted to the catch of the fleet or survey they are
# named after (see data_G3.R).
#
# The lists of fleets and surveys are named by their gadget3 names.

taf.library(gadget3) # boot/SOFTWARE.bib

# Time ####################################################################

start_year <- 1995
# Last data year, or NULL for the last year with landings. E.g. the year
# before the current year:
#   end_year <- as.integer(format(Sys.Date(), "%Y")) - 1L
end_year <- NULL
step_lengths <- c(6, 6)
# Years with no catch at age (the stock is projected after the last data
# year): the intermediate year, the advice year and the year after
project_years <- 3

area <- c(area = 1L)

# Stocks ##################################################################

# Choose one of the two structures below (the example uses immature and mature
# stocks), and delete the other. The species is the first name part of each
# stock.

# A 2 stock model, with immature/mature stocks.
# Immatures mature into matures, and SSB is the entire mature stock.
stocks <- list(
  imm = g3_stock(c(species = "fish", maturity = "imm"),
                 seq(10, 100, 4)) |>  # length groups (cm)
    g3s_livesonareas(area) |>
    g3s_age(1L, 10L),
  mat = g3_stock(c(species = "fish", maturity = "mat"),
                 seq(10, 100, 4)) |>
    g3s_livesonareas(area) |>
    g3s_age(3L, 12L)
)

# A single stock of the species. SSB then uses a maturity ogive by length,
# from boot/initial/data/maturity.csv (see the README)
# stocks <- list(
#   fish = g3_stock(c(species = "fish"), seq(10, 100, 4)) |>
#     g3s_livesonareas(area) |>
#     g3s_age(1L, 12L)
# )

# Settings for the stocks. An unnamed entry applies to every stock; an entry
# named after a stock (its name in stocks) adds to it or overrides it:
# - mlgg: maximum number of length groups a fish can grow in a time step
# - fbar_ages: ages over which F is averaged (Fbar). Fbar is of the whole
#   model, so give it once, or the same for every stock
# - M: natural mortality, a gadget3 formula
#   By default by age, shared by the stocks:
#     g3_parameterized("M", by_stock = stocks, by_age = TRUE)
#
#   For a separate M by age for the mature stock:
#     mat = list(M = g3_parameterized("M", by_stock = TRUE, by_age = TRUE))
#   The FLStock output (output_FLStock_G3.R) has one M by age, so only works
#   with M shared by the stocks: the default, or a single value with
#     g3_parameterized("M", by_stock = stocks)
stock_settings <- list(
  list(mlgg = 5, fbar_ages = 4:8)
)

# Fleets and surveys ######################################################

# Commercial fleets, each with its landings in
# boot/data/g3_data/<fleet>_landings.csv
fleets <- list(
  bmt = g3_fleet("bmt") |> g3s_livesonareas(area),  # bottom trawl
  lln = g3_fleet("lln") |> g3s_livesonareas(area)   # longline
)

# Surveys. A survey takes a nominal 1 kg in the years and steps of its catch
# distributions (<survey>_ldist etc.), so its catch can be compared with them;
# a survey with only indices catches nothing
surveys <- list(
  surv = g3_fleet("surv") |> g3s_livesonareas(area)
)

# Settings for each fleet and survey:
# - suitability: the selection, a gadget3 suitability formula
#   By default:
#     g3_suitability_exponentiall50(by_stock = stocks)
#
#   To share another fleet's parameters, give that fleet as by_predator:
#     g3_suitability_exponentiall50(by_stock = stocks,
#                                   by_predator = list(fleets$bmt))
#   To use a dome suitability:
#     g3_suitability_andersenfleet(
#       by_stock = stocks,
#       p5 = max(unlist(lapply(stocks, g3_stock_def, "maxmidlen"))))
fleet_settings <- list(
  bmt = list(),
  lln = list()
)
survey_settings <- list(
  surv = list()
)

# Likelihood ##############################################################

# Settings for each catch distribution and survey index, by data set name
# (boot/data/g3_data/<name>.csv):
# - function_f: how the model is compared with the data, a gadget3 likelihood
#   function
#   By default, for catch distributions:
#     g3l_distribution_sumofsquares()
#   and for survey indices, with a <name>.sibeta parameter for the slope:
#     g3l_distribution_surveyindices_log(alpha = NULL, beta = ...)
#
#   To compare an age-length key's ages within each length group:
#     g3l_distribution_sumofsquares(over = c("area", "length"))
# - iter_group: the group the data set is weighted in by the iterative
#   reweighting, and left out with in leave-one-out. By default its source
#   (gadgetutils::g3_iterative_default_grouping()), e.g. surv for surv_matp
#
#   To weight the survey's maturity data on its own:
#     surv_matp = list(iter_group = "surv_matp")
likelihood_settings <- list(
  surv_aldist = list()
)

# Parameters ##############################################################

# Starting values, bounds and which parameters are estimated, from the
# model's parameter template
init_params <- function(template, stocks) {
  midlen <- unlist(lapply(stocks, g3_stock_def, "midlen"))
  p <- template |>
    g3_init_val("*.rec.scalar", 1e3, optimise = FALSE) |>
    g3_init_val("*.rec.#", 5, lower = 0.01, upper = 50) |>
    g3_init_val("*.rec.proj.#", 1, optimise = FALSE) |>
    g3_init_val("*.init.scalar", 5e3, lower = 10, upper = 1e5) |>
    g3_init_val("*.init.#", 1, optimise = FALSE) |>
    g3_init_val("init.F", 0.3, lower = 0.01, upper = 1.5) |>
    g3_init_val("recage", util_min_age(stocks), optimise = FALSE) |>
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
  # Maturation, in a model with immature and mature stocks
  if (!is.null(stocks[["mat"]])) {
    p <- p |>
      # By length (after the fleets' *.*.alpha, which also matches)
      g3_init_val("*.mat.alpha", 0.2, lower = 0.01, upper = 1) |>
      g3_init_val("*.mat.l50", stats::median(midlen), lower = min(midlen),
                  upper = max(midlen)) |>
      # Proportion mature at age in the initial numbers
      g3_init_val("*.mat_initial_alpha", 1, lower = 0.1, upper = 5) |>
      g3_init_val("*.mat_initial_a50", mean(c(util_min_age(stocks),
                                              util_max_age(stocks))),
                  lower = util_min_age(stocks), upper = util_max_age(stocks))
  }
  p
}
