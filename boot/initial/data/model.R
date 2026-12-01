# Gadget3 model definitions
#
# Copied to data/model.R by data.R, and sourced from there by the scripts that
# need the model definitions (util_model_build() reads them from the script that
# calls it).
#
# A fleet with a step in g3_settings$survey_steps (utilities_model_G3.R) is a
# survey fleet; every other fleet is commercial, with its landings in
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

fish <- g3_stock(c(species = "fish"), seq(10, 100, 4)) |>  # length groups (cm)
  g3s_livesonareas(area) |>
  g3s_age(1L, 12L)

# Maximum number of length groups a fish can grow in a time step
mlgg <- 5

stocks <- list(fish = fish)

# Fleets ##################################################################

comm <- g3_fleet("comm") |> g3s_livesonareas(area)  # commercial
surv <- g3_fleet("surv") |> g3s_livesonareas(area)  # survey

fleets <- list(comm = comm, surv = surv)
