# Gadget3 stocks and fleets
#
# Copied to data/model.R by data.R, and sourced from there by the scripts that
# need the stock and fleet objects. Defines:
#
#   stocks  list of g3_stock(): the stocks of the model
#   fleets  list of g3_fleet(): the fleets that catch them
#
# A fleet with a step in g3_settings$survey_steps (utilities_model_G3.R) is a
# survey fleet; every other fleet is commercial, with its landings in
# boot/data/g3_data/landings_<fleet>.csv. ldist_<fleet>, aldist_<fleet> and
# sdist_<fleet> data are fitted to the catch of the fleet named.
#
# For immature and mature stocks, give each its own g3_stock() with the species
# as the first name part, e.g. g3_stock(c(species = "fish", "imm"), ...), and
# put both in stocks. See the README.

library(gadget3)

area <- c(area = 1L)

# Stocks ##################################################################

fish <- g3_stock(c(species = "fish"), seq(10, 100, 4)) |>  # length groups (cm)
  g3s_livesonareas(area) |>
  g3s_age(1L, 12L)

stocks <- list(fish)

# Fleets ##################################################################

comm <- g3_fleet("comm") |> g3s_livesonareas(area)  # commercial
surv <- g3_fleet("surv") |> g3s_livesonareas(area)  # survey

fleets <- list(comm, surv)
