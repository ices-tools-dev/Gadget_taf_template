# Read the Gadget3 data, write TAF data tables

# Before: g3_data/*.csv, model.R (boot/data)
# After:  g3_data.rds, the model data as a list of data frames,
#         model.R, the model definitions, and
#         catch.csv, survey_index.csv (data)

# Each CSV in boot/data/g3_data is one data set, named after the file
# <source>_<type> (the names gadgetutils::g3_iterative_default_grouping()
# expects), where source is a fleet or survey of the model:
# - <fleet>_landings: year, step, weight (kg)
# - <fleet>_ldist, <fleet>_aldist: year, step, [age,] length, number
# - <fleet>_matp, <fleet>_sexdist: year, step, stock, [age,] length, number
# - <survey>_SI, <survey>_len<n>SI: year, step, [length,] number or weight;
#   one length group per file, or no length column for the whole stock
# Length groups are written as intervals, [10,14) or [50,Inf), and age groups
# as single ages or [2,4], which gadget3 reads directly. Within a length
# distribution, write every length group of the year and step, with zeros, so
# each group is present in the data. Columns other than these (area, stock,
# fleet) are passed on to gadget3 unchanged.

library(TAF)

source("utilities_model_G3.R")

mkdir("data")

files <- dir(taf.data.path("g3_data"), pattern = "\\.csv$", full.names = TRUE)
names(files) <- sub("\\.csv$", "", basename(files))
if (length(files) == 0) stop("no CSV files in boot/data/g3_data")

g3_data <- lapply(files, read.csv, stringsAsFactors = FALSE)

# gadget3 reads age groups either as numbers or as intervals: where a file has
# both, write single ages as intervals too (4 as [4,4])
g3_data <- lapply(g3_data, function(x) {
  if (is.character(x$age) && !all(grepl("^\\[", x$age))) {
    single <- !grepl("^\\[", x$age)
    x$age[single] <- paste0("[", x$age[single], ",", x$age[single], "]")
  }
  x
})

type <- g3_data_type(names(g3_data))
if (anyNA(type)) {
  stop("data sets not named <source>_<type>: ",
       paste(names(g3_data)[is.na(type)], collapse = ", "))
}
if (!any(type == "landings")) {
  stop("no <fleet>_landings data in boot/data/g3_data")
}

# The model definitions, for the model and output steps. The stocks, fleets
# and surveys are named by their gadget3 names. Landings must be of a
# (commercial) fleet of the model, catch distributions of a fleet or survey
cp(taf.data.path("model.R"), "data/model.R")
source("data/model.R")
for (x in list(stocks = stocks, fleets = fleets, surveys = surveys)) {
  g3_names <- vapply(x, function(st) st$name, character(1))
  if (!identical(names(x), unname(g3_names))) {
    stop("boot/data/model.R: name the stocks, fleets and surveys by their ",
         "gadget3 names: ", paste(g3_names, collapse = ", "))
  }
}
both <- intersect(names(fleets), names(surveys))
if (length(both) > 0) {
  stop("boot/data/model.R: ", paste(both, collapse = ", "),
       " both a fleet and a survey")
}
unknown <- setdiff(g3_data_source(names(g3_data)[type == "landings"]),
                   names(fleets))
if (length(unknown) > 0) {
  stop("landings of ", paste(unknown, collapse = ", "),
       ", not a fleet in boot/data/model.R")
}
unknown <- setdiff(g3_data_source(names(g3_data)[type == "catch"]),
                   c(names(fleets), names(surveys)))
if (length(unknown) > 0) {
  stop("no fleet or survey ", paste(unknown, collapse = ", "),
       " in boot/data/model.R")
}

# Tables for the report: landings in tonnes by year, and the survey indices
landings <- names(g3_data)[type == "landings"]
catch <- do.call(rbind, lapply(landings, function(n) {
  x <- aggregate(weight ~ year, g3_data[[n]], sum)
  data.frame(fleet = g3_data_source(n), year = x$year,
             landings = x$weight / 1e3)
}))
si <- names(g3_data)[type == "index"]
survey_index <- do.call(rbind, lapply(si, function(n) {
  x <- g3_data[[n]]
  data.frame(index = n, year = x$year, step = x$step,
             length = if (is.null(x$length)) "all" else
               gsub("^\\[|\\)$", "", sub(",", "-", x$length)),
             value = x[[intersect(c("number", "weight"),
                                                      names(x))[1]]])
}))

write.taf(catch, dir = "data")
write.taf(survey_index, dir = "data")
saveRDS(g3_data, "data/g3_data.rds")
