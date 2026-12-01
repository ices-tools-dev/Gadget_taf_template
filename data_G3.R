# Read the Gadget3 data, write TAF data tables

# Before: g3_data/*.csv, model.R (boot/data)
# After:  g3_data.rds, the model data as a list of data frames,
#         model.R, the stocks and fleets of the model, and
#         catch.csv, survey_index.csv (data)

# Each CSV in boot/data/g3_data is one data set, named after the file:
# - landings_<fleet>: year, step, weight (kg)
# - ldist_<fleet>, aldist_<fleet>: year, step, [age,] length, number
# - si_<name>: year, step, [length,] number or weight; one length group per
#   file, or no length column for the whole stock
# Length groups are written as intervals, [10,14) or [50,Inf), and age groups
# as single ages or [2,4], which gadget3 reads directly. Within a length
# distribution, write every length group of the year and step, with zeros, so
# each group is present in the data. Columns other than these (area, stock,
# fleet) are passed on to gadget3 unchanged.

library(TAF)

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

if (!any(grepl("^landings_", names(g3_data)))) {
  stop("no landings_<fleet> data in boot/data/g3_data")
}

# The stocks and fleets of the model, for the model and output steps. Every
# fleet named in the data must be a fleet of the model
cp(taf.data.path("model.R"), "data/model.R")
source("data/model.R")
fleet_data <- names(g3_data)[grepl("^(landings|a?ldist|sdist)_", names(g3_data))]
unknown <- setdiff(sub("^[^_]*_", "", fleet_data),
                   vapply(fleets, function(f) f$name, character(1)))
if (length(unknown) > 0) {
  stop("no fleet ", paste(unknown, collapse = ", "), " in boot/data/model.R")
}

# Tables for the report: landings in tonnes by year, and the survey indices
landings <- names(g3_data)[grepl("^landings_", names(g3_data))]
catch <- do.call(rbind, lapply(landings, function(n) {
  x <- aggregate(weight ~ year, g3_data[[n]], sum)
  data.frame(fleet = sub("^landings_", "", n), year = x$year,
             landings = x$weight / 1e3)
}))
si <- names(g3_data)[grepl("^si_", names(g3_data))]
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
