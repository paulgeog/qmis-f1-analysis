# Descriptive statistics of the data used in the paper (Data section, Table A1)
# and the number of drivers who raced for more than one constructor.
#
# Run from the repository root after setup.sh:  Rscript R/03_descriptives.R
#
# Uses from the authors' repository (f1model/):
#   dat/f1_dat.rds   the authors' processed data (output of their
#                    01_prep_data.R): one row per driver and race, 2014-2021,
#                    with weather_type, circuit_type and the "finished"
#                    indicator used to remove non-finishers
#
# Definitions
#   races           distinct (year, round)
#   wet races       races with weather_type == "wet"
#   street circuits races with circuit_type == "street"
#   drivers         distinct drivers with at least one entry in the season
#   constructors    distinct constructors in the season
#   competitors     distinct driver-constructor combinations in the season
#                   (the unit of analysis of the model)
#   rows            driver-race entries before / after removing non-finishers
# All counts use the full data (including non-finishers) except "rows after".

base <- "f1model"
dir.create("results", showWarnings = FALSE)

d <- readRDS(file.path(base, "dat/f1_dat.rds"))
d <- as.data.frame(d)
d$race <- paste(d$year, d$round)
d$competitor <- paste(d$driver, d$constructor)

describe <- function(x) {
  races <- unique(x[, c("race", "weather_type", "circuit_type")])
  c(races           = nrow(races),
    wet_races       = sum(races$weather_type == "wet"),
    street_circuits = sum(races$circuit_type == "street"),
    drivers         = length(unique(x$driver)),
    constructors    = length(unique(x$constructor)),
    competitors     = length(unique(paste(x$year, x$competitor))),
    rows            = nrow(x),
    rows_finished   = sum(x$finished),
    removed_pct     = round(100 * (1 - mean(x$finished)), 1))
}

tab <- rbind(t(sapply(split(d, d$year), describe)), Total = describe(d))
cat("\nDescriptive statistics by season\n")
print(tab)
write.csv(tab, "results/descriptives_by_season.csv")

# drivers who raced for more than one constructor, 2014-2021
n_constr <- tapply(as.character(d$constructor), as.character(d$driver),
                   function(x) length(unique(x)))
movers <- sort(names(n_constr)[n_constr > 1])
cat(sprintf("\nDrivers: %d, of which %d raced for more than one constructor\n",
            length(n_constr), length(movers)))
write.csv(data.frame(driver = names(n_constr), constructors = as.vector(n_constr)),
          "results/constructors_per_driver.csv", row.names = FALSE)
