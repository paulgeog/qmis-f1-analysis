# Did the 2017 aerodynamic rule change reshuffle constructor advantage?
# (feedback point F3: back the claim in the report with the fitted model)
#
# Run from the repository root after setup.sh:  Rscript R/02_constructor_2017.R
#
# Uses from the authors' repository (f1model/):
#   fit/basic.rds    main model; draws of theta_team_season, the
#                    constructor-season ("constructor form") effects,
#                    matrix [constructor, season], seasons 1-8 = 2014-2021
#                    (stan_models/basic_model.stan, lines 30-48)
#   dat/f1_dat.rds   to map constructor indices to names (factor levels, as in
#                    06_infer.R) and to see which constructor raced in which
#                    season (finished rows only, as in the main model)
#
# Yearly constructor advantage = theta_team + theta_team_season[, season]
# (as in 06_infer.R). theta_team is constant over seasons, so the change from
# one season to the next is the change in theta_team_season alone.
# For every pair of consecutive seasons and every posterior draw we compute the
# mean absolute change over the constructors that raced in both seasons.
# Renamed teams (e.g. force_india -> racing_point) are separate constructors in
# the data, so they do not contribute to the change across the renaming.
# If the 2017 rules reshuffled the field, the 2016 -> 2017 change should be
# larger than the other year-to-year changes.

base <- "f1model"
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

fit <- readRDS(file.path(base, "fit/basic.rds"))
draws <- fit$.__enclos_env__$private$draws_          # iterations x chains x variables
dat <- readRDS(file.path(base, "dat/f1_dat.rds"))
dat <- dat[dat$finished, ]

teams <- levels(dat$constructor)
years <- 2014:2021
present <- table(factor(dat$constructor, levels = teams),
                 factor(dat$year, levels = years)) > 0

# array of draws: [draw, constructor, season]
n_draw <- prod(dim(draws)[1:2])
ts <- array(NA_real_, c(n_draw, length(teams), length(years)))
for (k in seq_along(teams)) for (s in seq_along(years)) {
  ts[, k, s] <- as.vector(draws[, , sprintf("theta_team_season[%d,%d]", k, s)])
}

smry <- function(x) c(mean = mean(x), lower89 = unname(quantile(x, 0.055)),
                      upper89 = unname(quantile(x, 0.945)))

change <- t(sapply(2:length(years), function(s) {
  both <- present[, s - 1] & present[, s]
  d <- abs(ts[, both, s, drop = FALSE] - ts[, both, s - 1, drop = FALSE])
  c(constructors = sum(both), smry(apply(d, 1, mean)))
}))
rownames(change) <- paste0(years[-length(years)], "-", years[-1])

# probability that the 2016-2017 change is the largest of all transitions
per_draw <- sapply(2:length(years), function(s) {
  both <- present[, s - 1] & present[, s]
  apply(abs(ts[, both, s, drop = FALSE] - ts[, both, s - 1, drop = FALSE]), 1, mean)
})
colnames(per_draw) <- rownames(change)
p_largest <- mean(apply(per_draw, 1, which.max) == which(colnames(per_draw) == "2016-2017"))

cat("\nMean absolute change in constructor form between consecutive seasons\n")
print(round(change, 3))
cat(sprintf("\nPosterior probability that 2016-2017 is the largest change: %.2f\n", p_largest))
write.csv(round(change, 4), "results/constructor_form_change.csv")

# yearly constructor advantage (theta_team + theta_team_season), mean per season
adv <- sapply(seq_along(years), function(s) {
  sapply(seq_along(teams), function(k)
    mean(as.vector(draws[, , sprintf("theta_team[%d]", k)]) + ts[, k, s]))
})
dimnames(adv) <- list(teams, years)
adv[!present] <- NA
write.csv(round(adv, 3), "results/constructor_advantage_by_season.csv")

# figure
png("figures/constructor_form_change.png", width = 1400, height = 1000, res = 200)
op <- par(mar = c(4.5, 4.5, 1, 1), family = "serif")
x <- seq_len(nrow(change))
hl <- which(rownames(change) == "2016-2017")
plot(x, change[, "mean"], ylim = c(0, max(change[, "upper89"])), type = "n",
     xaxt = "n", xlab = "Consecutive seasons",
     ylab = "Mean absolute change in constructor form (log odds)")
rect(hl - 0.4, -1, hl + 0.4, 10, col = "grey90", border = NA)
arrows(x, change[, "lower89"], x, change[, "upper89"], angle = 90, code = 3,
       length = 0.03)
points(x, change[, "mean"], pch = 19)
axis(1, at = x, labels = rownames(change), cex.axis = 0.75)
box()
par(op)
invisible(dev.off())
