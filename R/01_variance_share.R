# Constructor vs driver variance share, main model + four non-finisher treatments
# (feedback point F2, Table A2).
#
# Run from the repository root after setup.sh:  Rscript R/01_variance_share.R
#
# Uses only the authors' saved model fits (paths inside f1model/):
#   fit/basic.rds                              main model of the paper
#   sensitivity_analysis/fit/fit_all.rds       (1) all non-finishers ranked
#   sensitivity_analysis/fit/fit_excl_car.rds  (2) car-related non-finishers removed
#   sensitivity_analysis/fit/fit_excl_driver.rds (3) driver-related non-finishers removed
#   sensitivity_analysis/fit/fit_finished.rds  (4) only finishers (= main model data)
# and the formula from 06_infer.R, lines 205-232 (section
# "Driver versus constructor contributions"):
#   share_constructor = (tau_team^2 + tau_team_season^2) / (all four tau^2)
# computed per posterior draw. The four-way split is given in two versions:
# (a) the mean over draws of each component's share, and (b) from the
# posterior means, tau_mean^2 / sum of all four tau_mean^2; the squared
# posterior means are the variances reported in the paper (p. 281).
# Note: 06_infer.R squares undefined objects
# (rank_sd_*), so it does not run as written; here the tau draws are used
# directly. Their summary uses the 4.5%/95.5% quantiles (91% interval); here we
# use 5.5%/94.5% to match the paper's 89% intervals.
#
# The fits are cmdstanr objects; base R can read the stored draws without
# cmdstanr installed. With cmdstanr installed, fit$draws("tau_team") gives the
# same numbers.

base <- "f1model"

fits <- c(
  "Main model (paper)"                    = "fit/basic.rds",
  "(1) Complete data"                     = "sensitivity_analysis/fit/fit_all.rds",
  "(2) Car-related non-finishers removed" = "sensitivity_analysis/fit/fit_excl_car.rds",
  "(3) Driver-related non-finishers removed" = "sensitivity_analysis/fit/fit_excl_driver.rds",
  "(4) Only finishers retained"           = "sensitivity_analysis/fit/fit_finished.rds"
)

get_tau <- function(path) {
  fit <- readRDS(file.path(base, path))
  d <- fit$.__enclos_env__$private$draws_   # iterations x chains x variables
  taus <- c("tau_team", "tau_team_season", "tau_driver", "tau_driver_season")
  sapply(taus, function(v) as.vector(d[, , v]))   # one row per draw (8 x 1250)
}

smry <- function(x) c(mean = mean(x), median = median(x),
                      lower89 = unname(quantile(x, 0.055)),
                      upper89 = unname(quantile(x, 0.945)))

share_rows <- list()
split_rows <- list()
split_means_rows <- list()
split_ci_rows <- list()
tau_rows   <- list()

for (m in names(fits)) {
  t2  <- get_tau(fits[[m]])^2
  tot <- rowSums(t2)
  share_rows[[m]] <- smry((t2[, "tau_team"] + t2[, "tau_team_season"]) / tot)
  split_rows[[m]] <- colMeans(t2 / tot)     # mean four-way split per draw
  split_ci_rows[[m]] <- as.vector(apply(t2 / tot, 2, smry))  # with 89% intervals
  v <- colMeans(sqrt(t2))^2                 # squared posterior means of tau
  split_means_rows[[m]] <- v / sum(v)       # split from posterior means
  tau_rows[[m]]   <- colMeans(sqrt(t2))     # posterior mean of each tau
}

share <- do.call(rbind, share_rows)
split <- do.call(rbind, split_rows)
colnames(split) <- c("constructor", "constructor_form", "driver", "driver_form")
split_means <- do.call(rbind, split_means_rows)
colnames(split_means) <- colnames(split)
split_ci <- do.call(rbind, split_ci_rows)
colnames(split_ci) <- as.vector(outer(names(smry(1)), colnames(split),
                                      function(s, c) paste(c, s, sep = "_")))
taus  <- do.call(rbind, tau_rows)

cat("\nConstructor share of the random-effect variance (89% interval)\n")
print(round(100 * share, 1))
cat("\nFour-way split of the variance, % (posterior mean of each share)\n")
print(round(100 * split, 1))
cat("\nFour-way split from the posterior means, % (tau_mean^2 / sum)\n")
print(round(100 * split_means, 1))
cat("\nPosterior mean of the four standard deviations (tau)\n")
print(round(taus, 3))

dir.create("results", showWarnings = FALSE)
write.csv(round(100 * share, 1), "results/table_A2_constructor_share.csv")
write.csv(round(100 * split, 2), "results/variance_split.csv")
write.csv(round(100 * split_ci, 1), "results/variance_split_ci.csv")
write.csv(round(100 * split_means, 2), "results/variance_split_posterior_means.csv")
write.csv(round(taus, 4),        "results/tau_means.csv")
