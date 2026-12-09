# Worked examples used in the presentation: Alonso, Vandoorne (both McLaren)
# and Verstappen (Red Bull) in 2017 and 2018, plus a check against the
# 2021 driver skills in Figure 4 of the paper.
#
# Run from the repository root after setup.sh:  Rscript R/04_presentation_examples.R
#
# Uses from the authors' repository (f1model/):
#   fit/basic.rds    main model; draws of theta_driver, theta_driver_season,
#                    theta_team, theta_team_season (stan_models/basic_model.stan)
#   dat/f1_dat.rds   factor levels map parameter indices to driver and
#                    constructor names (as in 06_infer.R)
#
# For a driver d in constructor t in season s (as in 06_infer.R and the
# model's likelihood, basic_model.stan lines 73 and 94):
#   driver part      = theta_driver[d] + theta_driver_season[d, s]
#   constructor part = theta_team[t]   + theta_team_season[t, s]
#   total theta      = driver part + constructor part
# In a rank-ordered logit, the probability that A finishes ahead of B in a
# race in which both finish (and only these two are compared) is
#   exp(theta_A) / (exp(theta_A) + exp(theta_B)) = plogis(theta_A - theta_B).
# Everything is computed per posterior draw and then summarised (posterior
# mean and 89% interval).

base <- "f1model"
dir.create("results", showWarnings = FALSE)

fit <- readRDS(file.path(base, "fit/basic.rds"))
draws <- fit$.__enclos_env__$private$draws_
dat <- readRDS(file.path(base, "dat/f1_dat.rds"))
drivers <- levels(dat$driver)
teams <- levels(dat$constructor)

par_draws <- function(name) as.vector(draws[, , name])
season <- function(year) year - 2013

driver_part <- function(driver, year) {
  k <- match(driver, drivers)
  list(skill = par_draws(sprintf("theta_driver[%d]", k)),
       form  = par_draws(sprintf("theta_driver_season[%d,%d]", k, season(year))))
}
team_part <- function(team, year) {
  k <- match(team, teams)
  list(adv  = par_draws(sprintf("theta_team[%d]", k)),
       form = par_draws(sprintf("theta_team_season[%d,%d]", k, season(year))))
}
competitor <- function(driver, team, year) {
  dp <- driver_part(driver, year); tp <- team_part(team, year)
  list(constructor = tp$adv, constructor_form = tp$form,
       driver = dp$skill, driver_form = dp$form,
       driver_total = dp$skill + dp$form,
       constructor_total = tp$adv + tp$form,
       theta = dp$skill + dp$form + tp$adv + tp$form)
}

smry <- function(x) c(mean = mean(x), lower89 = unname(quantile(x, 0.055)),
                      upper89 = unname(quantile(x, 0.945)))

entrants <- list(
  Verstappen = c("max_verstappen", "red_bull"),
  Alonso     = c("alonso", "mclaren"),
  Vandoorne  = c("vandoorne", "mclaren")
)

for (year in c(2017, 2018)) {
  comp <- lapply(entrants, function(e) competitor(e[1], e[2], year))

  parts <- t(sapply(comp, function(x) sapply(x, mean)))
  cat(sprintf("\n%d: posterior means of each part\n", year))
  print(round(parts, 2))
  write.csv(round(parts, 3), sprintf("results/presentation_parts_%d.csv", year))

  pairs <- list(c("Alonso", "Vandoorne"), c("Verstappen", "Alonso"))
  out <- t(sapply(pairs, function(p) {
    gap <- comp[[p[1]]]$theta - comp[[p[2]]]$theta
    c(gap = smry(gap),
      p_ahead = smry(plogis(gap)),
      p_gap_positive = mean(gap > 0))
  }))
  rownames(out) <- sapply(pairs, paste, collapse = " vs ")
  cat(sprintf("\n%d: gap in theta, probability of finishing ahead, P(gap > 0)\n", year))
  print(round(out, 3))
  write.csv(round(out, 4), sprintf("results/presentation_pairs_%d.csv", year))
}

# check: 2021 driver skill (skill + form) of Verstappen and Hamilton, Figure 4
chk <- t(sapply(c("max_verstappen", "hamilton"), function(d) {
  dp <- driver_part(d, 2021); smry(dp$skill + dp$form)
}))
cat("\n2021 driver skill (skill + form), compare with Figure 4 of the paper\n")
print(round(chk, 2))
