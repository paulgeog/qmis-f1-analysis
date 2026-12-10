# How precisely is driver skill estimated for poorly connected drivers?
# (non-random assignment, Section 6.3, Figure A2)
#
# Run from the repository root after setup.sh:  Rscript R/05_movers_stayers.R
#
# Uses from the authors' repository (f1model/):
#   fit/basic.rds    main model; draws of theta_driver (long-term driver skill)
#   dat/f1_dat.rds   factor levels map parameter indices to drivers (as in
#                    06_infer.R); constructors, teammates and finished races
#
# Per driver:
#   width     width of the 89% posterior (credible) interval of theta_driver
#   races     finished races (the rows the model was fitted to)
#   mover     raced for more than one constructor in 2014-2021 (all rows, as
#             in R/03_descriptives.R: 24 of 51 drivers); renamed teams count as
#             separate constructors, as in the authors' data
#   teammates distinct teammates in races both finished
# Drivers without any finished race (Lotterer, di Resta) contribute no data to
# the fit; their interval only reflects the prior, so they are excluded.
#
# Results (regressions of log(width), so coefficients are relative changes):
#   (1) movers vs stayers at the same number of races:  log(width) ~ mover + log(races)
#   (2) per additional teammate at the same number of races:
#                                                     log(width) ~ teammates + log(races)
#   (3) as (1), only drivers with 15 to 70 finished races (where both groups
#       are present)
#   (4) each driver's width relative to what his number of races predicts:
#       residual of log(width) ~ log(races)
# The regression intervals are frequentist 95% confidence intervals.

base <- "f1model"
dir.create("results", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)

fit <- readRDS(file.path(base, "fit/basic.rds"))
draws <- fit$.__enclos_env__$private$draws_
dat <- as.data.frame(readRDS(file.path(base, "dat/f1_dat.rds")))
drivers <- levels(dat$driver)
fin <- dat[dat$finished, ]
fin$race <- paste(fin$year, fin$round)

n_constr <- tapply(as.character(dat$constructor), dat$driver, function(x) length(unique(x)))
races <- tapply(dat$finished, dat$driver, sum)
teammates <- sapply(drivers, function(dd) {
  own <- fin[fin$driver == dd, c("race", "constructor")]
  if (!nrow(own)) return(0L)
  same <- merge(own, fin[, c("race", "constructor", "driver")])
  length(setdiff(unique(as.character(same$driver)), dd))
})

D <- do.call(rbind, lapply(seq_along(drivers), function(k) {
  x <- as.vector(draws[, , sprintf("theta_driver[%d]", k)])
  q <- quantile(x, c(0.055, 0.945))
  data.frame(driver = drivers[k], constructors = as.integer(n_constr[drivers[k]]),
             races = as.integer(races[drivers[k]]),
             teammates = as.integer(teammates[drivers[k]]),
             mean = mean(x), lower89 = q[[1]], upper89 = q[[2]], width = q[[2]] - q[[1]])
}))
D$mover <- D$constructors > 1
excluded <- D$driver[D$races == 0]
D <- D[D$races > 0, ]
D$lw <- log(D$width); D$lr <- log(D$races)
cat(sprintf("Drivers: %d (%d movers, %d stayers); excluded without finished race: %s\n",
            nrow(D), sum(D$mover), sum(!D$mover), paste(excluded, collapse = ", ")))

narrower <- function(model, term) {    # % narrower for +1 unit of term, with 95% CI
  b <- unname(coef(model)[term]); ci <- confint(model, level = 0.95)[term, ]
  c(estimate = 100 * (1 - exp(b)), lower95 = 100 * (1 - exp(ci[[2]])),
    upper95 = 100 * (1 - exp(ci[[1]])))
}

m1 <- lm(lw ~ mover + lr, D)
m2 <- lm(lw ~ teammates + lr, D)
S <- D[D$races >= 15 & D$races <= 70, ]
m3 <- lm(lw ~ mover + lr, S)
m0 <- lm(lw ~ lr, D)
D$relative <- 100 * (exp(residuals(m0)) - 1)

res <- rbind(
  "(1) Movers vs stayers, same number of races" = narrower(m1, "moverTRUE"),
  "(2) Per additional teammate, same number of races" = narrower(m2, "teammates"),
  "(3) Movers vs stayers, 15-70 races only" = narrower(m3, "moverTRUE"))
res <- data.frame(round(res, 1),
                  n = c(nrow(D), nrow(D), nrow(S)),
                  note = c("", "", sprintf("%d movers, %d stayers", sum(S$mover), sum(!S$mover))))
cat("\nInterval width of long-term driver skill: % narrower, with 95% confidence interval\n")
print(res)

top <- D[order(-D$relative), c("driver", "mover", "races", "teammates", "relative")]
cat("\n(4) Width relative to expected for the number of races (%), largest deviations\n")
print(head(transform(top, relative = round(relative, 1)), 5), row.names = FALSE)

write.csv(res, "results/movers_stayers_results.csv")
write.csv(transform(D[, c("driver", "mover", "constructors", "teammates", "races",
                          "mean", "lower89", "upper89", "width", "relative")],
                    mean = round(mean, 3), lower89 = round(lower89, 3),
                    upper89 = round(upper89, 3), width = round(width, 3),
                    relative = round(relative, 1)),
          "results/movers_stayers_by_driver.csv", row.names = FALSE)

# ---------------- Figure A2: 2 x 2 ----------------
pch_m <- function(m) ifelse(m, 19, 1)
xl <- "Finished races (log scale)"; yl <- "Width of 89% interval"
fitted_band <- function(model, mover, from, to, lty) {
  gx <- exp(seq(log(from), log(to), length.out = 100))
  p <- predict(model, data.frame(lr = log(gx), mover = mover), interval = "confidence")
  polygon(c(gx, rev(gx)), exp(c(p[, 2], rev(p[, 3]))), col = "#00000020", border = NA)
  lines(gx, exp(p[, 1]), lty = lty, lwd = 2)
}
leg <- function(pos) legend(pos, c("Moved", "Single constructor"),
                            pch = c(19, 1), lty = c(1, 2), bty = "n")
ham <- D[D$driver == "hamilton", ]

# drawn at print size: 16 cm wide (A4 text width), 9 pt text
png("figures/movers_stayers.png", width = 16, height = 15, units = "cm", res = 300, pointsize = 9)
par(mfrow = c(2, 2), family = "serif", mar = c(3.6, 3.8, 2, 0.6), mgp = c(2.3, 0.7, 0), cex = 1)

# (a) movers vs stayers, same number of races
plot(D$races, D$width, log = "x", pch = pch_m(D$mover), xlab = xl, ylab = yl)
fitted_band(m1, TRUE, min(D$races[D$mover]), max(D$races[D$mover]), 1)
fitted_band(m1, FALSE, min(D$races[!D$mover]), max(D$races[!D$mover]), 2)
text(ham$races, ham$width, "Hamilton", pos = 2); leg("bottomleft")
title("(a) Movers and stayers", adj = 0, font.main = 1)

# (b) number of teammates, race-adjusted
adj_tm <- 100 * (exp(residuals(lm(lw ~ lr, D))) - 1)
set.seed(1); xj <- D$teammates + runif(nrow(D), -0.12, 0.12)
plot(xj, adj_tm, pch = pch_m(D$mover), xlab = "Distinct teammates",
     ylab = "Width vs expected (%)")
abline(h = 0, lty = 3, col = "grey50")
tt <- seq(0, 6, 0.1)
nd <- data.frame(teammates = tt, lr = mean(D$lr))
p <- predict(m2, nd, interval = "confidence")
ref <- predict(m0, data.frame(lr = mean(D$lr)))
polygon(c(tt, rev(tt)), 100 * (exp(c(p[, 2], rev(p[, 3])) - ref) - 1), col = "#00000020", border = NA)
lines(tt, 100 * (exp(p[, 1] - ref) - 1), lwd = 2)
i <- D$driver == "hamilton"; text(xj[i], adj_tm[i], "Hamilton", pos = 4)
title("(b) Number of teammates", adj = 0, font.main = 1)

# (c) comparable numbers of races only
inr <- D$races >= 15 & D$races <= 70
plot(D$races, D$width, log = "x", type = "n", xlab = xl, ylab = yl)
rect(15, 0, 70, 3, col = "#00000010", border = NA)
points(D$races, D$width, pch = pch_m(D$mover), col = ifelse(inr, "black", "grey70"))
fitted_band(m3, TRUE, max(15, min(S$races[S$mover])), min(70, max(S$races[S$mover])), 1)
fitted_band(m3, FALSE, max(15, min(S$races[!S$mover])), min(70, max(S$races[!S$mover])), 2)
title("(c) 15 to 70 finished races", adj = 0, font.main = 1)

# (d) width relative to expected, all drivers sorted
o <- order(D$relative)
y <- seq_along(o)
plot(D$relative[o], y, pch = pch_m(D$mover[o]), yaxt = "n", ylab = "Drivers, sorted",
     xlab = "Width vs expected (%)")
abline(v = 0, lty = 3, col = "grey50")
j <- which(D$driver[o] == "hamilton"); text(D$relative[o][j], y[j], "Hamilton", pos = 2)
title("(d) All drivers, sorted", adj = 0, font.main = 1)
invisible(dev.off())
