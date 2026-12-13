# qmis-f1-analysis

Own calculations for our seminar report on van Kesteren & Bergkamp (2023a),
*Bayesian analysis of Formula One race results: disentangling driver skill and
constructor advantage*, in the seminar Quantitative Methods in Sports
(University of Zurich, HS 2026).

Authors: Paul Ghisletti, Francisco Biscaia

All analyses use the data and fitted models published by the authors of the
paper. No model was refitted.

## Contents

| Script | Report | What it does |
| :-- | :-- | :-- |
| `R/01_variance_share.R` | Section 6.2.1, Tables A2 and A3 | Constructor share of the random-effect variance for the main model and the four non-finisher treatments of the paper's Appendix A; four-way split of the variance (long-term constructor, constructor form, long-term driver, driver form) |
| `R/02_constructor_2017.R` | Section 6.2.3, Figure A1 | Change in constructor form between consecutive seasons, to check whether 2016–2017 stands out |
| `R/03_descriptives.R` | Data section, Table A1 | Descriptive statistics by season (races, wet races, street circuits, drivers, constructors, competitors, rows before and after removing non-finishers); drivers who raced for more than one constructor |
| `R/04_presentation_examples.R` | Presentation | Alonso, Vandoorne and Verstappen in 2017 and 2018 split into driver and constructor parts, probabilities of finishing ahead; check of the 2021 driver skills against Figure 4 of the paper |
| `R/05_movers_stayers.R` | Section 6.3, Figure A2 | Precision of long-term driver skill (width of the 89% credible interval) for drivers who moved between constructors and for drivers with few teammates, at the same number of finished races; regressions with 95% confidence intervals |
| `python/start_vs_finish.py` | Section 6.2.2, Table A4 | Starting position vs. finishing position per driver, with the starting position measured both as qualifying position and as actual starting grid position |

Outputs are written to `results/` (CSV tables) and `figures/`.

## Reproducing the results

Requirements: git, R (≥ 4.0, base R only, no packages needed), Python 3 with
pandas.

```sh
sh setup.sh                          # downloads the authors' repository (~1.5 GB) into f1model/
Rscript R/01_variance_share.R
Rscript R/02_constructor_2017.R
Rscript R/03_descriptives.R
Rscript R/04_presentation_examples.R
Rscript R/05_movers_stayers.R
python3 python/start_vs_finish.py
```

All scripts are run from the repository root. Our results were produced with
R 4.3.3, Python 3.11 and pandas 3.0.

## Notes on method

- **Intervals** are 89% posterior intervals (5.5% and 94.5% quantiles), as in
  the paper.
- **Variance share** follows the authors' `06_infer.R` (section "Driver versus
  constructor contributions"): constructor share = (τ²_constructor +
  τ²_constructor form) / sum of all four τ², computed for every posterior draw.
  The model fits are `cmdstanr` objects; the scripts read the stored draws with
  base R, so `cmdstanr` does not need to be installed.
- **Finishers** in `start_vs_finish.py` are defined as in the authors'
  `01_prep_data.R` (`compute_classified`): everyone placed at or above the last
  driver with status "Finished" or "+n Lap(s)". Applied to rows sorted by
  finishing position, this gives 2,671 finisher rows. The authors' processed
  data (`dat/f1_dat.rds`) contain 2,677: in the 2015 Russian Grand Prix
  (2015, round 15) their rows are not sorted by finishing position, so six
  retirements (Rosberg, Sainz, Ricciardo, Grosjean, Hülkenberg, Ericsson) are
  marked as finished. `R/03_descriptives.R` reports the authors' numbers
  (2,677), since these are the data the model was fitted to.
- **Head-to-head probabilities** in `R/04_presentation_examples.R` use the
  rank-ordered logit for two competitors, exp(θ_A) / (exp(θ_A) + exp(θ_B)).
- **Pit-lane starts** (`grid = 0` in the Ergast data) are placed behind all
  other starters.

## Data and code of the original paper

Data, fitted models and the original code are by E.-J. van Kesteren and
T. Bergkamp: <https://github.com/vankesteren/f1model>, commit
`bc1117450d818e63a2e4f69e6c2b9dca022ca24e` (archived as van Kesteren &
Bergkamp, 2023b, <https://doi.org/10.5281/zenodo.7632045>). Their code is MIT
licensed and their data CC BY 4.0. The race data originate from the Ergast
developer API. These files are not copied into this repository; `setup.sh`
downloads them.

## References

van Kesteren, E.-J., & Bergkamp, T. (2023a). Bayesian analysis of Formula One
race results: disentangling driver skill and constructor advantage. *Journal of
Quantitative Analysis in Sports, 19*(4), 273–293.
<https://doi.org/10.1515/jqas-2022-0021>

van Kesteren, E.-J., & Bergkamp, T. (2023b). *vankesteren/f1model: Rank-ordered
logit model* [Data set and code]. Zenodo.
<https://doi.org/10.5281/zenodo.7632045>

## License

Our own code is released under the MIT License (see `LICENSE`).
