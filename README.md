# pointcard

**Turn a data frame into a scorecard anyone can check by hand.**

`pointcard` is an R package for yes/no predictions that must be explained: missed payments, customers leaving, machines failing. It gives each answer a number of points, adds them up, and tells you why a case scored low.

```r
library(pointcard)

card <- pointcard(accounts, "default", features = c("status", "months_late", "avg_payment"))

card                            # the whole scorecard
predict(card, accounts[1:2, ])  # probabilities
reasons(card, accounts[1:2, ])  # why each one lost points
```

## What it does

| Function | Purpose |
|---|---|
| `pointcard()` | Builds the scorecard from numbers, text and missing values |
| `predict()`, `reasons()` | Scores new data and explains each score |
| `bins()`, `plot()` | Shows the points |
| `performance()`, `calibration()` | Measures accuracy, and whether the percentages are honest |
| `best_cutoff()` | Finds the cheapest point at which to act |
| `audit()` | Compares results between groups of people |
| `psi()` | Detects drift in new data |
| `as_sql()` | Exports the scorecard to run in a database |

It needs no other packages to run.

## Install

```r
# install.packages("remotes")
remotes::install_github("astilabsupport-cyber/pointcard", build_vignettes = TRUE)
```

Then read the guide:

```r
vignette("pointcard")
```

## Good to know

- More points always means **less** risk of the event.
- Probabilities come from the rounded points, so a hand calculation matches the software.
- Scorecards are easy to explain, but flexible models are often a little more accurate. Compare them on your own data.
- Leaving out sensitive columns does not make a scorecard fair. Use `audit()`.

## Credits

Example data: Yeh, I. C. (2009), *Default of Credit Card Clients*, UCI Machine Learning Repository (CC0). Built with AI assistance.
