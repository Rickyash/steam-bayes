# Should you trust 100% positive?

A Shiny app that uses **Bayesian statistics** on Steam review data to:

1. **Rank games** with a Beta-binomial model and an empirical-Bayes prior.
2. **Predict the next review**, one review at a time (prior → posterior → prediction).
3. **Recommend games** with Thompson sampling (a multi-armed bandit), compared with
   greedy and random strategies.

Data: [Steam Store Games (Clean dataset)](https://www.kaggle.com/datasets/nikdavis/steam-store-games)
by Nik Davis (Kaggle, 2019). 27,033 games after cleaning.

## Run it

From RStudio:

```r
install.packages(c("shiny", "bslib", "ggplot2"))
shiny::runGitHub("steam-bayes", "Rickyash")
```

Or clone the repo, open the folder, and run `shiny::runApp()`.

## Files

| File | What it is |
|---|---|
| `app.R` | The Shiny app (UI and server) |
| `R/bayes.R` | Model code: prior fitting, conjugate update, review replay, bandit simulation |
| `data/steam_reviews.csv` | Cleaned data used by the app (0.8 MB) |
| `prepare_data.R` | Turns Kaggle's `steam.csv` into `data/steam_reviews.csv` |
| `text/*.html` | Report text and the math explanation shown in the app |

To rebuild the data: download `steam.csv` from Kaggle into `raw/`, then run
`Rscript prepare_data.R`.

## Deploy to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")
rsconnect::deployApp(".", appName = "steam-bayes")
```

The token and secret are on shinyapps.io under *Account → Tokens*.
