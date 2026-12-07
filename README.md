# Should you trust 100% positive?

A Shiny app that uses **Bayesian statistics** on Steam review data to:

1. **Rank games** with a Beta-binomial model and an empirical-Bayes prior.
2. **Predict the next review**, one review at a time (prior → posterior → prediction).
3. **Recommend games** with Thompson sampling (a multi-armed bandit), compared with
   greedy and random strategies.

Data: [Steam Store Games (Clean dataset)](https://www.kaggle.com/datasets/nikdavis/steam-store-games)
by Nik Davis (Kaggle, 2019). 27,033 games after cleaning.

