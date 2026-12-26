# blossomsr

The companion R package to the document *Seeing the Blossoms*, about planning a trip to Tokyo and Kyoto around the cherry blossoms.

## Install

```r
# install.packages("devtools")
devtools::install_github("kimbridges/blossomsr")
```

## A first look

```r
library(blossomsr)

# sixteen years of first flowering and full bloom in the two cities
head(bloom_dates)

# score three plans for the same trip against every year
plan_odds(score_plans())

# the record with the days of the booked trip marked
fig_sixteen_years()

# what one day adds to the count of spring warmth
dts_weight(c(5, 15, 20))
```

## What is in it

- **Records**: `bloom_dates`, `first_flowering`, `station_temps`, `gridded_temps`, `winter_temps`, `forecasts`.
- **Scoring a plan**: `good_days()`, `score_plans()`, `plan_odds()`, with the plans in `trip_plans`.
- **The estimate**: `dts_weight()`, `run_two_steps()`, `fit_two_steps()`, `replay_fit()`, with results in `two_step_fit` and `replay_tests`.
- **Figures**: one `fig_*()` function for each figure in the document.

Kim Bridges and Claude (Anthropic), 2026.
