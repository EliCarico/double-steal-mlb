# The Underutilized Double Steal in MLB

**When do teams try it, and what does it get them?**

Eli Carico, Vibhav Rao, Jake Riehle · advised by Jason A. Osborne, Dept. of Statistics, NC State

*2025 Spring Undergraduate Research Symposium*

![Run expectancy by outs and stolen bases attempted](results/figures/roi_by_outs_sbsa.png)

## Summary

With recent rule changes, MLB has reinvigorated the stolen base. Double steals declined from 2016 to 2022 and are
back in fashion, but they may still be underutilized. We study situations with runners on **first and second, third
base empty** (state "110 x") using Retrosheet play-by-play data for **2016-2024** (99,919 plate appearances).

- **Rare:** a double steal (DS) is attempted in only **1,510 of 99,919** plate appearances (about 1.5%; under 2% in every season).
- **It pays:** mean runs scored in the rest of the inning (ROI) is highest when two bases are attempted, then when none are, and lowest when only one is. This holds at 0, 1 and 2 outs.
- **Runner speed dominates the decision:** in both the logistic regression and the classification tree, the speed of the runner on second base is by far the most important predictor.
- **Other factors:** DS is more likely with one out and early in the count, less likely with a batter's count (batter edge), less likely against right-handed pitchers, and has become more common since 2023.
- **Double plays and errors:** with runners in motion, fewer plate appearances start with 0 outs and more with 1 out than with runners stationary (share of PAs by outs 0/1/2: 0.15/0.53/0.32 in motion vs 0.22/0.38/0.40 stationary), consistent with avoiding double plays. Errors on the play are also more frequent (9.7% vs 2.1%).

| Season | 2016 | 2017 | 2018 | 2019 | 2020 | 2021 | 2022 | 2023 | 2024 |
|---|---|---|---|---|---|---|---|---|---|
| Pr(DS) | 1.80% | 1.80% | 1.41% | 0.84% | 1.24% | 1.21% | 1.32% | 1.87% | 1.93% |
| Mean ROI when DS | 1.08 | 1.11 | 0.96 | 1.01 | 1.11 | 0.89 | 0.96 | 1.02 | 1.22 |

| Outs | SBSA = 0 | SBSA = 1 | SBSA = 2 |
|---|---|---|---|
| 0 | 1.48 (n=21,676) | 0.96 (n=131) | **2.07** (n=120) |
| 1 | 0.94 (n=37,093) | 0.57 (n=409) | **1.29** (n=425) |
| 2 | 0.44 (n=39,507) | 0.34 (n=260) | **0.61** (n=298) |

*SBSA = number of stolen bases attempted on the plate appearance; cells are mean ROI.*

> **Caveat:** ROI comparisons are observational. Teams choose when to run, so the higher ROI for double steals
> reflects who runs and when as well as the effect of running.

## Reproducing the analysis

Requires R and these packages:

```r
install.packages(c("tidyverse", "emmeans", "rpart", "rpart.plot", "xtable"))
# only needed if you delete the two lookup CSVs and want them re-scraped:
install.packages("baseballr")
```

Notes on exact reproduction:

- **Runner set.** The poster used an earlier copy of the ID and sprint-speed lookups. `match_poster_rows <- TRUE` restricts to the poster's runners so the row count matches exactly. Set it to `FALSE` to keep every player in the current lookups.
- **Classification tree.** The balanced sample (all DS plus an equal-size random sample of non-DS) depends on both the seed (`set.seed(42)`) and the row order. With `data/final/alldata.pi.Rda` present, the script first puts its rows in that file's order, which reproduces the tree and variable importances shown in the results.
- **Top-5 table.** The "five most likely double steals" table comes from an earlier model without the `close * late` terms; the script reproduces it with `update(fit, . ~ . - close * late)`.

Data format: the Retrosheet seasons (`data/raw/*.RData`) and the final data set (`data/final/alldata.pi.Rda`, object `alldata.pi`) are R data files, xz-compressed; `load()` reads them as usual. The two player lookup tables are plain CSV. See [`data/README.md`](data/README.md).

## Methods in brief

**Data.** Retrosheet event files for 2016-2024 (`data/raw/data20XX.RData`), with game state, runs-rest-of-inning
(`RUNS.ROI`) and next-state variables added by `addstatevar()`. Restricted to state `110 x` (runners on 1st and 2nd, any
number of outs), excluding 3-2 counts with two outs (runners always go on the pitch, so it is not a real decision), and
to plate appearances where both runners have a Statcast sprint speed.

**Defining a double steal (`ds`).** The union of:
1. both runners credited with a stolen-base attempt (SB/CS) on the play;
2. a pickoff attempt by the pitcher on second base while the runner on first moves;
3. runners in motion before the ball is put in play (Retrosheet `>` pitch code) without a lone SB/CS;
4. a lone SB/CS attempt with runners in motion where the runner on first still advances (advance on the throw, where the scorer does not award SB2).

**Models.**
- Logistic regression: `ds ~ BAT_HAND_CD + PIT_HAND_CD + BASE1_RUN_SPEED + BASE2_RUN_SPEED + early + bedge + outs1 + season3 + close*late + bteam`,
  with `emmeans` interaction plots (handedness; late and close game; outs and batter edge).
- Classification tree (`rpart`, `cp = 0.003`, `minsplit = 6`) on a balanced sample. Variable importance: runner-on-2nd speed 173.0, season 29.0, runner-on-1st speed 18.3, one out 8.8, batter hand 7.2, batter edge 4.2.
- Mean ROI by season, outs, and number of stolen bases attempted; two-sample proportion test for errors on the play (X² = 399.7, p < 2.2e-16).

**Key covariates.**

| Variable | Definition |
|---|---|
| `early` | count is 0-0, 0-1 or 1-0 |
| `bedge` | batter's count (2-0, 3-0, 3-1); pitcher's counts are 0-1, 0-2, 1-2, 2-2 |
| `outs1` | exactly one out |
| `late`, `close` | inning ≥ 7; batting team within 1 run |
| `season3` | 2016-17, 2018-22, 2023-24 (before, during and after rule changes) |
| `BASE1_RUN_SPEED`, `BASE2_RUN_SPEED` | Statcast sprint speed of runners on 1st and 2nd (ft/s) |
| `bteam` | batting team |

## Key results

Logistic-regression coefficients (log-odds; `bteam` omitted for brevity):

| Term | Estimate | Std. Error | z | p |
|---|---|---|---|---|
| (Intercept) | -22.267 | 0.863 | -25.809 | <0.001 |
| Batter right-handed | 0.244 | 0.056 | 4.330 | <0.001 |
| Pitcher right-handed | -0.385 | 0.055 | -6.988 | <0.001 |
| Runner on 1st speed | 0.144 | 0.021 | 6.977 | <0.001 |
| Runner on 2nd speed | 0.535 | 0.023 | 23.310 | <0.001 |
| Early in count | 0.566 | 0.054 | 10.495 | <0.001 |
| Batter edge | -0.401 | 0.125 | -3.220 | 0.001 |
| One out | 0.646 | 0.053 | 12.298 | <0.001 |
| Season 2018-22 (vs 2016-17) | -0.662 | 0.065 | -10.167 | <0.001 |
| Season 2023-24 (vs 2016-17) | -0.461 | 0.073 | -6.350 | <0.001 |
| Close game | 0.048 | 0.065 | 0.738 | 0.461 |
| Late inning | -0.237 | 0.078 | -3.018 | 0.003 |
| Close × late | 0.354 | 0.112 | 3.157 | 0.002 |

Runner speed has risen over time (season-by-speed correlations: r = 0.235 for the runner on 1st, 0.227 for the runner on 2nd).

![Classification tree](results/figures/tree.png)
![Interaction plots](results/figures/interaction_plots.png)
![ROI by season](results/figures/roi_by_season.png)

The full poster is at [`results/poster.pdf`](results/poster.pdf).

## Data sources and acknowledgements

- **Retrosheet.** The information used here was obtained free of charge from and is copyrighted by Retrosheet.
- **Statcast / Baseball Savant** sprint speed, via the `baseballr` package.
- **Chadwick Bureau register** for the MLBAM-to-Retrosheet player ID crosswalk, via `baseballr::chadwick_player_lu()`.
- Advisor: Jason A. Osborne, NC State Department of Statistics.