# COM747-ML-CW2

Police action and crime analysis using England police data.

Research question: can machine learning predict whether a reported crime leads
to recorded police action, from the crime type, location and time of year?

## Layout

```
data/raw/            untouched data.police.uk download (Git LFS) + licence note
data/processed/      cleaned data, model tables, predictions and logs
R/                   one script per stage
figures/             plots exported for the paper
results/eda/         tables written by 02_eda_stats.R
results/models/      tuning results and chosen settings from 04_models.R
results/evaluation/  metrics, cross-validation and fairness tables from 05_evaluate.R
models/              fitted models (not in git; rebuilt by 04_models.R)
minutes/             meeting minutes
```

## How to run

1. Open the folder in RStudio as a project (File > New Project > Existing
   Directory), or run `setwd()` to it. Every script expects the working
   directory to be the project root.
2. Get the raw data. The untouched download is `data/raw/2026-09.zip`
   (about 1.7 GB, October 2023 to September 2026), stored with Git LFS. If
   your copy of that file is only a few lines of text, run `git lfs pull`, or
   download the same archive from <https://data.police.uk/data/archive/>.
   Unzip it into `data/raw/`, so the files sit at
   `data/raw/<YYYY-MM>/<YYYY-MM>-<force>-street.csv`. Leave the files exactly
   as downloaded; the scripts never change anything in `data/raw/`.
3. Install the packages once:

   ```r
   install.packages(c("data.table", "dplyr", "ggplot2", "scales", "maps",
                      "rpart", "ranger", "pROC"))
   ```

4. Run the scripts in order, each with `source("R/<script>.R")`:

| Script | Input | Output |
| --- | --- | --- |
| `R/01_import_clean.R` | raw police CSV files | `crimes_clean.rds`, cleaning logs |
| `R/02_eda_stats.R` | `crimes_clean.rds` | statistics, hypothesis tests, figures 01-06 |
| `R/03_features.R` | `crimes_clean.rds` | `model_features.rds` with a time-based train / validation / test split |
| `R/04_models.R` | `model_features.rds` | three tuned models, `model_predictions.rds`, figure 07 |
| `R/05_evaluate.R` | `model_predictions.rds`, chosen settings | test metrics, cross-validation, fairness checks, figures 08-16 |

Every script keeps its settings in section 0 and uses the seed 747, so a
re-run gives the same results.

`data/processed/crimes_clean.rds` is too large for GitHub, so stage 3 needs
stage 1 to be run first (or the file copied in). Without it, `02_eda_stats.R`
falls back to the 250,000-row sample from stage 1. Stages 4 and 5 only need
`data/processed/model_features.rds`, which is in the repository.

Rough run times on a laptop: stage 3 about one minute, stages 4 and 5 about
five minutes each.

## Modelling approach

- Target: `action_taken` (1 = the crime led to recorded police action).
- Split by time, never at random: the 12 newest months are the test set, the
  6 months before them are for validation, and everything earlier is for
  training.
- Models: logistic regression, decision tree and random forest.
- Settings are tuned on the validation months. The test months are scored
  once, by the final models.
- Features: crime type, police force, location, time of year, how busy the
  place is, and how often earlier crimes at the same place led to action.
- No leakage: a crime's own outcome is never a feature, and past outcomes at a
  place only count once they are at least three months older than the crime
  being predicted.
- Two decision thresholds are reported for each model, both chosen on the
  validation months: one for the best F1 and one for the best accuracy.

## Data

Street-level crime data from data.police.uk, Open Government Licence v3.0.
Locations are approximate and outcomes are management information, not
official recorded crime statistics.
