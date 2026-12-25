# Model card: risk of failing, classical

Written by `R/comparison_reporting.R` from saved results. All records are synthetic.

## Purpose

Shows how the risk of failing can be estimated, and how good such risks are. The app's Models page shows its results. The Predict page uses the [Bayesian model](model_card_bayesian.md).

## Do not use

- To decide about real students. The model has only seen computer-made records.
- As an early warning. Nobody has checked when each input would be known.
- To explain why marks differ. The model shows links, not causes.

## Data

28,173 synthetic undergraduate records for training and 6,036 for validation. See the [data card](../docs/data_card.md).

## Inputs

All 36 inputs, 66 coefficients. Categories and missing values have their own coefficients.

## Results

Scored once on 6,039 test records that were not used to build the model. The records come from the same file, so this is an internal check. See [the history](../docs/test_set_history.md).

| Measure | Value | 95% interval |
|---|---|---|
| ROC AUC | 0.883 | 0.875 to 0.893 |
| Average precision | 0.701 | 0.678 to 0.726 |
| Brier score | 0.110 | 0.104 to 0.114 |
| Log-loss | 0.342 | 0.327 to 0.355 |
| Failing students found at a 50% limit | 0.514 | 0.487 to 0.538 |
| Correct alerts at a 50% limit | 0.702 | 0.674 to 0.732 |

Always saying "pass" is right for 77.5% of the students. The calibration slope is 0.94, so high risks are slightly too high.

## Why this model

Logistic regression with all inputs had the lowest error of the first three candidates. Later, ten whole inputs did equally well (log-loss 0.324 against 0.324 on validation records). See the [comparison](model_comparison.md).

## Limits

- At a 50% limit it misses almost half of the failing students.
- Study hours and self-study hours overlap, so their single coefficients are unstable.
- Passing students with low family income get more false alerts than others, even without background inputs. See [responsible use](responsible_use.md).
- Its alert limit depends on assumed costs.

## Costs of running

Fitting took 1.4 seconds on one normal computer. An estimate takes less than a second.
