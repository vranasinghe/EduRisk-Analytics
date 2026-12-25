# Model card: risk of failing, Bayesian

Written by `R/comparison_reporting.R` from saved results. All records are synthetic.

## Purpose

Gives a risk of failing with a range that shows how sure the model is about that risk. The app uses it on the Predict page.

## Do not use

- To decide about real students. The model has only seen computer-made records.
- As an early warning. Nobody has checked when each input would be known.
- To explain why marks differ. The model shows links, not causes.

## Data

A random sample of 10,000 training records, to keep the calculation short. See the [data card](../docs/data_card.md).

## Inputs

All 36 inputs, 66 coefficients, with weak starting assumptions (normal priors).

## Results

Measured on 18,173 training records that this model had not seen. They are not the test records.

| Measure | Value |
|---|---|
| ROC AUC | 0.889 |
| Average precision | 0.717 |
| Brier score | 0.107 |
| Log-loss | 0.335 |
| Calibration slope | 0.92 |

The sampler worked: largest R-hat 1.006, smallest effective sample size 2,150, 0 divergent steps.

## Why this model

It gives practically the same risks as the classical model on the same records. It was chosen for the app because it also gives a range, not because it predicts better. See the [Bayesian report](bayesian_report.md).

## Limits

- The range shows the uncertainty of the risk itself. It does not say whether one student will pass.
- It learned from fewer records than the classical model, so its error is slightly higher.
- The slope below 1 means that high risks are slightly too high.
- Passing students with low family income get more false alerts than others, even without background inputs. See [responsible use](responsible_use.md).

## Costs of running

Fitting took 62 seconds for the sampler. An estimate takes less than a second, because the app reads saved draws.
