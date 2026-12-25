# Model card: exam mark

Written by `R/comparison_reporting.R` from saved results. All records are synthetic.

## Purpose

Shows how an exam mark can be estimated from study habits and earlier results, and how uncertain one estimate is. The app uses it on the Predict page.

## Do not use

- To decide about real students. The model has only seen computer-made records.
- As an early warning. Nobody has checked when each input would be known.
- To explain why marks differ. The model shows links, not causes.

## Data

28,173 synthetic undergraduate records for training and 6,036 for validation. See the [data card](../docs/data_card.md).

## Inputs

22 of 36 inputs, 24 coefficients: gender, school type, family income, previous exam score, attendance percentage, assignment completion rate, class participation, study hours per day, online learning hours, study consistency, practice tests completed, notes quality, sleep hours, sleep quality, physical activity hours, break frequency, stress level, online course hours, exam difficulty, exam preparation days, time management score, exam anxiety level.

## Results

Scored once on 6,039 test records that were not used to build the model. The records come from the same file, so this is an internal check. See [the history](../docs/test_set_history.md).

| Measure | Value | 95% interval |
|---|---|---|
| Typical error (RMSE) | 9.55 marks | 9.36 to 9.73 |
| Average error (MAE) | 7.59 marks | 7.44 to 7.74 |
| Variation explained (R²) | 0.635 | 0.622 to 0.649 |
| Marks inside the 95% range | 94.6% | 94.1% to 95.2% |

The 95% range for one student is 37.2 marks wide.

## Why this model

Linear regression with backward selection by AIC had the lowest error of the first four candidates. Later, ten whole inputs did equally well (9.43 against 9.45 marks on validation records). The saved model stays because only it has a test result. See the [comparison](model_comparison.md).

## Limits

- It keeps single categories of some inputs, which is hard to defend.
- It misses curved effects and its errors are unevenly spread. The 95% range is slightly too narrow for estimates below 50 marks.
- 15 of the test estimates lie outside 0 to 100 marks. They are not cut off.
- P-values and intervals of its coefficients are too optimistic, because the inputs were chosen with the same records.

## Costs of running

Fitting took 1.0 seconds on one normal computer. An estimate takes less than a second.
