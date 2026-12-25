# Model comparison

All records are synthetic. Written by `R/comparison_reporting.R` from the tables in `outputs/comparison`. The [plan](../docs/MODEL_COMPARISON_PLAN.md) was locked before any new model was fitted. The new models were **not scored on the test records**.

## Result

- **Whole inputs work as well as single categories.** 10 whole inputs give an error of 9.43 marks. The saved model, which splits categories, gives 9.45, and all 36 inputs give 9.45.
- **The choice is stable.** With BIC, the same ten inputs were chosen in all five folds, for marks and for failure.
- **Curved inputs help the marks model.** With squares the error falls to 9.21 marks (-2.54%). This is the only model that is better than all 36 inputs by the rule of the plan.
- **Principal components are worse. Bayesian and classical models agree.**
- **The saved models stay in use.** Only they have a test result. The test records are used up, so a new model would need new records before anyone could call it tested.

![Error of each model on the same records](../outputs/comparison/figures/models.png)

## Marks

The error is the RMSE in marks; lower is better. The change is on validation records, against all 36 inputs.

| Model | Inputs | Coefficients | Fold average (SD) | Validation | Change | Verdict |
|---|---|---|---|---|---|---|
| Same mark for everyone | 0 | 0 | 15.85 (0.13) | 15.98 | +69.15% | worse |
| Previous mark only | 1 | 1 | 13.75 (0.20) | 13.90 | +47.07% | worse |
| 5 principal components | 11 | 5 | 12.11 (0.12) | 12.10 | +28.02% | worse |
| 10 principal components | 11 | 10 | 10.86 (0.14) | 10.89 | +15.23% | worse |
| The 11 inputs behind the components | 11 | 11 | 10.86 (0.14) | 10.88 | +15.13% | worse |
| All 36 inputs | 36 | 66 | 9.49 (0.12) | 9.45 | - | comparison model |
| Single categories (saved model) | 22 | 24 | 9.49 (0.12) | 9.45 | -0.02% | practically similar |
| Whole inputs, AIC | 17 | 25 | 9.49 (0.12) | 9.45 | -0.03% | practically similar |
| Whole inputs, BIC | 10 | 13 | 9.49 (0.12) | 9.43 | -0.17% | practically similar |
| All 36 inputs with squares | 36 | 83 | 9.26 (0.10) | 9.21 | -2.54% | better |

| Model | Average error | R² | Within 10 marks | Calibration slope | Seconds to fit |
|---|---|---|---|---|---|
| Same mark for everyone | 12.78 | 0.000 | 46.3% | - | below 0.1 |
| Previous mark only | 11.01 | 0.244 | 54.1% | 1.00 | below 0.1 |
| 5 principal components | 9.67 | 0.427 | 59.4% | 1.03 | below 0.1 |
| 10 principal components | 8.68 | 0.536 | 64.0% | 1.02 | below 0.1 |
| The 11 inputs behind the components | 8.67 | 0.537 | 64.2% | 1.02 | below 0.1 |
| All 36 inputs | 7.52 | 0.650 | 71.4% | 1.01 | 1.0 |
| Single categories (saved model) | 7.52 | 0.651 | 71.6% | 1.01 | 1.0 |
| Whole inputs, AIC | 7.52 | 0.651 | 71.5% | 1.01 | 1.2 |
| Whole inputs, BIC | 7.50 | 0.652 | 71.5% | 1.02 | 1.1 |
| All 36 inputs with squares | 7.34 | 0.668 | 72.5% | 1.01 | 1.1 |

## Failure

The error is the log-loss; lower is better.

| Model | Inputs | Coefficients | Fold average (SD) | Validation | Change | Verdict |
|---|---|---|---|---|---|---|
| Same risk for everyone | 0 | 0 | 0.533 (0.000) | 0.533 | +64.44% | worse |
| Previous mark only | 1 | 1 | 0.464 (0.005) | 0.465 | +43.54% | worse |
| 5 principal components | 11 | 5 | 0.413 (0.004) | 0.411 | +26.95% | worse |
| 10 principal components | 11 | 10 | 0.375 (0.006) | 0.371 | +14.58% | worse |
| The 11 inputs behind the components | 11 | 11 | 0.375 (0.006) | 0.371 | +14.47% | worse |
| All 36 inputs (saved model) | 36 | 66 | 0.329 (0.006) | 0.324 | - | comparison model |
| Whole inputs, AIC | 13 | 17 | 0.328 (0.006) | 0.324 | +0.07% | practically similar |
| Whole inputs, BIC | 10 | 13 | 0.327 (0.006) | 0.324 | -0.09% | practically similar |
| Bayesian, 4 inputs | 4 | 5 | not done | 0.407 | +25.59% | similar to classical* |
| Bayesian, 36 inputs | 36 | 66 | not done | 0.328 | +1.15% | similar to classical* |

\* Compared with the classical model on the same inputs and the same 10,000 training records. The change column compares it with all 36 inputs and 28,173 training records.

| Model | Brier | ROC AUC | Calibration slope | Failing students found | Students alerted | Cost per 1,000 | Seconds to fit |
|---|---|---|---|---|---|---|---|
| Same risk for everyone | 0.174 | 0.500 | - | 100.0% | 100.0% | 11,628 | below 0.1 |
| Previous mark only | 0.151 | 0.742 | 0.98 | 87.3% | 64.8% | 9,631 | below 0.1 |
| 5 principal components | 0.133 | 0.816 | 1.02 | 88.5% | 54.6% | 7,796 | 0.1 |
| 10 principal components | 0.119 | 0.858 | 1.02 | 89.9% | 49.6% | 6,683 | 0.1 |
| The 11 inputs behind the components | 0.119 | 0.858 | 1.03 | 89.4% | 49.6% | 6,807 | 0.1 |
| All 36 inputs (saved model) | 0.104 | 0.898 | 0.99 | 91.2% | 44.3% | 5,533 | 1.4 |
| Whole inputs, AIC | 0.104 | 0.898 | 1.00 | 91.7% | 44.2% | 5,392 | 4.6 |
| Whole inputs, BIC | 0.103 | 0.898 | 1.00 | 91.6% | 44.3% | 5,440 | 4.2 |
| Bayesian, 4 inputs | 0.131 | 0.822 | 1.00 | 88.6% | 54.0% | 7,687 | 21 |
| Bayesian, 36 inputs | 0.105 | 0.895 | 0.94 | 90.7% | 43.3% | 5,527 | 62 |

Students are alerted from a risk of 13.0%. The costs are assumptions: 100 units for a missed failure and 15 for a false alert. They are not money, and nobody was helped. One model at the same limit is not clearly cheaper than another when the costs are this close.

In both sections, a calibration slope of 1 is perfect. Times were measured once on one computer and include the choice of inputs. The Bayesian times are for the sampler.

## Single categories or whole inputs?

The saved marks model removes single categories. This pools the others without a reason, and the result depends on which category the model compares with. These inputs were split:

| Input | Categories kept | AIC change without the whole input |
|---|---|---|
| gender | 1 of 2 | -1.3 |
| school type | 1 of 2 | -0.5 |
| family income | 1 of 4 | 1.7 |
| class participation | 1 of 2 | 0.0 |
| notes quality | 1 of 3 | -3.2 |
| sleep quality | 1 of 4 | -4.4 |
| break frequency | 1 of 2 | 1.6 |

A negative number means that the model is better without the whole input. So most of these single categories look like chance findings.

The ten inputs that remain with BIC, with the change in AIC if one is removed:

| Input | Marks | Failure |
|---|---|---|
| exam difficulty | 7623 | 2159 |
| practice tests completed | 3035 | 750 |
| previous exam score | 2856 | 809 |
| exam preparation days | 2730 | 1128 |
| sleep hours | 1203 | 365 |
| attendance percentage | 1195 | 345 |
| study hours per day | 638 | 161 |
| stress level | 566 | 173 |
| time management score | 413 | 126 |
| exam anxiety level | 78 | 29 |

These are the strongest inputs in this file. They show how the records were made, not what helps real students.

## All inputs or fewer?

| Question | All 36 inputs | Ten whole inputs |
|---|---|---|
| Accuracy | The same | The same |
| Data to collect | 36 answers per student | 10 answers per student |
| Explaining | Many weak inputs; study hours and self-study hours overlap | Short and stable; study hours stay, self-study hours leave |
| Risk of choosing by chance | None, because nothing is chosen | Some; intervals from the same records are too narrow |
| Test result | Yes, for the saved failure model | No |

Equal accuracy does not make the smaller model the winner. For a new study, ten inputs would be the better start, because they are easier to collect and to explain. For the present app, the saved models stay.

## The missed curve

The [statistical review](statistical_review.md) found that the marks model misses a curve. Squares of the numeric inputs lower the error from 9.45 to 9.21 marks. Only one of the 17 squares is clearly different from zero: **exam preparation days**. In this file, marks rise with it up to about 21 days and do not rise after that.

This detail was looked up after the first results and only describes the model: [square_effects.csv](../outputs/comparison/square_effects.csv). The squares do not remove the problem completely: the curve in the final estimate only shrinks from 0.06 to 0.05 percentage points of the variation.

## The 95% range

A range that follows the spread of the errors holds 93.6% of the marks below an estimate of 50, against 92.5% for the saved range. Over all validation records it holds 95.1%. This meets the aim of the plan, but the gain is small and its uncertainty is large, so the app keeps the saved range.

## How easy are the models to explain?

| Model | Explaining |
|---|---|
| Previous mark only | Very easy, but weak |
| Whole inputs | Easy: one line per input or category |
| All 36 inputs | Longer; overlapping inputs make single lines unstable |
| Single categories | Hard to defend: categories are pooled by chance |
| With squares | Harder: the effect of an input depends on its level; a drawing helps |
| Principal components | Hard: each component mixes all inputs |
| Bayesian | As the classical model, and it gives a range for each risk |

## Category effects

In the saved models, categories of inputs with gaps are compared with "missing". [category_effects.csv](../outputs/comparison/category_effects.csv) compares them with the most common real category instead. The marks part uses the model with all 36 inputs, because the saved marks model has already pooled its categories. No estimate changes.

## Limits

- The validation records had been used several times before. Differences below 1% should not be read as real.
- This study came after all earlier results, so it is exploratory.
- The plan allowed no model with ten inputs and squares. It would be the first one to try with new records.
- Everything comes from one computer-made file. Real students could need other inputs.
