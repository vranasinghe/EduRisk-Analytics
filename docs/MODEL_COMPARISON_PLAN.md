# Plan for the model comparison

Written before any new model was fitted. Its hash is stored in `outputs/comparison/plan_freeze.csv`; the step `comparison` stops if this file or its settings change.

## Questions

1. Can the marks model choose whole inputs instead of single categories, without losing accuracy?
2. How do all existing models compare on the same records?
3. Does a simple curve repair the missed curve in the marks model? Can the 95% range be made right for low estimates?

## What was already known

This is not a blind study. The results of all existing models were known, including the test results. On validation records the full and the reduced marks model were almost equal (RMSE 9.448 and 9.446). The validation records had already been used several times, so small differences on them mean little.

## Records

Synthetic undergraduates. Models are fitted on the 28,173 training records, with the five saved folds. They are compared on the 6,036 validation records. **The 6,039 test records are removed before any calculation and no new model is scored on them.**

## New models

All start from the 36 inputs and prepare the data as the saved models do. Everything, including the choice of inputs, is repeated inside each fold.

| Name | Marks | Failure | Meaning |
|---|---|---|---|
| `inputs_aic` | yes | yes | Remove one whole input at a time while AIC falls |
| `inputs_bic` | yes | yes | The same with BIC, which prefers fewer inputs |
| `full_curved` | yes | no | All inputs plus the square of every numeric input with more than two values |

A whole input means all its categories and its "missing" sign together. For the failure model, the next input to leave is the one with the smallest Wald statistic after the penalty; it leaves only if a new fit confirms that AIC or BIC falls.

No other new model is tried.

## Existing models in the comparison

Baselines, previous mark only, all 36 inputs, single categories (`step_aic`), principal components (5 components and 95% of the variance, with their own comparison model of 11 inputs), and the Bayesian failure models with 4 and 36 inputs. The Bayesian models were trained on 10,000 records, so each is judged against the classical model on the same 10,000 records.

## Decision rule

The main error is RMSE for marks and log-loss for failure. The comparison model has all 36 inputs.

- Better or worse: the error changes by at least 1% in the same direction in the fold average and on validation records.
- Practically similar: both changes are below 1%.
- Mixed: anything else.

If models are practically similar, the smaller one does not win automatically. The report explains the trade-off. **The saved models stay in use whatever the result**, because only they have a test result.

## Also reported

Number of inputs and coefficients, calibration, use for decisions (assumed costs 100 and 15, limit 13.0%; for marks, the share of estimates within 10 marks), time needed on one computer, and limits.

## 95% range

The spread of the errors is described with a line in the estimated mark, using training records that were left out in cross-validation. The range is then the estimate plus or minus a fixed multiple of that spread. The multiple is chosen so that 95% of those left-out records fall inside. It is checked on validation records, overall and for estimates below 50 marks. It would help if the share below 50 marks comes closer to 95% and the overall share stays between 94% and 96%.

## Category effects

In the saved models, categories of inputs with gaps are compared with "missing". They are recalculated against the most common real category. This changes no estimate and no model.
