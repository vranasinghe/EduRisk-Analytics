# Statistical review

All records are synthetic. Written by `R/review_pipeline.R` from saved results. Nothing here changes a model, and no test record was read for this page.

## Result

- **The calculations hold.** A second program, written in Python without the R code, calculated 2,118 values again from the raw data and the saved split. All agree.
- **The marks model breaks two assumptions.** It treats the effect of preparation days as a straight line, but it is curved. With squared inputs, the error on validation records would be 9.21 marks instead of 9.45 marks. For estimates below 50 marks, the 95% range holds 92.5% of the marks.
- **13 of 45 test results are clear after correction for many tests.** 1 more was clear only before the correction. No verdict changes with other ways to treat missing values, outliers or uneven spread.
- **The test records are used up.** They give a fair picture of the saved models, but not of any new one. See [the history](../docs/test_set_history.md).

## Claims and evidence

Each number below is read from the named file when this page is written. A test fails if a file, a row or a number changes. The list is in `config/claims.csv`.

### Data

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| The file has 100,000 records and 44 columns. | Raw file | Made by a program | [cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 40,248 undergraduate records are used. | Raw file | Many ages are unrealistic | [cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| Repeated records: 0. Repeated student numbers: 0. | Undergraduate records | Exact copies only | [cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 19,608 values are missing; 24,182 records are complete. | Undergraduate records | Removed at random by the program; real gaps are rarely random | [cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 22.5% of the students fail, so the two results are not balanced. | Undergraduate records | Not a real failure rate | [cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| The prediction models learn from 28,173 records; 6,036 records are for validation. | Undergraduate records | One random split | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| 6,039 records are for the test. | Undergraduate records | One random split of one synthetic file | [run_manifest.csv](../outputs/decision/run_manifest.csv) |
| 18,173 training records were not used for the Bayesian model. | 28,173 training records | Part of the same synthetic file | [run_manifest.csv](../outputs/decision/run_manifest.csv) |

### Hypothesis tests

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| 13 of 45 results are clear after correction for many tests. | Undergraduate or all records | Exploratory: written after a first look at the data | [test_counts.csv](../outputs/review/test_counts.csv) |
| Exam difficulty explains 11.3% of the variation in marks (95% interval 10.7% to 11.8%). | Undergraduate records | Difficulty of the exam, not of the student | [test_summary.csv](../outputs/review/test_summary.csv) |
| Marks in hard exams are 15.1 lower than in easy ones (interval 14.6 to 15.6). | Undergraduate records | Association | [posthoc.csv](../outputs/inference/posthoc.csv) |
| Failing students did 1.23 fewer practice tests on average (95% interval 1.18 to 1.28). | Undergraduate records | Not proof that practice tests help | [test_summary.csv](../outputs/review/test_summary.csv) |
| With internet access the failure rate is 1.6 percentage points lower, but this is not clear after correction. | Undergraduate records | Not a finding | [test_summary.csv](../outputs/review/test_summary.csv) |
| Private and public schools differ by 0.3 marks (95% interval -0.1 to 0.6): no clear difference. | Undergraduate records | Not proof of equality | [test_summary.csv](../outputs/review/test_summary.csv) |

### Marks model

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| The typical error (RMSE) is 9.55 marks. | 6,039 test records, scored once | Same synthetic file | [test_regression.csv](../outputs/models/test_regression.csv) |
| The 95% interval of the RMSE is 9.36 to 9.73 marks. | 6,039 test records, scored once | Leaves out the uncertainty from building the model | [test_uncertainty.csv](../outputs/models/test_uncertainty.csv) |
| The average error (MAE) is 7.59 marks. | 6,039 test records, scored once | Same synthetic file | [test_regression.csv](../outputs/models/test_regression.csv) |
| The model explains 63.5% of the variation (R²). | 6,039 test records, scored once | Same synthetic file | [test_regression.csv](../outputs/models/test_regression.csv) |
| Adjusted R² on the training records is 64.3%. | 28,173 training records | Describes the fit, not new students | [assumption_size.csv](../outputs/review/assumption_size.csv) |
| 94.6% of the marks fall inside the 95% range. | 6,039 test records, scored once | Slightly below 95% for estimates under 50 marks | [test_regression.csv](../outputs/models/test_regression.csv) |
| The 95% range for one student is 37.2 marks wide. | 6,039 test records, scored once | One mark is uncertain by about 19 marks either way | [test_regression.csv](../outputs/models/test_regression.csv) |
| Guessing the average mark gives an RMSE of 15.80 marks. | 6,039 test records, scored once | Simplest comparison | [test_regression.csv](../outputs/models/test_regression.csv) |
| On validation records the RMSE is 9.45 marks, close to the test result. | 6,036 validation records | Also used to choose the model | [selection.csv](../outputs/models/selection.csv) |
| 15 estimates lie outside 0 to 100 marks. | 6,039 test records, scored once | Left as they are, not cut off | [test_regression.csv](../outputs/models/test_regression.csv) |

### Failure model

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| A failing student gets a higher risk than a passing one 88.3% of the time (ROC AUC). | 6,039 test records, scored once | Ranking only | [test_classification.csv](../outputs/models/test_classification.csv) |
| The 95% interval of the ROC AUC is 0.875 to 0.893. | 6,039 test records, scored once | Leaves out the uncertainty from building the model | [test_uncertainty.csv](../outputs/models/test_uncertainty.csv) |
| PR AUC (average precision) is 0.701; chance would give 0.225. | 6,039 test records, scored once | Depends on the failure rate | [test_classification.csv](../outputs/models/test_classification.csv) |
| Accuracy is 84.1% at a 50% limit; balanced accuracy is 72.5%. | 6,039 test records, scored once | Accuracy looks good because most students pass | [test_classification.csv](../outputs/models/test_classification.csv) |
| Saying that everyone passes already gives 77.5% accuracy. | 6,039 test records, scored once | Finds no failing student | [test_classification.csv](../outputs/models/test_classification.csv) |
| At a 50% limit the model finds 51.4% of failing students (recall) and clears 93.7% of passing ones (specificity). | 6,039 test records, scored once | Misses almost half of the failing students | [test_classification.csv](../outputs/models/test_classification.csv) |
| 70.2% of the alerts at a 50% limit are right (precision); the F1 score is 59.3%. | 6,039 test records, scored once | One fixed limit | [test_classification.csv](../outputs/models/test_classification.csv) |
| Confusion matrix at 50%: 698 found, 661 missed, 297 false alerts, 4,383 correctly cleared. | 6,039 test records, scored once | One fixed limit | [test_classification.csv](../outputs/models/test_classification.csv) |
| The Brier score is 0.110. | 6,039 test records, scored once | Lower is better | [test_classification.csv](../outputs/models/test_classification.csv) |
| Using only the failure rate gives a Brier score of 0.174. | 6,039 test records, scored once | Simplest comparison | [test_classification.csv](../outputs/models/test_classification.csv) |
| The calibration slope is 0.94; 1 would be perfect. High risks are slightly too high and low ones slightly too low. | 6,039 test records, scored once | Slightly too sure of itself | [test_classification.csv](../outputs/models/test_classification.csv) |
| The ROC AUC is 0.883. | 6,039 test records, scored once | Ranking only | [test_classification.csv](../outputs/models/test_classification.csv) |

### Model comparison

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| Ten whole inputs estimate marks with an error of 9.43 marks. | 6,036 validation records | Not tested on new records | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| All 36 inputs give an error of 9.45 marks. | 6,036 validation records | Not tested on new records | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| With squared inputs the error is 2.5% lower than with all inputs as they are. | 6,036 validation records | Not tested on new records | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| Ten whole inputs change the error of the failure model by -0.09%. | 6,036 validation records | A difference this small is not real | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| With squared inputs the error is 9.21 marks. | 6,036 validation records | Not tested on new records | [model_comparison.csv](../outputs/comparison/model_comparison.csv) |

### Principal components, Bayesian model and alert limit

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| Five components make the marks model 11.2% worse on validation records. | 6,036 validation records | 11 inputs | [comparison_summary.csv](../outputs/pca/comparison_summary.csv) |
| Bayesian and classical risks differ by 0.05 percentage points on average, 0.56 at most. | 6,036 validation records and 18,173 training records not used for this model | 10,000 records per model | [comparison.csv](../outputs/bayesian/comparison.csv) |
| Alerting from a 13.0% risk finds 90.2% of failing students and alerts 44.6% of all. | 18,173 training records not used for this model | Assumed costs of 100 and 15 | [primary_policies.csv](../outputs/decision/primary_policies.csv) |
| On the same records, a 50% limit finds 56.1% of failing students and alerts 17.9% of all. | 18,173 training records not used for this model | Fewer alerts, but many failing students are missed | [primary_policies.csv](../outputs/decision/primary_policies.csv) |
| Under the assumed costs it is 45.4% cheaper than a 50% limit. | 18,173 training records not used for this model | Only if support always works and costs nothing extra | [comparisons.csv](../outputs/decision/comparisons.csv) |
| Support must add about 3.7 marks before this limit beats a 50% limit. | Planning calculation | Nobody was helped; no saving was observed | [gain_needed.csv](../outputs/experiment/gain_needed.csv) |
| The first five of 11 components hold 60.8% of the variance. | 28,173 training records | 11 inputs | [variance_explained.csv](../outputs/pca/variance_explained.csv) |
| Holding 95% of the variance takes 10 of 11 components. | 28,173 training records | 11 inputs | [comparison_summary.csv](../outputs/pca/comparison_summary.csv) |
| The largest R-hat is 1.006; the limit set in advance was 1.01. | 10,000 training records | Shows that the sampler worked, not that the model is right | [convergence.csv](../outputs/bayesian/convergence.csv) |
| The sampler had 0 divergences; the smallest effective sample size is 2,150. | 10,000 training records | Shows that the sampler worked, not that the model is right | [convergence.csv](../outputs/bayesian/convergence.csv) |
| For half of the students the 95% interval of the risk is wider than 7.3 percentage points; for 15.4% of them the interval includes the alert limit. | 6,036 validation records | Covers only the doubt about the coefficients | [risk_spread.csv](../outputs/bayesian/risk_spread.csv) |
| At the 13.0% limit 399 failing students are missed and 4,410 passing students get an alert. | 18,173 training records not used for this model | Assumed costs of 100 and 15 | [primary_policies.csv](../outputs/decision/primary_policies.csv) |
| At a 50% limit 1,796 failing students are missed and 964 passing students get an alert. | 18,173 training records not used for this model | Assumed costs of 100 and 15 | [primary_policies.csv](../outputs/decision/primary_policies.csv) |
| 45.5% of the alerts at the 13.0% limit go to students who fail. | 18,173 training records not used for this model | More than half of the alerts are false | [primary_policies.csv](../outputs/decision/primary_policies.csv) |
| In the simulator, a 13.0% limit finds 90.7% of failing students and alerts 43.3% of all. | 6,036 validation records | Assumed costs of 100 and 15 | [confusion_matrices.csv](../outputs/decision/confusion_matrices.csv) |
| In the simulator, a 50% limit finds 55.4% of failing students and alerts 17.7% of all. | 6,036 validation records | Fewer alerts, but many failing students are missed | [confusion_matrices.csv](../outputs/decision/confusion_matrices.csv) |
| If support works for half of the failing students who are alerted, the alert limit rises to 23.1%. | Calculated from the assumed costs | Nobody knows how often support works | [support_costs.csv](../outputs/decision/support_costs.csv) |

### Student groups

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| 37.9% of passing students with low family income get a false alert. | 6,036 validation records | Made-up families | [group_rates.csv](../outputs/groups/group_rates.csv) |
| With high family income it is 20.5%. | 6,036 validation records | Made-up families | [group_rates.csv](../outputs/groups/group_rates.csv) |
| Without background inputs the ROC AUC is still 0.898. | 6,036 validation records | The gap in false alerts stays | [fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |
| Without background inputs, passing students with low family income still get false alerts 10.9 percentage points more often than the others. | 6,036 validation records | Classical model | [fewer_inputs_gaps.csv](../outputs/groups/fewer_inputs_gaps.csv) |
| Without five inputs of doubtful timing the ROC AUC falls to 0.820. | 6,036 validation records | Classical model | [fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |
| With all inputs the ROC AUC on the same records is 0.898. | 6,036 validation records | Classical model | [fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |

### Plans without results

| Claim | Based on | Limit | Evidence |
| --- | --- | --- | --- |
| A trial would need 780 students to detect a gain of 3 marks. | Planning calculation | No trial was run | [recommended_design.csv](../outputs/experiment/recommended_design.csv) |
| In simulated weeks with ups and downs of 2 hours, a careful rule flags 26% of students by week 7 if they lose half an hour of study every week. | Simulation with invented settings | Says nothing about real students | [trend_flags.csv](../outputs/timeseries/trend_flags.csv) |

## The marks model: broken assumptions

Two checks on the training records fail clearly: the spread of the errors is uneven (p = 1e-17), and the model misses a curve (p = 1.8e-11). With 28,173 records, even tiny problems give very small p-values, so their size matters more.

The curve test looks only at the final estimate. There, a curve would explain just 0.06 percentage points more of the variation. The [model comparison](model_comparison.md) looked at each input and found more, mainly for preparation days: squared inputs lower the error from 9.45 marks to 9.21 marks.

Errors by estimated mark. The training part is larger, so its small groups are more reliable; the validation part was not used to fit the model.

| Estimated mark | Records, training | Average error | Spread | Inside 95% range | Records, validation | Average error, validation | Inside 95% range, validation |
| --- | --- | --- | --- | --- | --- | --- | --- |
| below 30 | 143 | -2.7 | 9.8 | 93.7% | 22 | -3.6 | 81.8% |
| 30 to 40 | 941 | -0.5 | 10.1 | 93.4% | 210 | -0.3 | 91.4% |
| 40 to 50 | 3,759 | -0.1 | 9.6 | 94.3% | 792 | -0.1 | 93.1% |
| 50 to 60 | 7,770 | 0.0 | 9.6 | 94.8% | 1,611 | -0.3 | 95.0% |
| 60 to 70 | 8,312 | 0.2 | 9.4 | 95.4% | 1,812 | 0.3 | 95.2% |
| 70 to 80 | 4,909 | 0.2 | 9.4 | 95.0% | 1,086 | 0.4 | 95.2% |
| 80 to 90 | 1,888 | -0.4 | 9.4 | 96.3% | 408 | -0.1 | 97.5% |
| above 90 | 451 | -2.1 | 7.5 | 98.2% | 95 | -1.5 | 97.9% |

Errors and spread are in marks. A negative average error means that the estimates are too high. They are most off at both ends, where few students are. At the top, marks stop at 100 but a straight line does not. The reason at the bottom was not examined.

What this means:

- For most estimates, between 40 and 90 marks, the average error is below half a mark.
- For estimates below 50 marks the 95% range is slightly too narrow: it holds 94.1% of the marks on training records and 92.5% on validation records.
- Single extreme records do not drive the model. The largest Cook's distance is 0.0013; values near 1 would be a concern.
- The report gives robust intervals for the coefficients. The p-values are still too optimistic, because the inputs were chosen with the same records.

## Overlapping inputs

Some inputs carry the same information, so their single coefficients in the failure model are unstable. This matters for explaining the model, much less for predicting. Values above 5 are usually seen as high.

| Input | Variance inflation |
| --- | --- |
| study hours per day | 10.4 |
| self study hours | 10.0 |
| previous exam score | 6.1 |
| previous gpa | 2.5 |

## Hypothesis tests

31 hypotheses gave 45 results. All were written down before the tests, but after a first look at the data, so they are exploratory. Each has a stated null and alternative hypothesis, a 5% level, an effect size and, where one exists, a 95% interval.

- Clear after Holm's correction inside each family of tests: 13.
- Clear, but explaining less than 1% of the variation: 3. These differences are real in this file and of little practical use.
- Clear only without the correction: 1 (internet access and failing). It is not reported as a finding.
- Verdicts that change when missing values, outliers or uneven spread are treated in another way: 0.
- "Not clear" does not mean that groups are equal. No test of equality was done.

All results: [test_summary.csv](../outputs/review/test_summary.csv) and the [inference report](inference_report.md).

## The second calculation

| Area | Values compared | Agree |
| --- | --- | --- |
| data | 101 | 101 |
| tests | 272 | 272 |
| linear model | 91 | 91 |
| failure model | 97 | 97 |
| comparison | 28 | 28 |
| components | 152 | 152 |
| Bayesian model | 465 | 465 |
| decisions | 134 | 134 |
| groups | 778 | 778 |

It covers the data checks, all main test results, both final models, their choice of inputs, cross-validation of the failure model, diagnostics, test scores, the new models in the model comparison, the principal components, the Bayesian model, the alert decisions and the check of student groups. It does not cover the trial plan or the weekly simulation.

For the Bayesian model, a second sampler was written from scratch. Two samplers never give exactly the same numbers, so small differences are allowed: at most 0.1 posterior standard deviations for a mean and 0.25 for the ends of an interval. Shares and costs of alert decisions may differ by 1%, because a few students lie very close to a limit. For the same reason, counts in a group may differ by 3 students or 1%.

Run it with `python tests/independent/recalculate.py`. Both programs follow the same plan, so a mistake in the plan itself would not show up.

## What the results do not show

- The models are not free of overfitting or of the risk of failing on new data. Scores on other kinds of students are unknown.
- No estimate is guaranteed. A single mark is uncertain by about 19 marks either way.
- No input is shown to cause better marks. All links are associations inside a computer-made file.
- No saving was observed. The costs are assumptions, and nobody was helped.
- This is not a working early-warning system. Nobody has checked when each input would be known.
- A clear test result or a narrow interval does not describe real students.
