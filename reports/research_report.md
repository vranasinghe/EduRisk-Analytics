# EduRisk Analytics: research report

Predicting exam failure and deciding when an alert is worth its cost. 25 December 2026.

> **All student records are synthetic.** Nothing here shows how real students would do.

This is a new report for a portfolio. It is not the coursework that the project began as. A group of four students did that work; no reliable record shows who did which part. One member made this portfolio version, and AI assistants wrote and checked a large part of it.

## 1. Executive summary

- **Marks can be estimated, but only roughly.** On 6,039 test records the typical error is 9.55 marks. Guessing the average gives 15.80.
- **Failing students can be ranked quite well** (ROC AUC 0.883). Accuracy hides a weakness: at a 50% alert limit the model finds only 51.4% of them.
- **The alert limit matters more than the choice of model.** With assumed costs of 100 units for a missed failure and 15 for a false alert, the cost formula puts the limit at a risk of 13.0%. It finds 90.2% of failing students instead of 56.1%, but alerts 44.6% of all students instead of 17.9%.
- **More complex methods brought little.** Ten inputs work as well as all 36. Principal components are worse. A Bayesian model gives the same predictions, but also shows how sure it is.
- **The mistakes are not evenly spread.** 37.9% of passing students with low family income get a false alert, against 20.5% with high income.
- **Nothing here is proven for real students.** No one was alerted or helped, so no benefit and no saving was measured.

| Part of the work | Status |
|---|---|
| Data checks and description | Done |
| Hypothesis tests, exploratory | Done |
| Models for marks and failure, one test evaluation | Done |
| PCA comparison | Done |
| Bayesian model | Done |
| Alert limits from assumed costs | Done |
| Mistakes by student group | Done |
| Trial of support for students | Plan only |
| Weekly records and early warning | Plan only |
| Check with real students | Not started |

## 2. Research objectives

1. How well can exam marks and failure be predicted, and how uncertain is one estimate?
2. Do more inputs or more complex methods help?
3. From which risk should an alert be raised, if a missed failure costs more than a false alert?
4. Who gets the false alerts?

## 3. Dataset

The *Student Exam Performance & Success Dataset* (Fatima, Kaggle, CC BY-NC-SA) has 100,000 records and 44 columns. A program drew every value at random and calculated the marks with a formula. This report uses the 40,248 undergraduate records.

- The result is the exam mark, from 0 to 100. A student passes from 50 marks; 22.5% fail.
- Repeated records: 0. Missing values: 19,608. They were removed at random by the program, and no record was dropped for that.
- The records have no dates, so nobody can say when an input would be known.
- Many ages are unrealistic for a university.

## 4. Methodology

- **Checks first.** Types, ranges, repeated records and missing values were checked before any analysis.
- **Three parts.** The records were split at random into 28,173 for training, 6,036 for validation and 6,039 for the test. Missing values, scaling and choice of inputs were learned from training records only.
- **Fixed plans.** For the models, PCA, the Bayesian model, the alert limits and the group check, the plan and settings were locked before the results were calculated.
- **One test.** The two final models were scored once on the test records. The same records were later used a second time for the alert limits, and are labelled so. They cannot test a new model any more.
- **Explored before.** All records were described before the split. The test is therefore internal, not independent.

## 5. Statistical inference

Questions about differences between groups were tested with effect sizes, 95% intervals and Holm's correction for many tests. They were written after a first look at the data, so they are exploratory. 13 of 45 results are clear after the correction.

| Question | Result | Reading |
|---|---|---|
| Hard or easy exam | Marks are 15.1 lower in hard exams (14.6 to 15.6) | Clear and large |
| Exam difficulty overall | Explains 11.3% of the variation in marks | Clear |
| Practice tests of failing and passing students | Failing students did 1.23 fewer (1.18 to 1.28) | Clear, but no proof that practice tests help |
| Internet access and failure | 1.6 percentage points lower | Not clear after correction |
| Private or public school | 0.3 marks (-0.1 to 0.6) | No clear difference; this does not prove equality |

With this many records even tiny differences can be clear, so the size matters more than the p-value. All of these are links in made-up data, not causes.

## 6. Predictive modelling

Linear regression estimates the mark and logistic regression the risk of failing. Both were compared with simple guesses and with smaller and larger models on the same records.

![Error of thirteen models for marks and failure on the same validation records](../outputs/comparison/figures/models.png)

Figure: errors of all models; further left is better. Ten inputs reach 9.43 marks and all 36 inputs 9.45, which is practically the same.

- **A curve was missed.** Adding squared inputs lowers the error to 9.21 marks, mainly because marks stop rising after about three weeks of preparation. This was found after the test had been used, so the better model has no test result and the saved model stays in use.
- **Category inputs are kept whole in the ten-input model.** The saved marks model splits some of them, which makes it harder to explain without making it better.

## 7. PCA analysis

Principal component analysis replaces related inputs with fewer combined ones. It helps when many inputs say the same thing. Here they do not: the first five components of 11 inputs hold only 60.8% of the variance, and holding 95% takes 10 of them. With five components the error of the marks model rises by 11.2%. PCA was therefore not used in the final models.

## 8. Bayesian analysis

The Bayesian logistic regression used 10,000 training records and the same 36 inputs as a classical model on the same records.

- **Same predictions.** The two risks differ by 0.05 percentage points on average and by 0.56 at most.
- **The sampler worked.** The largest R-hat is 1.006 (limit 1.01), with 0 divergences and at least 2,150 effective samples.
- **What it adds.** Each risk comes with an interval. For half of the students it is wider than 7.3 percentage points. For 15.4% it includes the alert limit, so the model alone cannot settle whether to alert.

![Distribution of the estimated risk for three synthetic students, with the alert limit](../outputs/bayesian/figures/student_risk.png)

Figure: how sure the model is about three synthetic students. The curves show doubt about the risk, not whether the student will pass.

The prior before seeing data was very wide and allowed unrealistic risks. With 10,000 records the data overrule it; in a small study it would need more care.

## 9. Cost-sensitive decisions

A model gives a risk. An alert also needs a view on costs. **These are assumptions, not money:** a missed failure costs 100 units and a false alert 15. An alert is then cheaper from a risk of 15 / 115 = 13.0%.

| On 18,173 records not used for this model | 50% limit | 13.0% limit |
|---|---|---|
| Failing students found | 56.1% | 90.2% |
| Failing students missed | 1,796 | 399 |
| Passing students alerted | 964 | 4,410 |
| Students alerted | 17.9% | 44.6% |

![Assumed cost for every alert limit, lowest near the limit from the cost formula](../outputs/decision/figures/cost_by_limit.png)

Figure: assumed cost of every alert limit, on the 6,036 validation records. The curve is flat near its lowest point, so the exact limit matters less than the assumed costs.

The lower limit is 45.4% cheaper under these costs, **but only if support always works and costs nothing extra.** It can cost more than the 50% limit if support rarely works or is expensive. In a planning calculation, support must add about 3.7 marks before the lower limit is better. Only 45.5% of its alerts go to students who fail.

## 10. Evaluation

Results of the two final models on the 6,039 test records:

| Measure | Result | Simple guess |
|---|---|---|
| Typical error of marks (RMSE) | 9.55 (9.36 to 9.73) | 15.80 |
| Variation in marks explained (R²) | 63.5% | 0% |
| Marks inside the 95% range | 94.6% | |
| Ranking of risks (ROC AUC) | 0.883 (0.875 to 0.893) | 0.5 |
| Average precision | 0.701 | 0.225 |
| Error of the risks (Brier score) | 0.110 | 0.174 |
| Accuracy at a 50% limit | 84.1% | 77.5% |

![Predicted and observed share of failing students on the test records](../outputs/models/figures/test_calibration.png)

Figure: predicted and observed risk. The points lie close to the line, so the risks are mostly right. High ones are slightly too high (calibration slope 0.94; 1 is perfect).

- **One estimate is uncertain.** The 95% range for one student is 37.2 marks wide.
- **15 estimates lie outside 0 to 100 marks,** because a straight line does not know the limits.
- **The calculations were repeated.** A second program, written in Python, calculated the main results again from the raw data. All values agreed.

## 11. Responsible use

An alert may only lead to a person offering support. It must never be used to punish, grade or reject a student.

![False alerts and missed failures by family income](../outputs/groups/figures/income.png)

Figure: mistakes by family income on the validation records.

- **Poorer students get more false alerts.** In this made-up file they fail more often, so more of them pass the alert limit. If groups fail at different rates, correct risks cannot give equal error rates (Chouldechova, 2017).
- **Deleting background inputs does not fix it.** The model without them is as good (ROC AUC 0.898), but passing students with low family income still get false alerts 10.9 percentage points more often than the others.
- **Small groups cannot be judged.** Rates were shown only for groups with at least 100 failing students, a published minimum (Collins et al., 2016). Unclear does not mean equal.

## 12. Limitations

- **The data are synthetic.** A model that finds the built-in formula again proves little.
- **The timing is not proven.** Five inputs, such as attendance and practice tests, may be known too late. Without them the ROC AUC falls from 0.898 to 0.820, so a real early warning could be clearly worse.
- **The test is internal** and used up. Nothing is known about other universities, courses or years.
- **The marks model breaks two assumptions:** the spread of the errors is uneven, and one input has a curved link.
- **The costs are invented.** Other costs give another limit.
- **No independent person has checked the work.** The checks were made together with it.

## 13. Future work

These are plans, not results.

- **Trial of support.** No trial has been run. The plan compares weekly practice tests with later support and needs 780 students to detect a gain of 3 marks. It follows the CONSORT statement (Hopewell et al., 2025).
- **Weekly records.** An early warning needs dated records. The methods were tried on simulated weeks with invented settings only, so their results say nothing about students.
- **Real data.** Before any use: ethical approval, inputs with dates, records of several courses, a new test on later terms, and a check of mistakes by group.
- **A better marks model** with squared inputs, tested on new records.

## 14. References

- Chouldechova, A. (2017). Fair prediction with disparate impact: A study of bias in recidivism prediction instruments. *Big Data, 5*(2), 153-163. https://doi.org/10.1089/big.2016.0047
- Collins, G. S., Ogundimu, E. O., & Altman, D. G. (2016). Sample size considerations for the external validation of a multivariable prognostic model: a resampling study. *Statistics in Medicine, 35*(2), 214-226. https://doi.org/10.1002/sim.6787
- Fatima, M. *Student Exam Performance & Success Dataset*. Kaggle. https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset
- Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm: Bayesian applied regression modeling via Stan*. https://mc-stan.org/rstanarm/
- Hopewell, S., et al. (2025). CONSORT 2025 statement: updated guideline for reporting randomised trials. *BMJ, 389*, e081123.
- R Core Team (2025). *R: A Language and Environment for Statistical Computing*. https://www.R-project.org/

## Appendix: evidence

Every result in this report was read from a saved file when the report was written. A test fails if a file or a number changes.

| Result | Based on | File |
|---|---|---|
| The file has 100,000 records and 44 columns. | Raw file | [data_quality/cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 40,248 undergraduate records are used. | Raw file | [data_quality/cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| Repeated records: 0. Repeated student numbers: 0. | Undergraduate records | [data_quality/cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 19,608 values are missing; 24,182 records are complete. | Undergraduate records | [data_quality/cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| 22.5% of the students fail, so the two results are not balanced. | Undergraduate records | [data_quality/cohort_summary.csv](../outputs/data_quality/cohort_summary.csv) |
| The prediction models learn from 28,173 records; 6,036 records are for validation. | Undergraduate records | [comparison/model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| 6,039 records are for the test. | Undergraduate records | [decision/run_manifest.csv](../outputs/decision/run_manifest.csv) |
| 18,173 training records were not used for the Bayesian model. | 28,173 training records | [decision/run_manifest.csv](../outputs/decision/run_manifest.csv) |
| 13 of 45 results are clear after correction for many tests. | Undergraduate or all records | [review/test_counts.csv](../outputs/review/test_counts.csv) |
| Exam difficulty explains 11.3% of the variation in marks (95% interval 10.7% to 11.8%). | Undergraduate records | [review/test_summary.csv](../outputs/review/test_summary.csv) |
| Marks in hard exams are 15.1 lower than in easy ones (interval 14.6 to 15.6). | Undergraduate records | [inference/posthoc.csv](../outputs/inference/posthoc.csv) |
| Failing students did 1.23 fewer practice tests on average (95% interval 1.18 to 1.28). | Undergraduate records | [review/test_summary.csv](../outputs/review/test_summary.csv) |
| With internet access the failure rate is 1.6 percentage points lower, but this is not clear after correction. | Undergraduate records | [review/test_summary.csv](../outputs/review/test_summary.csv) |
| Private and public schools differ by 0.3 marks (95% interval -0.1 to 0.6): no clear difference. | Undergraduate records | [review/test_summary.csv](../outputs/review/test_summary.csv) |
| The typical error (RMSE) is 9.55 marks. | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| The 95% interval of the RMSE is 9.36 to 9.73 marks. | 6,039 test records, scored once | [models/test_uncertainty.csv](../outputs/models/test_uncertainty.csv) |
| The model explains 63.5% of the variation (R²). | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| 94.6% of the marks fall inside the 95% range. | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| The 95% range for one student is 37.2 marks wide. | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| Guessing the average mark gives an RMSE of 15.80 marks. | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| 15 estimates lie outside 0 to 100 marks. | 6,039 test records, scored once | [models/test_regression.csv](../outputs/models/test_regression.csv) |
| The 95% interval of the ROC AUC is 0.875 to 0.893. | 6,039 test records, scored once | [models/test_uncertainty.csv](../outputs/models/test_uncertainty.csv) |
| PR AUC (average precision) is 0.701; chance would give 0.225. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| Accuracy is 84.1% at a 50% limit; balanced accuracy is 72.5%. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| Saying that everyone passes already gives 77.5% accuracy. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| At a 50% limit the model finds 51.4% of failing students (recall) and clears 93.7% of passing ones (specificity). | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| The Brier score is 0.110. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| Using only the failure rate gives a Brier score of 0.174. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| The calibration slope is 0.94; 1 would be perfect. High risks are slightly too high and low ones slightly too low. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| The ROC AUC is 0.883. | 6,039 test records, scored once | [models/test_classification.csv](../outputs/models/test_classification.csv) |
| Ten whole inputs estimate marks with an error of 9.43 marks. | 6,036 validation records | [comparison/model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| All 36 inputs give an error of 9.45 marks. | 6,036 validation records | [comparison/model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| With squared inputs the error is 9.21 marks. | 6,036 validation records | [comparison/model_comparison.csv](../outputs/comparison/model_comparison.csv) |
| Five components make the marks model 11.2% worse on validation records. | 6,036 validation records | [pca/comparison_summary.csv](../outputs/pca/comparison_summary.csv) |
| Bayesian and classical risks differ by 0.05 percentage points on average, 0.56 at most. | 6,036 validation records and 18,173 training records not used for this model | [bayesian/comparison.csv](../outputs/bayesian/comparison.csv) |
| Alerting from a 13.0% risk finds 90.2% of failing students and alerts 44.6% of all. | 18,173 training records not used for this model | [decision/primary_policies.csv](../outputs/decision/primary_policies.csv) |
| On the same records, a 50% limit finds 56.1% of failing students and alerts 17.9% of all. | 18,173 training records not used for this model | [decision/primary_policies.csv](../outputs/decision/primary_policies.csv) |
| Under the assumed costs it is 45.4% cheaper than a 50% limit. | 18,173 training records not used for this model | [decision/comparisons.csv](../outputs/decision/comparisons.csv) |
| Support must add about 3.7 marks before this limit beats a 50% limit. | Planning calculation | [experiment/gain_needed.csv](../outputs/experiment/gain_needed.csv) |
| The first five of 11 components hold 60.8% of the variance. | 28,173 training records | [pca/variance_explained.csv](../outputs/pca/variance_explained.csv) |
| Holding 95% of the variance takes 10 of 11 components. | 28,173 training records | [pca/comparison_summary.csv](../outputs/pca/comparison_summary.csv) |
| The largest R-hat is 1.006; the limit set in advance was 1.01. | 10,000 training records | [bayesian/convergence.csv](../outputs/bayesian/convergence.csv) |
| The sampler had 0 divergences; the smallest effective sample size is 2,150. | 10,000 training records | [bayesian/convergence.csv](../outputs/bayesian/convergence.csv) |
| For half of the students the 95% interval of the risk is wider than 7.3 percentage points; for 15.4% of them the interval includes the alert limit. | 6,036 validation records | [bayesian/risk_spread.csv](../outputs/bayesian/risk_spread.csv) |
| At the 13.0% limit 399 failing students are missed and 4,410 passing students get an alert. | 18,173 training records not used for this model | [decision/primary_policies.csv](../outputs/decision/primary_policies.csv) |
| At a 50% limit 1,796 failing students are missed and 964 passing students get an alert. | 18,173 training records not used for this model | [decision/primary_policies.csv](../outputs/decision/primary_policies.csv) |
| 45.5% of the alerts at the 13.0% limit go to students who fail. | 18,173 training records not used for this model | [decision/primary_policies.csv](../outputs/decision/primary_policies.csv) |
| 37.9% of passing students with low family income get a false alert. | 6,036 validation records | [groups/group_rates.csv](../outputs/groups/group_rates.csv) |
| With high family income it is 20.5%. | 6,036 validation records | [groups/group_rates.csv](../outputs/groups/group_rates.csv) |
| Without background inputs the ROC AUC is still 0.898. | 6,036 validation records | [groups/fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |
| Without background inputs, passing students with low family income still get false alerts 10.9 percentage points more often than the others. | 6,036 validation records | [groups/fewer_inputs_gaps.csv](../outputs/groups/fewer_inputs_gaps.csv) |
| Without five inputs of doubtful timing the ROC AUC falls to 0.820. | 6,036 validation records | [groups/fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |
| With all inputs the ROC AUC on the same records is 0.898. | 6,036 validation records | [groups/fewer_inputs.csv](../outputs/groups/fewer_inputs.csv) |
| A trial would need 780 students to detect a gain of 3 marks. | Planning calculation | [experiment/recommended_design.csv](../outputs/experiment/recommended_design.csv) |
