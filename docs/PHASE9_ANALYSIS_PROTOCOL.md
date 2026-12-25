# Phase 9 cost-policy protocol — frozen before any policy is evaluated

Phase number follows docs/MASTER_SPEC.md (Phase 9, decision theory and policy; Academic Task 8, audit items A07 and A16). The user authorized this phase on 25 December 2026. Experimental design, time series, Shiny and the final report are not authorized by it.

## Questions
1. Does a cut-off based on the costs give a lower illustrative cost than the usual 0.50 cut-off?
2. Does choosing the cut-off from data (lowest cost or Youden) beat the one from the formula?
3. Do Bayesian and classical failure probabilities lead to different costs?
4. How much do the answers depend on the assumed costs, on how well help works, and on how many students can be helped?

## What was already known
This is not a blind study. Phase 4 test results at the 0.50 cut-off are published in this project (661 missed failures, 297 false alerts), as are its test curves. Phase 8 found practically equal prediction by the Bayesian and classical models and a calibration slope near 0.94 for the 36-variable models. Validation was used in Phases 4, 7 and 8. Conclusions are exploratory, internal and about synthetic data.

## Costs (simulated assumptions, not money saved or spent)
- Missed failure: the student fails and no alert was given. 100 units.
- Unnecessary alert: the student passes and an alert was given. 15 units.
- Correct decisions cost 0. This treats help for a failing student as free and fully effective. Both parts are tested below.
The event is Fail. Alert when P(Fail) is at or above the cut-off. The formula cut-off is 15 / (100 + 15) = 0.1304348, which equals P(Pass) at or below 0.8695652.

## Probability sources
- bayes: posterior mean P(Fail) from the Phase 8 36-variable model with the weak prior, fitted to 10,000 training records. Primary. This is the only source called Bayesian.
- classical: matched logistic regression on the same 10,000 records and variables.
- phase4: the frozen Phase 4 classifier with its frozen calibration, fitted to all 28,173 training records. Used only in the secondary evaluation.
No model is fitted or recalibrated in this phase.

## Policies
- default_050: alert at 0.50.
- youden: cut-off with the largest recall + specificity - 1 on validation.
- min_cost: cut-off with the lowest total cost on validation.
- analytic: the formula cut-off. With the bayes source this is the Bayesian expected-loss decision: the loss is linear in the probability, so minimising the posterior expected loss is the same as comparing the posterior mean with the cut-off.
- alert_all and alert_none: reference points.
- capacity: alert the k students with the highest risk, for k = 5%, 10%, 20%, 30% and 40% of students, but never below the formula cut-off.
Data-chosen cut-offs come from the grid 0.01 to 0.99 in steps of 0.01, separately for each source, using validation only. Ties go to the lowest cut-off, which misses fewer failures. A bootstrap of validation (1,000 resamples) shows how stable each chosen cut-off is.

## Evaluation
Primary: the 18,173 unused training records from Phase 8. The bayes and classical models never saw them and no cut-off is chosen on them. All cut-offs are written to a file and hashed before this set is scored.
Secondary: the Phase 4 test partition, which was already used once in Phase 4 and is not a fresh test. After the cut-offs are locked, the phase4 policies are applied once to the predictions that Phase 4 saved. The result is stored with a receipt; later runs reuse it, and a changed cut-off stops the run. It is reported as a repeat on re-used data. It cannot change any policy or conclusion rule.

For each policy: alerts, alert share, failing students caught (recall), missed failures, false alerts, precision, total cost and cost per 1,000 students, with 95% percentile bootstrap intervals (1,000 resamples of records, fixed models and cut-offs) for recall and cost per 1,000.

## Comparisons and rule
Difference in cost per 1,000 students with a paired bootstrap interval. A policy is "lower cost" if the relative change is at or below -2% and the interval is entirely below 0; "higher cost" if it is at or above +2% and the interval is entirely above 0; otherwise "no clear difference". The 2% margin is a judgement made in advance.
- Primary: analytic against default_050 (bayes).
- min_cost against analytic, youden against analytic, analytic against alert_all (bayes).
- bayes against classical, both with analytic.
Intervals are marginal and not adjusted for multiple comparisons.

## Checks and sensitivity (primary set, bayes source)
- Calibration near the cut-off: observed failing share, with 95% Wilson intervals, in risk bands with edges 0, 0.05, 0.10, cut-off, 0.16, 0.25, 0.50 and 1. The formula cut-off is supported if students just below it fail less often than 13.04% and students just above it fail more often.
- Cost implied by the probabilities against cost observed.
- Share of students whose 95% credible interval for risk contains the cut-off, meaning the alert decision is uncertain.
- Missed-failure cost of 30, 50, 100, 200 and 500 with false alerts at 15: matching formula cut-off, compared with 0.50, with alerting everyone and with keeping 0.1304.
- Help that prevents only 75%, 50% or 25% of the missed-failure cost: the cut-off becomes 15 / (15 + 100 x effectiveness).
- Every alert costs 15, including alerts to failing students: the cut-off becomes 15 / 100.
These are descriptive. They do not replace the main result.

## Not done here
No real saving, benefit or effect of tutoring is estimated: no student in these data was ever alerted or helped. Whether alerts fall evenly across student groups is not tested. When each variable was measured is unknown, so no early-warning claim follows. The frozen Phase 4 and Phase 8 models are not changed.
