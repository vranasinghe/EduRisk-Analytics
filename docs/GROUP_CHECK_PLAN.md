# Plan for the check of student groups

Written before any error rate by group was calculated. Its hash is stored in `outputs/groups/plan_freeze.csv`; the step `groups` stops if this file or its settings change.

## Questions

1. Does the failure model make more mistakes for some groups of students than for others?
2. Does the model need background information, such as gender or family income?
3. How much does it depend on inputs whose timing is doubtful, and does any input look like a leak?

## What was already known

This is not a blind study. The overall results of all models were known. The share of failing students in each group was known from the tables of all records, and the group sizes on validation records were counted before this plan was written. Error rates by group were not known.

## Records and model

The main check uses the 6,036 validation records. The model is the Bayesian model with 36 inputs, because the app and the alert limit use it. An alert is given at a risk of 13.0% or more. A gap is checked again on the 18,173 training records that this model did not use. **The 6,039 test records are removed before any calculation.**

## Groups

Gender, age (14 to 17, 18 to 20), school type, family income, education of the parents, place of living, internet access, own device, and private tuition. "Not recorded" is a group of its own. No other groups and no combinations are tried.

## Smallest group

Rates are shown only if a group has **at least 100 failing and 100 passing students**. This is a common rule of thumb for checking a prediction model; more is better. For smaller groups only the size is shown. They are not called a finding, and they are not joined with other groups to reach 100.

## Measures

Each group is compared with all other students.

| Measure | Meaning | Gap that matters |
|---|---|---|
| Missed failures | Share of failing students without an alert | 5 percentage points |
| False alerts | Share of passing students with an alert | 5 percentage points |
| Wrong level | Observed share of failing students minus the average estimated risk | 3 percentage points |

If a characteristic has only two groups, one comparison is made, because the second would be its mirror image. Differences of shares have Newcombe intervals, the third measure has a normal interval, all 95%. The p-values are corrected with Holm's method over all comparisons on validation records.

## Words used for the results

| Result | Words |
|---|---|
| Corrected p below 0.05, difference at least as large as the gap that matters | Clear gap |
| Corrected p below 0.05, difference smaller, interval reaches the gap that matters | Gap of unclear size |
| Corrected p below 0.05, whole interval below the gap that matters | Small gap |
| Otherwise, whole interval below the gap that matters | No large gap |
| Otherwise | Unclear |

"Unclear" never means "equal". A gap is called confirmed only if the interval on the unused training records also excludes zero in the same direction.

Groups that fail more often also have higher estimated risks. Then missed failures and false alerts differ even if every risk is right. The report therefore also shows the error rates that would be expected if every estimated risk were exactly right.

## Background information and timing

The classical failure model is fitted again on the training records and in the five saved folds, once without the nine background inputs and once without five inputs whose timing is most doubtful (attendance, completed assignments, practice tests, preparation days, exam difficulty). The change in log-loss is judged with the 1% rule of the model comparison. **The saved models stay in use whatever the result.**

## Search for leaks

Each input is used alone to predict failure. An input with a ROC AUC of 0.80 or more on validation records is looked at more closely. The number of correct exam answers, which is never an input, shows whether this search can find a leak.

## Marks

For the marks model, the average error and the share of marks inside the 95% range are described for groups with at least 100 students. There is no test and no verdict.

## What this check cannot show

The records are synthetic. A gap or its absence says nothing about real students and does not make the model fair.
