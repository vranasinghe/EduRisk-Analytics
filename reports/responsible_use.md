# Responsible use and limits

Written by `R/groups_reporting.R` from saved results. **All student records are synthetic.** Nothing here describes real students.

## What this project is for

This is an educational and research prototype. It shows how risks could be estimated and how a **person** could use them to offer help.

It must never be used to punish, grade, rank, reject or exclude a student, and never without a person who decides.

## Main answers

- **The model gives more false alerts to students from poorer families.** 38% of passing students with low family income get an alert, against 20% with high income. The gap also appears on the 18,173 other records.
- **Leaving out background information does not remove this gap.** In a model without it, low-income students still get false alerts about 11 points more often than all others. The model is just as accurate.
- **The model depends on inputs whose timing is doubtful.** Without five of them its error rises by 26%.
- **This check does not show that the model is fair.** A good overall score does not show it either.

## Errors by group

Nine characteristics were checked with rules fixed [before the results](../docs/GROUP_CHECK_PLAN.md). The model is the Bayesian one that the app uses, with an alert from a risk of 13.0%. Rates are shown only for groups with at least 100 failing and 100 passing students. For failing students, 100 is a [published minimum](https://pmc.ncbi.nlm.nih.gov/articles/PMC4738418/), and 200 would be better; the same number was used for passing students.

![Mistakes by family income](../outputs/groups/figures/income.png)

| Family income | Students | Really fail | Get an alert | False alerts among passing students | Expected if every risk were right | Missed among failing students |
|---|---|---|---|---|---|---|
| Low | 1,235 | 28.5% | 53.8% | 37.9% | 38.3% | 6.5% |
| Lower-Middle | 1,528 | 23.6% | 48.3% | 35.0% | 33.1% | 8.6% |
| Middle | 1,815 | 21.0% | 39.6% | 26.2% | 26.8% | 9.7% |
| Upper-Middle | 870 | 18.3% | 35.1% | 23.5% | 24.9% | 13.2% |
| High | 588 | 17.7% | 32.1% | 20.5% | 21.4% | 13.5% |

**Why?** Records with low income fail more often in this made-up data (28.5% against 17.7%), so their estimated risks are higher and more of them pass the alert limit. The risks themselves are about right in both groups. If groups fail at different rates, a model with correct risks [cannot also have equal error rates](https://arxiv.org/abs/1703.00056). Which kind of equality matters is a decision for people, not for the model.

**What it means.** An offer of help does little harm if it is wrong. A penalty or a label would hit passing students from poorer families almost twice as often.

![Differences between groups](../outputs/groups/figures/gaps.png)

| Result | Comparisons | What was found |
|---|---|---|
| Clear gap | 5 | 4 for family income (false alerts), all confirmed on the other records; 1 for age (level of risk), not confirmed |
| Gap of unclear size | 1 | Middle income, false alerts; not confirmed |
| No large gap | 32 | The whole interval is below the gap that matters |
| Unclear | 28 | Too uncertain to say. **Unclear does not mean equal** |

- **Age:** students of 14 to 17 failed 3.3 points less often than estimated, compared with older ones. On the other records the difference was 0.7 points and its interval includes zero.
- **Too few students for any statement:** Gender: Other (120 students); Education of the parents: Doctorate (308 students); Education of the parents: Not recorded (358 students); Own device: None (171 students). This is a gap in the evidence, not a sign of equal treatment.
- **Seen only on the other, larger set of records:** Age: 14 to 17, false alerts, +2.7 points; Place of living: Rural, false alerts, +4.8 points; Private tuition: No, wrong level of risk, +2.1 points. These gaps are not confirmed, because the main check did not show them.
- Combinations, such as gender and income together, were not checked.
- **Marks:** the average error of the marks model is at most 1.0 marks in every group, and 93% to 96% of the marks lie inside the 95% range. This was only described, not tested.

## Background information

Gender, age, school, family income, parents' education, place of living, internet, own device and private tuition are sensitive. Most students cannot change them.

| Classical failure model | Inputs | Log-loss | ROC AUC | Failing students found | Students alerted |
|---|---|---|---|---|---|
| All 36 inputs | 36 | 0.324 | 0.898 | 91.2% | 44.3% |
| Without the 9 background inputs | 27 | 0.324 | 0.898 | 91.7% | 44.2% |
| Without 5 inputs of doubtful timing | 31 | 0.408 | 0.820 | 89.0% | 55.4% |

Without the background inputs the model is equally good. A real system should therefore not collect them for the prediction. But the gap in false alerts between low-income and other students hardly changes (+10.9 against +11.1 points), because other inputs carry the same information. **Deleting a sensitive column does not make a model fair.** Background data are still needed to check for such gaps.

The saved models keep all inputs, because only they have a test result.

## Leaks and timing

- **No sign of a leak among the 36 inputs.** Used alone, the strongest one (previous exam score) reaches a ROC AUC of 0.74. The number of correct exam answers, which is never an input, reaches 0.99, so this search can find a leak.
- **The timing is not proven.** The data have no dates. Nobody can say when attendance, assignments, practice tests, preparation days or exam difficulty were known.
- Without these five inputs the log-loss rises by 26% and the ROC AUC falls from 0.90 to 0.82. A real early warning could therefore be clearly worse than the results shown here.

## Made-up data

A program drew every value and calculated the marks with a formula. A model that finds this formula again proves little. The gap by income also comes from that program and says nothing about real families. See the [data card](../docs/data_card.md).

## Who is in the data

- Only undergraduate records are used.
- 23,092 of them have an age of 14 to 17, which is not realistic.
- Every record has an exam mark. In real data, students who leave before the exam would be missing from such a file, although they may need help most.
- Missing values were removed at random by the program. Real gaps are rarely random.

## Are the risks right?

On average yes, but high risks are slightly too high (calibration slope 0.94 on validation and 0.92 on the other records; 1 is ideal). In a course where more or fewer students fail, the risks would be wrong until they are adjusted.

## How sure is the model?

For half of the students, the 95% range of the risk is wider than 7.3 percentage points. For 15% of them the range includes the alert limit, so the data do not settle whether to alert. The range covers only the uncertainty inside this model, not the made-up data or another university.

## Other students

The models were never checked on other data. All parts come from one file and one program. Nothing is known about other universities, countries, courses or years.

## Risks of automatic decisions

| Risk | Rule for any use |
|---|---|
| A person simply follows the number | A trained person looks at every case and may ignore the alert. The reason is written down |
| A student is labelled as weak | An alert leads only to an offer of help. The student sees it, can correct the data and can say no |
| Wrong alerts hit some groups more often | Error rates by group are checked every term. Alerts never lead to a disadvantage |
| Students are missed | Help stays open to everyone, with or without an alert |
| Data are used for something else | The risk is not used for grades, admission, scholarships, discipline or staff ratings, and is deleted after the course |
| The model becomes outdated | The model is checked after every exam and switched off if a limit is broken |

Laws can apply too. For example, the European Union lists some systems that [assess students](https://ai-act-service-desk.ec.europa.eu/en/education-and-vocational-training) as high-risk. This is a hint, not legal advice.

## Before any real use

None of these steps has been done.

| Step | What must happen | Passed if |
|---|---|---|
| 1 | Permission from the ethics committee and the data protection officer; students are informed | Written approval |
| 2 | Fix the day of the prediction and use only values known by then, with dates | Every input has a date before the prediction day |
| 3 | Collect real records from several courses and years, including students who leave | At least 100 failing and 100 passing students in every group that is judged: about 445 students per group if 22% fail |
| 4 | Fit the model again and test it once on later terms and on another university | It is better than a simple rule with earlier marks, and its risks are right |
| 5 | Compare error rates between groups | No gap that the ethics committee calls unacceptable. That limit is set before the test |
| 6 | Test the help itself in a randomised trial | Marks or pass rates improve. The [plan](trial_protocol.md) needs about 780 students |
| 7 | Start small, with human review, complaints and a way to switch it off | Limits for errors and complaints hold in every term |

Small groups need very large studies. The smallest group here is 2% of all students, so about 22,000 students would be needed before anything could be said about it.

## All groups

Validation records. "Too few" means fewer than 100 failing or 100 passing students.

| Characteristic | Group | Students | Failing | Missed failures | False alerts | Observed minus estimated risk (points) |
|---|---|---|---|---|---|---|
| Gender | Female | 2,926 | 660 | 10.0% | 29.3% | +0.5 |
| Gender | Male | 2,990 | 668 | 8.7% | 30.1% | -0.4 |
| Gender | Other | 120 | too few | too few | too few | too few |
| Age | 14 to 17 | 3,492 | 744 | 8.2% | 30.4% | -1.3 |
| Age | 18 to 20 | 2,544 | 613 | 10.6% | 28.4% | +2.0 |
| School type | Charter | 616 | 145 | 11.7% | 28.9% | +1.8 |
| School type | Private | 2,112 | 457 | 8.3% | 31.1% | -0.5 |
| School type | Public | 3,308 | 755 | 9.4% | 28.7% | +0.1 |
| Family income | High | 588 | 104 | 13.5% | 20.5% | +1.2 |
| Family income | Low | 1,235 | 352 | 6.5% | 37.9% | +0.4 |
| Family income | Lower-Middle | 1,528 | 361 | 8.6% | 35.0% | -2.1 |
| Family income | Middle | 1,815 | 381 | 9.7% | 26.2% | +0.5 |
| Family income | Upper-Middle | 870 | 159 | 13.2% | 23.5% | +2.0 |
| Education of the parents | Associate | 1,136 | 236 | 7.6% | 28.8% | -0.9 |
| Education of the parents | Bachelor | 1,712 | 412 | 10.9% | 29.6% | +1.5 |
| Education of the parents | Doctorate | 308 | too few | too few | too few | too few |
| Education of the parents | High School | 1,665 | 361 | 8.0% | 31.5% | -1.0 |
| Education of the parents | Master | 857 | 202 | 10.9% | 28.4% | +1.1 |
| Education of the parents | Not recorded | 358 | too few | too few | too few | too few |
| Place of living | Rural | 1,264 | 321 | 8.4% | 29.9% | +1.0 |
| Place of living | Suburban | 2,107 | 473 | 9.7% | 29.2% | +0.7 |
| Place of living | Urban | 2,665 | 563 | 9.4% | 29.7% | -0.8 |
| Internet access | No | 526 | 126 | 9.5% | 32.2% | +0.6 |
| Internet access | Yes | 5,510 | 1,231 | 9.3% | 29.3% | +0.0 |
| Own device | Dedicated | 4,274 | 954 | 9.7% | 28.5% | +0.5 |
| Own device | None | 171 | too few | too few | too few | too few |
| Own device | Shared | 1,591 | 353 | 7.9% | 32.0% | -1.1 |
| Private tuition | No | 4,208 | 954 | 10.0% | 29.6% | +0.3 |
| Private tuition | Yes | 1,828 | 403 | 7.7% | 29.6% | -0.3 |

All intervals and comparisons: [group_gaps.csv](../outputs/groups/group_gaps.csv). These validation records were used before to compare models and alert limits, so small differences mean little.
