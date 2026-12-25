# Time-series proposal (Task 9)

**No time series can be computed from the project data.** This report plans the weekly data that would be needed and shows the methods on a **SIMULATED** panel with invented settings. No simulated number describes real students or the project records.

## Result

- The project data have 100,000 rows for 100,000 different students: one record each. No column holds a date, week or semester.
- `exam_preparation_days` is a length of time, not a point in time. Sorting by it compares different students; it does not follow anyone over time.
- The plan below needs four small tables: students, calendar, weekly and outcomes.
- A warning before the mid-term works only for large, steady falls. In the best case, with weekly ups and downs of 2 hours (SD), a careful rule flags 26% of students who lose 0.5 hours every week, and 63% of those who lose 1 hour every week, by the end of week 7.
- In the simulation, weekly records raise the AUC by about 0.03 to 0.04 over the previous score alone. This size comes from the invented settings.

## Data to collect

| Table | Field | Known | Empty allowed | Meaning |
|---|---|---|---|---|
| students | student_code | enrolment | no | Code that replaces the name; same code in every table |
| students | semester | enrolment | no | Running number of the semester, in time order |
| students | previous_score | enrolment | no | Last exam score before the semester |
| students | consent | enrolment | no | 1 = agreed to weekly records; others are not stored |
| calendar | semester | before the semester | no | Running number of the semester |
| calendar | week | before the semester | no | Teaching week |
| calendar | week_start | before the semester | no | Monday of that week |
| calendar | event | before the semester | no | What makes this week special |
| weekly | student_code | weekly | no | Links to the students table |
| weekly | semester | weekly | no | Links to the calendar |
| weekly | week | weekly | no | Teaching week |
| weekly | recorded_on | weekly | no | Day the record was closed; must be after the week starts |
| weekly | study_hours | end of week | yes | Self-study hours that week; empty = not reported, never 0 |
| weekly | sessions_held | end of week | no | Classes held for this student |
| weekly | sessions_attended | end of week | yes | Classes attended; cannot exceed classes held |
| outcomes | student_code | end of semester | no | Links to the students table |
| outcomes | semester | end of semester | no | Running number of the semester |
| outcomes | withdrawn_week | when it happens | yes | Last week with records; empty = stayed to the end |
| outcomes | final_mark | after the final exam | yes | Final mark; empty = withdrew |

Rules:

- Record each week when it ends. Never fill in past weeks from memory at the end of the semester.
- Leave a missing report empty. Never turn it into 0: a student who forgot to report is not a student who did not study.
- Record the date of each entry, so that a model for week 4 can only see what was known in week 4.
- Keep the calendar with deadlines, revision weeks and holidays. Without it, a holiday looks like a falling trend.
- Store codes, not names, and only for students who gave consent. Students can leave the study without giving a reason. Ethics approval is needed first.
- `ts_validate()` in `R/13_timeseries_proposal.R` checks all of these tables: types, ranges, one record per student and week, links, time order, and no records after withdrawal.

## Which method answers which question

| Question | Method | Compare with |
|---|---|---|
| Do study hours climb or decay? | Mixed model: own level and trend per student, linked weekly errors | Ordinary regression |
| Do later semesters differ? | Change per semester in the same model | No change |
| Which weeks peak? | Regression on calendar weeks, forecast for the next semester | Flat average |
| Who may not pass, week by week? | One logistic model per week, using only earlier weeks | Previous score alone |
| Who may leave? | Weekly logistic model with last week's hours | Same risk for everyone |
| Is this one student falling? | Slope test with a limit for the whole semester | 5% test every week |

Classical seasonal models (for example ARIMA) need one long series. Here there are many short series of 14 weeks, so mixed models fit better. "Seasonal" means the academic calendar here.

## SIMULATED demonstration

6 semesters of 14 weeks with 300 new students each: 23,824 weekly records. The settings were fixed before anything was run.

### 1. Trend

The mixed model gets back the values that were put in:

| Quantity | Put in | Estimate | 95% interval |
|---|---|---|---|
| Change per week | -0.10 | -0.10 | -0.11 to -0.09 |
| Change per semester | -0.10 | -0.10 | -0.16 to -0.04 |
| Revision weeks | 2.50 | 2.44 | 2.37 to 2.50 |
| Deadline weeks | 1.50 | 1.50 | 1.44 to 1.56 |
| Holiday week | -3.00 | -2.92 | -3.01 to -2.84 |
| SD of students' levels | 2.00 | 1.99 | - |
| SD of students' trends | 0.15 | 0.15 | - |
| SD of weekly noise | 2.00 | 1.99 | - |
| Correlation with the week before | 0.40 | 0.40 | - |

On 200 fresh panels of 150 students, its 95% intervals contained the true weekly trend 94.5% of the time. The accepted range was 90% to 99%, so it passes. 1 of the 200 fits did not converge and is left out.
Ordinary regression reached only 88.4%. Its average estimate was -0.089 instead of -0.100, mainly because students with few hours leave, which lifts the average of those who stay.

### 2. Calendar pattern and demand

![Forecast and simulated weekly study hours in the last semester](../outputs/timeseries/figures/demand_forecast.png)

The calendar model missed the last semester by 0.24 hours per week on average; a flat average missed it by 1.10. The flat average is an easy opponent, and the simulated calendar effects are the same every semester. Real ones change.

### 3. Early warning by week

![AUC by week of prediction](../outputs/timeseries/figures/early_warning_by_week.png)

The event is failing the exam or leaving later. Models are fitted on semesters 1 to 4 and tested on semesters 5 and 6.

| Week | Students | Previous score only | With weekly records | Average gain, 200 panels | SD of the gain |
|---|---|---|---|---|---|
|  2 | 600 | 0.676 | 0.709 | 0.033 | 0.018 |
|  4 | 585 | 0.683 | 0.713 | 0.039 | 0.018 |
|  7 | 567 | 0.703 | 0.736 | 0.041 | 0.020 |
| 10 | 554 | 0.709 | 0.740 | 0.042 | 0.021 |
| 13 | 534 | 0.756 | 0.765 | 0.035 | 0.018 |

- The gain changes a lot from panel to panel, so the difference between two weeks in one panel means little. The check with 200 panels was added after the first results were seen; it is not in the frozen protocol.
- Both lines rise partly because the group changes: students who leave drop out of it.
- Using weeks that have not happened yet gives a better-looking result for week 4: 0.723 instead of 0.697 on average (0.721 instead of 0.713 in the main panel). This is the mistake to avoid.
- How early real failures can be seen depends on real data. The link between hours and marks was invented here.

### 4. Leaving

19,388 student-weeks, 189 students who left. The model gets back the values that were put in.

| Quantity | Put in | Estimate | 95% interval |
|---|---|---|---|
| Log-odds of leaving at average hours | -5.00 | -5.02 | -5.22 to -4.83 |
| Change per extra hour last week | -0.25 | -0.26 | -0.31 to -0.22 |

### 5. One student's falling trend

![Share of students flagged by week](../outputs/timeseries/figures/trend_flags.png)

Students flagged by the end of week 7, with false alarms limited to 10% over the semester:

| Weekly ups and downs (SD) | Loses 0.25 h a week | Loses 0.5 h a week | Loses 1 h a week |
|---|---|---|---|
| 1 h | 26% | 63% | 99% |
| 2 h | 13% | 26% | 63% |
| 3 h | 10% | 16% | 37% |

- A 5% test repeated every week wrongly flags 20% of students with no fall by week 14. A limit for the whole semester is needed.
- This is a best case: the noise is known, calendar effects are removed and the fall starts in week 1. Real flags would come later. Week 7 is one week before the mid-term.
- Use a flag to start a talk with the student, never as a decision.

### 6. Students needed for the average trend

| Margin (hours per week, 95%) | Students |
|---|---|
| within 0.05 | 96 |
| within 0.02 | 600 |

These are students with complete records and assume the invented spread. An early-warning model needs more: it depends on how many students fail or leave.

## How to start

1. Get ethics approval and consent, and agree on the calendar.
2. Pilot one course for one semester. Check how many reports are missing and how large the weekly ups and downs are.
3. Replace the invented settings with the pilot values and recalculate sections 5 and 6.
4. Collect at least two more semesters: fit on earlier ones, test on the latest.
5. Compare every weekly model with the previous score alone. Use it only if it is clearly better.

A public dataset could be used for practice: the Open University Learning Analytics dataset has 32,593 students in 22 course runs, with records of clicks in the online learning system (CC-BY 4.0). Check its time resolution first; the full paper could not be opened here.

## Limits

- All demonstrations use the same invented process that the models assume. They show that the methods run and what goes wrong, not that they would work on real students.
- Missing reports are random in the simulation. Real students who struggle may report less, which would bias the results.
- A falling trend that comes before a fail does not show that the fall caused it.
- The simulation has no chance differences between semesters. Real semesters differ, so six may be too few to show a slow drift.

## Files and references

- Protocol, frozen first: `docs/PHASE10_TIMESERIES_PROTOCOL.md`. Settings and schema: `config/timeseries_settings.csv`, `config/timeseries_weekly_schema.csv`.
- Simulated panel (file names start with SIMULATED), tables and figures: `outputs/timeseries`.
- Kuzilek, J., Hlosta, M., & Zdrahal, Z. (2017). Open University Learning Analytics dataset. Scientific Data, 4, 170171. https://doi.org/10.1038/sdata.2017.171
- Laird, N. M., & Ware, J. H. (1982). Random-effects models for longitudinal data. Biometrics, 38(4), 963-974. https://doi.org/10.2307/2529876
- van Houwelingen, H. C. (2007). Dynamic prediction by landmarking in event history analysis. Scandinavian Journal of Statistics, 34(1), 70-85. https://doi.org/10.1111/j.1467-9469.2006.00529.x
