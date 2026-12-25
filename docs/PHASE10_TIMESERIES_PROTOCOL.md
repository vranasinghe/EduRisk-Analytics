# Time-series protocol — frozen before any panel is simulated

Phase number follows docs/MASTER_SPEC.md (Phase 10, time-series half; Academic Task 9, audit item A25). The user authorized it on 25 December 2026. Shiny and the final report are not part of this work.

## Starting point
The project data hold 100,000 rows for 100,000 different students: one record each. No column holds a date, week or semester. **No time series can be computed from them.** Rows are not in time order, so sorting them does not create one. `exam_preparation_days` is a length of time, not a point in time; the last chart in SM_Project.R is a comparison between different students.

This phase therefore delivers a plan: which weekly data to collect, which models to use, and a **SIMULATED** demonstration that the methods run and where they fail. The simulation settings are invented. No record from the project data is used to make the panel, and no simulated number describes real or project students.

## Weekly data plan
Four tables, defined in config/timeseries_weekly_schema.csv: students, calendar, weekly, outcomes. A validator checks fields, types, ranges, unique student-week keys, links between tables, time order, and no records after withdrawal. A missing report stays empty and is never turned into 0.

## Simulated panel
Six semesters of 14 weeks, 300 new students each. Weekly study hours = 8, minus 0.1 per semester, minus 0.1 per week, plus the student's own level (SD 2) and own trend (SD 0.15 per week), calendar effects (revision weeks 7, 8, 13, 14: +2.5; deadline weeks 4, 11: +1.5; one holiday week, 6 or 10: -3), and weekly noise (SD 2, correlation 0.4 with the week before), never below 0. Attendance, 5% missing reports, withdrawal and the final mark depend on these values as listed in the settings file.

## Demonstrations
1. **Trend:** mixed model with a random level and trend per student and correlated weekly errors (Laird & Ware, 1982). Does it recover the values that were put in? 200 fresh panels of 150 students: share of 95% intervals that contain the true weekly trend, for the mixed model and for ordinary regression that treats all rows as independent. The mixed model is accepted if its share is between 0.90 and 0.99.
2. **Calendar pattern and demand:** weekly averages with calendar effects and a change per semester, fitted on semesters 1 to 5 and used to forecast semester 6. Compared with a flat forecast (the overall average) by mean absolute error.
3. **Early warning by week:** in each week from 2 to 13, predict who will not pass (fails or withdraws later) among students still enrolled, using only what is known by then: previous score, average hours, trend in hours and attendance so far. This follows the landmark idea of van Houwelingen (2007). Models are fitted on semesters 1 to 4 and tested on semesters 5 and 6, never on a random split. Compared with the previous score alone, using AUC and log-loss. One wrong version, which uses all 14 weeks to "predict" in week 4, shows how future data inflate results.
4. **Withdrawal:** weekly logistic model for leaving, given last week's hours.
5. **One student's falling trend:** slide 34 says a falling trend can be flagged weeks before the mid-term in week 8. For steady falls of 0.25, 0.5 and 1 hour per week from week 1 and weekly noise of SD 1, 2 and 3: chance of a flag by week 7. Two rules: a 5% test every week from week 4, and a stricter limit that keeps false alarms at 10% over the whole semester. Noise and correlation are treated as known and calendar effects as removed, so this is a best case. 20,000 simulated students per case.
6. **Data needed:** number of students for a 95% margin of 0.05 and 0.02 hours per week on the average trend.

Everything in demonstration 3 depends on the invented link between hours and marks. It shows the method, not how early real failures can be seen.

## Not done here
No claim about real or project students, no fitted model for later use, no change to earlier phases. No new package.

## References
- Kuzilek, J., Hlosta, M., & Zdrahal, Z. (2017). Open University Learning Analytics dataset. Scientific Data, 4, 170171. https://doi.org/10.1038/sdata.2017.171
- Laird, N. M., & Ware, J. H. (1982). Random-effects models for longitudinal data. Biometrics, 38(4), 963-974.
- van Houwelingen, H. C. (2007). Dynamic prediction by landmarking in event history analysis. Scandinavian Journal of Statistics, 34(1), 70-85.
