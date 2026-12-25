# Case study: when is an alert worth its cost?

EduRisk Analytics estimates the risk of failing an exam, shows how sure the estimate is, and turns it into an alert rule. R, Stan and Shiny, 2026.

> **All student records are synthetic,** so no result here is proven for real students.

![Overview page of the app with key figures, a chart of exam marks and the main findings](screenshots/overview.png)

## The problem

Many projects stop at a score: the model is this accurate. A university would have a different question: whom should we offer help, and what does a wrong answer cost? A missed student gets no help. A false alert uses up time that another student may need.

## What was built

- **Analysis:** data checks, hypothesis tests, linear and logistic regression, a PCA comparison and a Bayesian model, on 40,248 undergraduate records.
- **Alert rule:** a limit that follows from the cost of a missed failure and of a false alert.
- **App:** a Shiny dashboard with estimates for one student, a cost simulator and a page about its limits.
- **Checks:** automatic tests, a second calculation in Python, and a table that links every main number to its source.

![Design of the study: a locked plan for each step, then training, validation and one test, then the alert rule; three parts are only planned](images/methodology.png)

## What came out

| Question | Answer |
|---|---|
| How close are the estimated marks? | 9.55 marks off in a typical case. Guessing the average gives 15.80 |
| Is the model good because it is 84.1% accurate? | No. Saying that everyone passes gives 77.5%, and the model finds only 51.4% of failing students at the usual 50% limit |
| What does a better limit change? | On 18,173 other records, a limit of 13.0% finds 90.2% of failing students instead of 56.1%, but alerts 44.6% of all students instead of 17.9% |
| Is that cheaper? | By 45.4% under assumed costs of 100 and 15 units, and only if support always works. In a planning calculation it must add about 3.7 marks |
| Did complex methods win? | No. Ten inputs were as good as 36, and PCA was worse. The Bayesian model predicted the same, but shows its doubt |

![Model comparison in the app: thirteen models for marks and failure, with ten inputs as good as all](screenshots/models.png)

![Cost simulator of the app: the assumed costs on the left change the alert rule and its results on the right](screenshots/costs.png)

The simulator uses the 6,036 validation records, so its numbers differ slightly from the table.

## What went wrong, and what changed

- **A curve was missed.** Marks stop rising after about three weeks of preparation, but the model draws a straight line. This was found after the test records had been used. The better model is therefore reported without a test result, and the old one stays in the app.
- **The simulator used training records.** The model had not seen them, but validation records are the usual choice. The app now uses those.
- **One check depended on the last stored digit.** Records with the same estimate landed in two groups by accident. The largest error of that check was too high in the first report; no conclusion changed.

## Who pays for the mistakes

37.9% of passing students with low family income get a false alert, against 20.5% with high income. Leaving out background information does not solve this: the gap in a model without it is still 10.9 percentage points. So the app says that an alert may only lead to an offer of help, and that a person must decide.

## What it does not show

The data come from a program with a built-in formula. The records have no dates, so an early warning is not proven. The test is internal. No trial of support has been run.

## Who did it

The project began as university coursework by a group of four students; no reliable record shows who did which part. One member made this later version: new layout, app design, more tests, checks of mistakes by group, and new documents. AI assistants wrote and checked a large part of it under that member's direction.

More: [one-page summary](../reports/executive_summary.md), [research report](../reports/research_report.md), [code and instructions](../README.md).
