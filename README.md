# EduRisk Analytics

**Estimates the risk of failing an exam, shows how uncertain each estimate is, and turns the risk into an alert rule based on costs.**

![Overview page of the app: four key figures, a bar chart of exam marks coloured by pass and fail, and the main findings](portfolio/screenshots/overview.png)

> **All student records are synthetic.** A public program made them. Nothing here shows how real students would do, what support would achieve or what a university would save.

## Overview

EduRisk Analytics is a statistical modelling and decision-support project in R. It explores exam marks, the risk of failing and cost-based alert rules with 40,248 synthetic undergraduate records. It covers the whole path: data checks, hypothesis tests, prediction models, a Bayesian model, an alert rule and a Shiny app.

The aim is careful work, not the highest score. Plans were fixed before the models were built, weak results are shown next to strong ones, and a test compares every result on this page with the saved tables.

## Research problem

A model gives each student a risk of failing. That alone does not say whom to offer help. This project asks four questions:

1. How well can marks and failure be predicted, and how uncertain is one estimate?
2. Do more inputs or more complex methods help?
3. From which risk should an alert be raised, if a missed failure costs more than a false alert?
4. Who gets the false alerts?

## Key results

| Question | Result | Checked on | Evidence |
|---|---|---|---|
| Can marks be estimated? | Roughly. The typical error is 9.55 marks; guessing the average gives 15.80. The model explains 63.5% of the variation | 6,039 test records, scored once | [Table](outputs/models/test_regression.csv) |
| Can failing students be ranked? | Quite well. A failing student gets a higher risk than a passing one 88.3% of the time (ROC AUC) | 6,039 test records, scored once | [Table](outputs/models/test_classification.csv) |
| Is accuracy a good measure? | No. The model reaches 84.1% at a 50% limit, but saying that everyone passes already gives 77.5%. The model finds only 51.4% of failing students | 6,039 test records, scored once | [Table](outputs/models/test_classification.csv) |
| Does the alert limit matter? | Yes. Alerting from a 13.0% risk finds 90.2% of failing students and alerts 44.6% of all. A 50% limit finds 56.1% and alerts 17.9% | 18,173 training records not used for this model | [Table](outputs/decision/primary_policies.csv) |
| Do more inputs help? | No. Ten inputs give an error of 9.43 marks, all 36 inputs give 9.45 | 6,036 validation records | [Table](outputs/comparison/model_comparison.csv) |
| Does a Bayesian model change the risks? | Hardly: by 0.05 percentage points on average | 6,036 validation records and 18,173 training records not used for this model | [Table](outputs/bayesian/comparison.csv) |
| Are the mistakes evenly spread? | No. 37.9% of passing students with low family income get a false alert, against 20.5% with high income | 6,036 validation records | [Table](outputs/groups/group_rates.csv) |

**To read more:** a [one-page summary](reports/executive_summary.md) ([PDF](reports/executive_summary.pdf)), the [research report](reports/research_report.md) ([PDF](reports/research_report.pdf)), and a [case study](portfolio/case_study.md) with pictures.

The [statistical review](reports/statistical_review.md) lists every main number with its source and its limit.

## How it works

![Diagram of eight stages: dataset, data validation, preprocessing, statistical analysis, predictive models, model evaluation, decision policy and Shiny dashboard](docs/images/architecture.svg)

[docs/architecture.md](docs/architecture.md) links each stage to its code and results.

## Methods

- **Hypothesis tests:** 31 questions with effect sizes and intervals. 13 of 45 results are clear after correction for many tests. The questions were written after a first look at the data, so they are exploratory. ([report](reports/inference_report.md))
- **Prediction:** linear regression for marks, logistic regression for failure. Records are split 70/15/15 into training, validation and test. Missing values are filled with training records only. ([report](reports/predictive_modelling_report.md))
- **Model comparison:** simple guesses, smaller and larger models, squared inputs and principal components on the same records. Squared inputs were better for marks, but have no test result. ([report](reports/model_comparison.md))
- **Bayesian model:** logistic regression with checks of priors, convergence and predictions. ([report](reports/bayesian_report.md))
- **Responsible use:** mistakes by student group, and models without background inputs. ([report](reports/responsible_use.md))
- **Plans without results:** a [support trial](reports/trial_protocol.md) and [weekly records](reports/timeseries_proposal.md). No trial was run, and the weekly records are simulated.

## Decision simulator

![Costs page of the app: fields for the assumed costs on the left, and a table that compares four alert rules on the right](portfolio/screenshots/costs.png)

The app turns assumed costs into an alert limit. With 100 units for a missed failure and 15 for a false alert, an alert pays off from a risk of 13.0%. Users can change the costs, the success of support and the number of students who can be alerted, and see at once which rule is cheapest.

**The costs are assumptions, not money.** Under them, the 13.0% limit is 45.4% cheaper than a 50% limit, but only if support always works and costs nothing extra. Support must add about 3.7 marks before the lower limit is better. The [cost report](reports/cost_policy_report.md) shows when the answer changes. The page uses the validation records, so its numbers differ slightly from the table above.

## Technology

| Area | Used |
|---|---|
| Analysis | R 4.5.1, MASS, rstanarm (Stan) |
| App | Shiny, bslib, ggplot2 |
| Quality | testthat, renv, a second calculation in Python, a GitHub Actions workflow for Windows and Linux |

## Run it yourself

You need R 4.5.1. Run the commands in the project folder.

| Goal | Command |
|---|---|
| Try the code with invented records; needs no packages | `Rscript --vanilla scripts/run_demo.R` |
| Install the packages (downloads them) | `Rscript --vanilla scripts/setup_environment.R` |
| Open the app at http://127.0.0.1:4173 | `Rscript --vanilla scripts/run_app.R` |
| Run all tests | `Rscript --vanilla scripts/run_tests.R` |
| List the analysis steps | `Rscript --vanilla scripts/run_analysis.R --list` |

The app and the demo work without the raw data. The analysis steps need them: see [data/README.md](data/README.md). The complete analysis was only run on Windows. [docs/reproducibility.md](docs/reproducibility.md) has all settings, seeds and known differences. The app is not online; [docs/deployment.md](docs/deployment.md) describes the package that is ready for a web host.

## More screenshots

| | |
|---|---|
| ![Predict page: a form for a made-up student, the risk of failing with its interval and an alert that asks for a human review](portfolio/screenshots/predict.png) | ![Models page: chart of the errors of all compared models for marks and for failure](portfolio/screenshots/models.png) |
| One estimate with its uncertainty | All models on the same records |

![Limits page: where the data come from, what the results cannot show, and mistakes by family income](portfolio/screenshots/limits.png)

The pictures were taken from the running app by [scripts/take_screenshots.py](scripts/take_screenshots.py) and not edited.

## Tests

| Run on Windows | Passed | Failed | Skipped |
|---|---|---|---|
| With the real data | 535 | 0 | 0 |
| Public copy without private files | 430 | 0 | 104 |

Skipped tests need the raw data. On 26 December 2026 the workflow on GitHub passed on Windows and on Linux. [docs/test_summary.md](docs/test_summary.md) has the details, and [docs/testing.md](docs/testing.md) explains what is tested. Code coverage was not measured.

## Data

*Student Exam Performance & Success Dataset* by Mobeen Fatima, [Kaggle](https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset), [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). The file has 100,000 records and 44 columns and is not included here. Changes and affected files are in [data/LICENSE-DATA.md](data/LICENSE-DATA.md); the [data card](docs/data_card.md) explains good and bad uses.

## Limits

- **The data are made by a program.** A model that finds the built-in links again proves little about real students.
- **The test is internal.** All records were explored before the test part was split off. [The test records are used up](docs/test_set_history.md), so a new model needs new ones.
- **It is not an early-warning system.** Nobody has checked when each input would be known.
- **Links are not causes.** Changing an input would not have to change a mark.
- **It must never be used to punish, grade or reject a student.** An alert may only lead to a person offering support.

## Who did what

This began as university coursework by a group of four. The original analysis was joint work, so it is not split by person. One member made this portfolio version. AI assistants wrote and checked a large part of its code, tests and documents under that member's direction. [docs/contributions.md](docs/contributions.md) has the details.

**Licence:** the code is under the [MIT licence](LICENSE). Texts, results and data files are under CC BY-NC-SA 4.0: credit, no commercial use, same licence. [docs/licences.md](docs/licences.md) shows what belongs where.

## References

- Fatima, M. *Student Exam Performance & Success Dataset*. Kaggle. https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset
- R Core Team (2025). *R: A Language and Environment for Statistical Computing*. https://www.R-project.org/
- Goodrich, B., Gabry, J., Ali, I., & Brilleman, S. (2025). *rstanarm: Bayesian applied regression modeling via Stan*. https://mc-stan.org/rstanarm/
- Chang, W., et al. (2026). *shiny: Web Application Framework for R*. https://doi.org/10.32614/CRAN.package.shiny
- Kraft, M. A. (2020). Interpreting effect sizes of education interventions. *Educational Researcher, 49*(4), 241-253.
- Hopewell, S., et al. (2025). CONSORT 2025 statement: updated guideline for reporting randomised trials. *BMJ, 389*, e081123.

The reports list the other sources that they use.
