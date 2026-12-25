# Analysis steps

The analysis was first done as university coursework in numbered phases. Reports, settings and result files still use those numbers, because the plans were fixed and hashed before the analysis. This table links them to the step names used now.

| Step | Old number | What it does | Plan fixed before the analysis | Results | Report |
|---|---|---|---|---|---|
| `quality` | Phase 1 | Checks the raw data and keeps the undergraduate records | | `outputs/data_quality` | |
| `exploration` | Phase 2 | Tables and figures | | `outputs/eda` | [Exploration](../reports/eda_report.md) |
| `inference` | Phase 3 | Hypothesis tests | [Plan](PHASE3_ANALYSIS_PROTOCOL.md) | `outputs/inference` | [Inference](../reports/inference_report.md) |
| `models` | Phase 4 | Linear and logistic regression, one test evaluation | [Plan](PHASE4_ANALYSIS_PROTOCOL.md) | `outputs/models` | [Prediction models](../reports/predictive_modelling_report.md) |
| `pca` | Phase 7 | Principal components against the original inputs | [Plan](PHASE7_ANALYSIS_PROTOCOL.md) | `outputs/pca` | [PCA](../reports/pca_report.md) |
| `bayesian` | Phase 8 | Bayesian logistic regression | [Plan](PHASE8_ANALYSIS_PROTOCOL.md) | `outputs/bayesian` | [Bayesian](../reports/bayesian_report.md) |
| `policy` | Phase 9 | Alert limits from assumed costs | [Plan](PHASE9_ANALYSIS_PROTOCOL.md) | `outputs/decision` | [Cost policy](../reports/cost_policy_report.md) |
| `comparison` | new | All models on the same records, whole inputs, model cards | [Plan](MODEL_COMPARISON_PLAN.md) | `outputs/comparison` | [Comparison](../reports/model_comparison.md), cards: [marks](../reports/model_card_marks.md), [failure](../reports/model_card_failure.md), [Bayesian](../reports/model_card_bayesian.md) |
| `groups` | new | Mistakes by group of students, background inputs, signs of leaks | [Plan](GROUP_CHECK_PLAN.md) | `outputs/groups` | [Responsible use](../reports/responsible_use.md) |
| `trial` | Phase 10 | Plan for a trial; no trial has been run | [Plan](PHASE10_ANALYSIS_PROTOCOL.md) | `outputs/experiment` | [Design](../reports/experiment_design_report.md), [protocol](../reports/trial_protocol.md) |
| `weekly` | Phase 10 | Plan for weekly records; simulated data only | [Plan](PHASE10_TIMESERIES_PROTOCOL.md) | `outputs/timeseries` | [Weekly data](../reports/timeseries_proposal.md) |
| `review` | new | Links each published number to its source and measures known problems | | `outputs/review` | [Statistical review](../reports/statistical_review.md) |
| `dashboard` | Phase 11 | Exports saved results for the app | | `outputs/dashboard` | |

There are no steps with the numbers 5 and 6: the `models` step covers them.

"Test set" always means the 6,039 records held out in the `models` step. They were scored once for the models and a second time, labelled as a repeat, for the alert limits. [The history](test_set_history.md) lists every use.

The plans mention files of the original coursework, such as the slides and the first R script. Those files are not part of this folder.
