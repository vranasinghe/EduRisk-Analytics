# How the project works

![Diagram of eight stages: dataset, data validation, preprocessing, statistical analysis, predictive models, model evaluation, decision policy and Shiny dashboard](images/architecture.svg)

| Stage | What happens | Code | Results |
|---|---|---|---|
| Dataset | The raw file is read and its hash is compared with the recorded one. It is not part of the public folder | [data_loader.R](../R/data_loader.R), [data_source.R](../R/data_source.R) | [data/README.md](../data/README.md) |
| Data validation | Types, ranges, repeated records and missing values are checked. Problems stop the run; no record is dropped silently | [data_validation.R](../R/data_validation.R), [data_quality.R](../R/data_quality.R) | [outputs/data_quality](../outputs/data_quality) |
| Preprocessing | Undergraduates are kept and split into training, validation and test. Rules for missing values and scaling are learned from training records only | [cohort_filter.R](../R/cohort_filter.R), [predictive_preprocessing.R](../R/predictive_preprocessing.R) | [split_manifest.csv](../outputs/models/split_manifest.csv) |
| Statistical analysis | Tables, figures and hypothesis tests | [eda_pipeline.R](../R/eda_pipeline.R), [inference_pipeline.R](../R/inference_pipeline.R) | [outputs/eda](../outputs/eda), [outputs/inference](../outputs/inference) |
| Predictive models | Linear, logistic and Bayesian models; principal components as a comparison | [predictive_models.R](../R/predictive_models.R), [10_bayesian.R](../R/10_bayesian.R), [09_pca.R](../R/09_pca.R) | [outputs/models](../outputs/models), [outputs/bayesian](../outputs/bayesian), [outputs/pca](../outputs/pca) |
| Model evaluation | Five folds, validation and one test; all models on the same records; mistakes by student group | [predictive_metrics.R](../R/predictive_metrics.R), [model_comparison.R](../R/model_comparison.R), [group_check.R](../R/group_check.R) | [outputs/comparison](../outputs/comparison), [outputs/groups](../outputs/groups) |
| Decision policy | Assumed costs and predicted risks give an alert limit | [11_decision_theory.R](../R/11_decision_theory.R) | [outputs/decision](../outputs/decision) |
| Shiny dashboard | The app reads one saved file. It fits no model and never reads the raw data | [app.R](../app.R), [dashboard/modules](../dashboard/modules) | [dashboard/data](../dashboard/data) |

`scripts/run_analysis.R` runs the steps in order. [analysis_steps.md](analysis_steps.md) lists them with their plans and reports.

## What the diagram leaves out

- The tables and hypothesis tests use the undergraduate records as they are, with gaps. Only the prediction models use filled gaps.
- The hypothesis tests did not choose the inputs of the models. The models chose them inside the training records.
- The test records were scored a second time for the alert limits. This is labelled as a repeat: see [test_set_history.md](test_set_history.md).
- Two plans stand beside the main path and have no real results: a [support trial](../reports/trial_protocol.md) and [weekly records](../reports/timeseries_proposal.md).
