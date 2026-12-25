# Predictive modelling report — synthetic retrospective benchmarks

Generated from saved results. No prospective student-outcome or causal intervention claim is made.

## 1. Predictive objectives
Estimate examination score in marks and P(Fail) for the validated undergraduate snapshot. Positive event is Fail=1. The PCA, Bayesian and cost policy work has its own reports.

## 2. Synthetic-data limitations
All records are synthetic, with clipping/calibration, implausible undergraduate ages and missing covariates. Prior full-cohort EDA/inference exposed this dataset; the holdout is internal, not completely independent of previous exploration or external validation. Coefficients describe conditional synthetic associations and cannot quantify marks gained by intervention. No accuracy or calibration metric establishes real-world utility, fairness or safety.

## 3. Feature availability contract
config/phase4_feature_contract.csv records all 44 variables and the timing/leakage classification. No student-level timestamps verify a pre-exam cutoff. The four-week scenario is only a future data-collection proposal. All 36 existing candidate fields are eligible for a retrospective snapshot comparison; zero are certified strict prospective predictors. Both outcomes, ID, education cohort, grades/performance band and examination response counts are excluded from both models. Final attendance/assignment/practice totals, preparation days and difficulty are timing-unverified retrospective variables. Global early-warning eligibility remains FALSE.

## 4. Dataset partitioning
Deterministic seed 42: training 28173, validation 6036, final test 6039. Stratification uses pass_status only to assign membership. Per class allocate floor(0.70*n), floor(0.15*n), remainder test. Actual IDs/source rows are in split_manifest.csv; training fold IDs in fold_manifest.csv (five folds, seed 4301). No overlap and complete coverage were tested.
The split manifest's source_row indexes the validated non-imputed undergraduate cohort, not the original 100,000-row CSV. Student IDs provide the cross-source key.

## 5. Leakage prevention
Feature contract/settings were frozen before splits/fits (protocol_freeze.csv). Development functions receive training and validation only. The test vault is inaccessible through selection/preprocessing interfaces and its contents are read for final evaluation only after the model/evaluation freeze. Reading pass_status for initial stratification is the specified exception. evaluation_freeze.csv hashes selected models, recipes, development/baselines, split/fold manifests and test vault. evaluation_receipt.rds records one completed release before data access. Future reruns verify hashes and reuse test_evaluation.rds without a second release.

## 6. Preprocessing
Each CV fold and final training fit independently learns numeric medians, factor levels and reference coding through R/missing_data.R. Missing values are not dropped; None remains a real category. Numeric missing indicators and observed categorical missing levels are encoded. Novel categories map deterministically to the saved training reference because unseen dummy coefficients are not estimable; raw novelty flags are retained in encoding metadata but zero-variance flags cannot acquire coefficients. Zero-variance and dependent columns are identified on training only. Column manifests record each retained/dropped encoding. No normalization is needed for OLS/GLM; the optional numeric-only scaling path is tested. Outcomes are never normalized or imputed. Recipes store training IDs and can be audited in cv_recipes.rds.

## 7. Cross-validation
Five stratified training folds are shared across candidates. All imputation/encoding/selection is repeated inside analysis folds. cv_regression.csv, cv_classification.csv, cv_oof.csv, cv_audit.csv and cv_stepwise_trace.csv are executed evidence; fold SD describes variability, not independent-replicate uncertainty. Cached crossproduct backward AIC is tested against MASS::stepAIC on independent fixtures; it is backward-only, replacing the original bidirectional search for reproducible resource control. Individual dummy terms may be selected separately, so factor-level interpretations and post-selection p-values need caution.
- regression / mean: CV mean rmse=15.8514, fold SD=0.129411; validation=15.9813; frozen selection criterion=15.9163.
- regression / previous: CV mean rmse=13.7462, fold SD=0.20148; validation=13.8957; frozen selection criterion=13.8209.
- regression / full: CV mean rmse=9.49335, fold SD=0.120094; validation=9.4482; frozen selection criterion=9.47078.
- regression / step_aic: CV mean rmse=9.48968, fold SD=0.120539; validation=9.44608; frozen selection criterion=9.46788.
- classification / majority: CV mean log_loss=0.533079, fold SD=8.15763e-05; validation=0.532938; frozen selection criterion=0.533009.
- classification / previous: CV mean log_loss=0.463709, fold SD=0.00499294; validation=0.465199; frozen selection criterion=0.464454.
- classification / full: CV mean log_loss=0.328503, fold SD=0.00630452; validation=0.324086; frozen selection criterion=0.326295.

## 8. Regression benchmarks
- Regression / mean / training: rmse=15.8513; mae=12.6784; r2=0; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=0.
- Regression / mean / validation: rmse=15.9813; mae=12.7772; r2=-5.67875e-05; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=0.
- Regression / previous / training: rmse=13.7467; mae=10.9589; r2=0.247915; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=0.
- Regression / previous / validation: rmse=13.8957; mae=11.009; r2=0.24393; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=0.
- Regression / full / training: rmse=9.4698; mae=7.55165; r2=0.643096; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=59.
- Regression / full / validation: rmse=9.4482; mae=7.52031; r2=0.650459; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=12.
- Regression / step_aic / training: rmse=9.47365; mae=7.55371; r2=0.642806; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=57.
- Regression / step_aic / validation: rmse=9.44608; mae=7.51914; r2=0.650616; pi_coverage=unavailable; pi_mean_width=unavailable; out_of_range=13.
Chosen regression configuration: step_aic Formula: .outcome ~ gender__L3 + school_type__L2 + family_income__L5 +      previous_exam_score + attendance_percentage + assignment_completion_rate +      class_participation__L3 + study_hours_per_day + online_learning_hours +      study_consistency__L2 + study_consistency__L3 + practice_tests_completed +      notes_quality__L4 + sleep_hours + sleep_quality__L2 + physical_activity_hours +      break_frequency__L2 + stress_level + online_course_hours +      exam_difficulty__L2 + exam_difficulty__L3 + exam_preparation_days +      time_management_score + exam_anxiety_level
Metrics: RMSE/MAE in marks; R2=1-SSE/SST (assessment mean defines SST). No adjusted test R2 or primary MAPE. Training information criteria compare the same training sample/response only; they are not test metrics. Coefficients/SEs/nominal marginal CIs and HC3 sensitivity are in regression_coefficients.csv. Full and stepwise coefficient uncertainty ignores adaptive selection; nominal post-selection inference is exploratory.

## 9. Regression diagnostics
In short: the marks model breaks two assumptions. The spread of its errors is uneven, and it misses a curve. The [statistical review](statistical_review.md) gives their size in marks, and the [model comparison](model_comparison.md) shows what curved inputs would change.
Training-only residual/fitted, Q-Q, scale-location, leverage/Cook charts and full observation summaries are exported. Individual encoded-column VIFs are not categorical GVIFs. High leverage or Cook flags retain all records. An auxiliary squared-residual LM and RESET-style fitted-square/cube test check specified variance/mean departures; they cannot certify all assumptions. HC3 provides coefficient sensitivity, not robust prediction intervals. Classical lm prediction intervals assume suitable linear form, common residual variance and approximately normal errors; empirical coverage does not validate external coverage. Scores and intervals are unbounded, remain in marks, and are not clipped to improve metrics.
- n: 28173.
- parameters: 25.
- max_leverage: 0.00412673.
- max_cook: 0.00134641.
- cook_flags: 1323.
- leverage_flags: 768.
- heteroscedasticity_LM: 136.502.
- heteroscedasticity_df: 24.
- heteroscedasticity_p: p (unadjusted diagnostic) = 1.01845e-17.
- reset_F: 24.7785.
- reset_df1: 2.
- reset_df2: 28146.
- reset_p: p (unadjusted diagnostic) = 1.77133e-11.
- residual_sd: 9.47785.
- train_adjusted_r2: 0.642502.
Diagnostic assessment: the squared-residual auxiliary test has p (unadjusted) = 1.01845e-17 and RESET-style mean-specification test has p (unadjusted) = 1.77133e-11. These are exploratory assumption flags after selection, not proof that classic assumptions hold. HC3 addresses coefficient variance sensitivity but cannot repair mean misspecification or make the classic prediction intervals robust. Influence flags identify observations for sensitivity review; none was removed. No model was revised in response to final test results.
- regression largest individual-column VIF: stress_level = 1.72067. Correlated encoded predictors can destabilize separate conditional coefficients; VIF is not a causal or predictive-validity certificate. No post-test variable removal was performed.
- classification largest individual-column VIF: study_hours_per_day = 10.3972. Correlated encoded predictors can destabilize separate conditional coefficients; VIF is not a causal or predictive-validity certificate. No post-test variable removal was performed.
![Synthetic training diagnostic: regression_residuals](../outputs/models/figures/regression_residuals.png)
![Synthetic training diagnostic: regression_qq](../outputs/models/figures/regression_qq.png)
![Synthetic training diagnostic: regression_scale_location](../outputs/models/figures/regression_scale_location.png)
![Synthetic training diagnostic: regression_influence](../outputs/models/figures/regression_influence.png)

## 10. Classification benchmarks
- Classification / majority / training: accuracy=0.775068; fail_recall=0; fail_precision=unavailable; specificity=1; fail_f1=0; balanced_accuracy=0.5; roc_auc=0.5; pr_auc_average_precision=0.224932; log_loss=0.533079; brier=0.174337; tp=0; fp=0; tn=21836; fn=6337; prevalence=0.224932.
- Classification / majority / validation: accuracy=0.775182; fail_recall=0; fail_precision=unavailable; specificity=1; fail_f1=0; balanced_accuracy=0.5; roc_auc=0.5; pr_auc_average_precision=0.224818; log_loss=0.532938; brier=0.174275; tp=0; fp=0; tn=4679; fn=1357; prevalence=0.224818.
- Classification / previous / training: accuracy=0.78845; fail_recall=0.18747; fail_precision=0.594297; specificity=0.962859; fail_f1=0.285029; balanced_accuracy=0.575165; roc_auc=0.745711; pr_auc_average_precision=0.459443; log_loss=0.463672; brier=0.150138; tp=1188; fp=811; tn=21025; fn=5149; prevalence=0.224932.
- Classification / previous / validation: accuracy=0.787773; fail_recall=0.177598; fail_precision=0.593596; specificity=0.964736; fail_f1=0.273398; balanced_accuracy=0.571167; roc_auc=0.742093; pr_auc_average_precision=0.459471; log_loss=0.465199; brier=0.150608; tp=241; fp=165; tn=4514; fn=1116; prevalence=0.224818.
- Classification / full / training: accuracy=0.85195; fail_recall=0.555468; fail_precision=0.722199; specificity=0.937992; fail_f1=0.627955; balanced_accuracy=0.74673; roc_auc=0.894938; pr_auc_average_precision=0.729906; log_loss=0.326047; brier=0.103869; tp=3520; fp=1354; tn=20482; fn=2817; prevalence=0.224932.
- Classification / full / validation: accuracy=0.85106; fail_recall=0.549742; fail_precision=0.72147; specificity=0.938448; fail_f1=0.624007; balanced_accuracy=0.744095; roc_auc=0.897571; pr_auc_average_precision=0.728349; log_loss=0.324086; brier=0.103541; tp=746; fp=288; tn=4391; fn=611; prevalence=0.224818.
Chosen raw classifier: full
Majority baseline always uses training prevalence for probability scoring and training majority for class prediction. Exact assessment majority accuracy and failure prevalence are calculated separately per split. Previous-score and full logistic share folds/partitions with MLR. No grade, exam score or post-exam response predictor is used. Numeric Fail=1 response avoids factor-order ambiguity.

## 11. Classification evaluation
All class metrics use fixed P(Fail)>=0.50. Fail recall/precision/F1, specificity, balanced accuracy, ROC-AUC, PR-AUC, Brier, log-loss and counts are exported. PR-AUC here means average precision (recall-step integral, ties grouped), not trapezoidal interpolation. Precision is unavailable when no alerts. Log-loss clips probabilities only for numerical evaluation at 1e-15; forecasts are not changed for scoring advantage. GLM diagnostic tables include convergence, near-boundary probabilities, deviance/Pearson residuals, leverage/Cook and DFBETAs. Residual charts assess mean/variance form; linear log-odds remains an assumption. Bernoulli residual normality is not required.
- n: 28173.
- parameters: 67.
- max_leverage: 0.0130712.
- max_cook: 0.000598451.
- cook_flags: 2510.
- leverage_flags: 4509.
- converged: 1.
- iterations: 6.
- near_boundary_probabilities: 0.
- max_abs_coefficient: 13.3867.
- max_abs_dfbetas: 0.115621.
- residual_deviance: 18371.4.
- null_deviance: 30036.9.
![Synthetic training diagnostic: classification_residuals](../outputs/models/figures/classification_residuals.png)
![Synthetic training diagnostic: classification_scale_location](../outputs/models/figures/classification_scale_location.png)
![Synthetic training diagnostic: classification_influence](../outputs/models/figures/classification_influence.png)

## 12. Calibration
Platt recalibration is fitted to training out-of-fold probabilities only. Validation chooses it only if log-loss decreases and Brier is no worse. This is a validation-selected calibration comparison, with no test-based fitting/selection. Coefficients and fit-source IDs are saved in development.rds. Reliability bins are fixed 0.1-wide; observed bin intervals are marginal Wilson intervals. Calibration intercept-in-the-large fixes slope=1; joint slope estimates may be undefined for constant forecasts. Test calibration regressions summarize assessment only and never update saved probabilities.
- Validation uncalibrated: log-loss=0.324086, Brier=0.103541, chosen=FALSE.
- Validation OOF Platt: log-loss=0.324086, Brier=0.103512, chosen=TRUE.
Validation log-loss improvement from the candidate calibration is 2.24949e-08. Apply the frozen selection rule as written; a tiny improvement is not evidence of a practically meaningful calibration gain. Raw and chosen test summaries are reported without selecting between them after test release.

## 13. Model selection
The frozen criterion equally averages training-CV mean and validation RMSE (regression) or log-loss (classification). Lowest criterion wins with deterministic candidate-order ties; selection.csv contains all values. Final candidates are trained on training only, with no training+validation refit. Validation is selection evidence and not unbiased final performance. Optional ridge/LASSO/regularized GLM were omitted to avoid nonessential dependencies; this is not a claim they cannot improve the benchmark.

## 14. Final held-out test performance
Final test: 6039 records, 1359 Fail, 4680 Pass; Fail prevalence=0.225037, Wilson 95% interval [0.214681,0.235743]. This test has been consumed once.
- Frozen test regression / selected: rmse=9.55006; mae=7.59284; r2=0.634871; pi_coverage=0.946349; pi_mean_width=37.1704; out_of_range=15.
- Frozen test regression / mean: rmse=15.8046; mae=12.6535; r2=-3.0348e-06; pi_coverage=0.94668; pi_mean_width=62.1409; out_of_range=0.
- Frozen test regression / previous: rmse=13.8401; mae=11.0482; r2=0.233146; pi_coverage=0.945521; pi_mean_width=53.8923; out_of_range=0.
- Frozen test classification / selected: accuracy=0.841364; fail_recall=0.513613; fail_precision=0.701508; specificity=0.936538; fail_f1=0.593033; balanced_accuracy=0.725076; roc_auc=0.883494; pr_auc_average_precision=0.700551; log_loss=0.342497; brier=0.109726; tp=698; fp=297; tn=4383; fn=661; prevalence=0.225037; citl=0.0396885; slope=0.943159.
- Frozen test classification / majority: accuracy=0.774963; fail_recall=0; fail_precision=unavailable; specificity=1; fail_f1=0; balanced_accuracy=0.5; roc_auc=0.5; pr_auc_average_precision=0.225037; log_loss=0.53321; brier=0.174396; tp=0; fp=0; tn=4680; fn=1359; prevalence=0.225037; citl=0.000605539; slope=unavailable.
- Frozen test classification / previous: accuracy=0.786223; fail_recall=0.188374; fail_precision=0.576577; specificity=0.959829; fail_f1=0.283971; balanced_accuracy=0.574101; roc_auc=0.736667; pr_auc_average_precision=0.454036; log_loss=0.468348; brier=0.151846; tp=256; fp=188; tn=4492; fn=1103; prevalence=0.225037; citl=0.00443149; slope=0.949036.
test_uncertainty.csv contains 200 seeded paired-record bootstrap percentile marginal intervals for fixed predictions. They omit training/selection uncertainty and external/synthetic uncertainty. No model was retuned after assessment. test_predictions.csv, test_curves.csv, test_reliability.csv and test_calibration_comparison.csv support figures, confusion counts and calibration. Final selected plus prespecified baselines were evaluated in one batch. Test failures requiring new model development would require an external independent test for fresh final assessment.
- regression rmse: 9.55006; marginal bootstrap 95% CI [9.36492, 9.73162] (200 valid resamples).
- regression mae: 7.59284; marginal bootstrap 95% CI [7.44328, 7.74093] (200 valid resamples).
- regression r2: 0.634871; marginal bootstrap 95% CI [0.621776, 0.649481] (200 valid resamples).
- classification fail_recall: 0.513613; marginal bootstrap 95% CI [0.486561, 0.53775] (200 valid resamples).
- classification fail_precision: 0.701508; marginal bootstrap 95% CI [0.67413, 0.732274] (200 valid resamples).
- classification roc_auc: 0.883494; marginal bootstrap 95% CI [0.875305, 0.89314] (200 valid resamples).
- classification pr_auc_average_precision: 0.700551; marginal bootstrap 95% CI [0.677513, 0.726446] (200 valid resamples).
- classification log_loss: 0.342497; marginal bootstrap 95% CI [0.327065, 0.355466] (200 valid resamples).
- classification brier: 0.109726; marginal bootstrap 95% CI [0.104451, 0.11409] (200 valid resamples).
Selected regression test RMSE minus CV mean=0.0603854 marks and minus validation RMSE=0.103984 marks. Selected classifier test log-loss minus raw classifier CV mean=0.0139937 and minus raw validation log-loss=0.0184112; the chosen test classifier may additionally use the validation-selected calibrator, so these are different probability configurations when recalibration was selected.
Interpretation: 15 test score predictions are outside 0-100 and remain unclipped. The default classifier misses 661 of 1359 synthetic failures while generating 297 false alerts. Accuracy alone does not establish an effective early-warning service; no alternative threshold was chosen in this phase.
![Synthetic frozen test evidence: test_score_predictions](../outputs/models/figures/test_score_predictions.png)
![Synthetic frozen test evidence: test_roc](../outputs/models/figures/test_roc.png)
![Synthetic frozen test evidence: test_precision_recall](../outputs/models/figures/test_precision_recall.png)
![Synthetic frozen test evidence: test_calibration](../outputs/models/figures/test_calibration.png)

## 15. Operational limitations
There is no validated prospective feature set or measurement date, no independent real-university cohort, no intervention trial, no policy/cost optimization and no deployed dashboard. High accuracy and close train/test metrics do not establish zero overfitting, no generalization risk or actionable causal gains. Missing-category/novel fallback, imputation compression, linear form, correlated predictors, synthetic clipping and conventional intervals limit reliability. Use only as a transparent statistical demonstration.

## 16. Use of the test set
The test set was released once, for the evaluation in this report. An earlier coursework script had already used the same undergraduate records with another split, so these records were not completely new: see [the history](../docs/test_set_history.md). The later PCA and Bayesian comparisons use training folds and validation records. The cost policy report scores the test set a second time and labels it as a repeat. New methods need new, independent data for a final evaluation.

## How to run it again
Checks: 54; 54 PASS, 0 FAIL, 0 SKIP. Run Rscript --vanilla scripts/run_analysis.R --step=models. The saved models and the saved test evaluation are reused; hashes of the split, the models and the evaluation are under outputs/models.
To use the saved models, source scripts/predict_saved_models.R and call load_saved_predictive_models(root). Then use predict_exam_score() or predict_failure_probability() with the required input columns. Unknown columns, types and ranges are rejected. Loading a model never fits one.
Method references: [R predict.lm](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/predict.lm.html), [R glm](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/glm.html), [R extractAIC](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/extractAIC.html).
