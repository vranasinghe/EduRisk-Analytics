# Phase 7 PCA protocol — frozen before any Phase 7 model is fitted

Phase number follows docs/MASTER_SPEC.md and docs/IMPLEMENTATION_PLAN.md (Phase 7, PCA comparison; Academic Task 7). The expanded Phase 4 already covered MASTER_SPEC Phases 4-6. The user authorized this phase on 25 December 2026. Bayesian, cost-policy, experimental-design, time-series, Shiny and final-report work is not authorized by it.

## Question
Does replacing the original numeric predictors with principal components change out-of-sample prediction of exam_score (marks) or P(Fail)? Slide 28 claims "Prediction would not improve" without ever fitting the comparison. This phase tests that claim.

## What was already known
This is not a blind study. The whole-cohort PCA percentages (Phase 0), the EDA correlations, the Phase 4 models and the Phase 4 test results were all known when this protocol was written. The Phase 4 validation partition was already used once to select models. All conclusions are therefore exploratory, internal and about synthetic data.

## Data
Synthetic undergraduates only. Development uses the frozen Phase 4 training partition (28,173), its frozen five folds, and the frozen validation partition (6,036). The Phase 4 test partition has been consumed: its records are dropped before any Phase 7 function is called, test_vault.rds is never read, and no test metric is reported for any PCA model.

## Predictor sets (config/phase7_pca_features.csv)
- primary_11: the eleven continuous variables in the original SM_Project.R PCA block and slide 27. All conclusions about Task 7 use this set.
- wide_17: sensitivity set of all seventeen eligible non-binary numeric predictors. It adds near-duplicate pairs such as study_hours_per_day/self_study_hours and previous_exam_score/previous_gpa, where dimension reduction has the best chance to help.
Categorical and binary predictors, both targets, identifiers and post-exam fields are excluded. Measurement timing stays unverified, so these remain retrospective benchmarks.

## Preprocessing, inside each analysis fold
Median imputation, centring, scaling to unit SD, and prcomp are all learned from the analysis rows only, then applied unchanged to assessment rows. No missing indicators are used in any variant, so original-feature and PCA models see identical information. Component signs are arbitrary; each is oriented so its largest absolute loading is positive.

## Variants, fitted by lm for exam_score and binomial glm for 1{Fail}
- original: the set's numeric predictors, no PCA. This is the comparator.
- pca_2 and pca_5: first two and five components.
- pca_80 and pca_95: the smallest number of components whose cumulative training variance reaches 80% or 95%, chosen separately in each fold without using outcomes.
- pca_all: every component. It spans the same space as original and must reproduce its predictions; it is a correctness check, not a candidate.
The outcome is never scaled. Phase 4 "previous" and "full" results on the same folds and validation rows are quoted as context only; they use different predictor sets and are not refitted.

## Metrics and decision rule
Regression: RMSE (primary), MAE, R2=1-SSE/SST. Classification: log-loss (primary), Brier, ROC-AUC, average precision, and Fail recall/precision at the fixed 0.50 threshold. No threshold tuning and no recalibration.
Relative change = (variant - original)/original in the primary metric, computed for the five-fold mean and for validation. With a 1% practical margin:
- better: both changes are at or below -1%.
- worse: both changes are at or above +1%.
- practically similar: both changes are strictly inside +/-1%.
- mixed: anything else.
The margin is a judgement made in advance, not a standard. Paired record bootstrap on validation (1,000 resamples, seed 7107, fixed fitted models) gives marginal 95% percentile intervals for each difference; they ignore training variability and multiplicity. Fold SDs describe variability and are not confidence intervals.
Whatever the result, the frozen Phase 4 models are not replaced.

## Description of the components
From the full training partition: eigenvalues, explained and cumulative variance, all loadings, scree and biplot. Horn's parallel analysis (100 column permutations, 95th percentile, seed 7108) describes how many components exceed what uncorrelated variables would produce. Names are generated from loadings with absolute value of at least 0.40; no name is typed in. Stability is the absolute cosine similarity between full-training loadings and each fold's loadings, both position by position and after best matching, because components with nearly equal eigenvalues can swap or rotate.
Components are uncorrelated in the training data by construction. That is not statistical independence and is not evidence of separate psychological mechanisms.
