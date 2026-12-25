# Phase 8 Bayesian protocol — frozen before any Phase 8 model is fitted

Phase number follows docs/MASTER_SPEC.md and docs/IMPLEMENTATION_PLAN.md (Phase 8, Bayesian analysis; Academic Task 8, audit item A15). The user authorized this phase on 25 December 2026. Cost-policy and threshold work (Phase 9, audit item A16), experimental design, time series, Shiny and the final report are not authorized by it.

## Questions
1. With the same students and the same variables, does Bayesian logistic regression predict failure differently from classical logistic regression?
2. How much do the answers depend on the prior?
3. Slide 32 says priors help with small samples. Is that visible in these data?
Slides 30 and 32 answer these without any computed evidence: the original script never ran, and it compared different samples and different variables.

## What was already known
This is not a blind study. The EDA, Phase 4 models with their test results, and Phase 7 were known when this was written. Validation was already used once for Phase 4 selection and once for Phase 7. With 10,000 records and weak priors, close agreement with the classical model is the expected result. Conclusions are exploratory, internal and about synthetic data.

## Data
Synthetic undergraduates only. A seeded, class-stratified sample of 10,000 records is drawn from the frozen Phase 4 training partition (28,173), with Fail and Pass in training proportion. Evaluation uses two sets that no matched model has seen:
- validation: the 6,036 frozen validation records.
- unused_training: the 18,173 training records that were not sampled.
The Phase 4 test partition is consumed. Its records are dropped before any Phase 8 function is called and no Bayesian test metric is reported.

## Predictor sets
- core_4: previous_exam_score, attendance_percentage, study_hours_per_day, practice_tests_completed. These are the predictors of the original stan_glm call. Coefficients are interpreted for this set only.
- full_36: all 36 eligible Phase 4 predictors, to check whether the comparison holds for a stronger model.
Preprocessing is the Phase 4 recipe (training medians, missing indicators, category levels, no scaling), learned from the 10,000 sampled records only. The Bayesian and matched classical models use the identical design matrix. Outcome is 1 for Fail, so every coefficient refers to the log-odds of failing; the original script and slides modelled Pass, so their signs are reversed.

## Models
- bayes_weak: rstanarm::stan_glm, binomial logit, normal(0, 2.5) coefficient priors and normal(0, 10) intercept prior, autoscale on, as in the original script. This is the primary Bayesian model.
- bayes_tight and bayes_wide: the same with coefficient prior scale 0.5 and 10, for prior sensitivity.
- glm_matched: classical logistic regression on the same 10,000 records. This is the comparator.
- glm_full: classical logistic regression with the same predictors on all 28,173 training records, for context. It is scored on validation only, because it has seen the unused_training records.
MCMC: 4 chains, 2,000 iterations each, half warm-up, adapt_delta 0.95, fixed seed. P(Fail) for a record is the posterior mean of its failure probability, with a central 95% credible interval for that probability. No recalibration and no threshold tuning.

## Convergence gate
A Bayesian result is reported only if every parameter has R-hat at or below 1.01 and bulk and tail effective sample sizes of at least 400, with no divergent transition, no maximum-treedepth hit, and E-BFMI of at least 0.3 in every chain. If a fit fails, it is refitted once with twice the iterations; if it fails again it is reported as not converged, without posterior conclusions.

## Checks of the model itself
- Prior predictive: 1,000 draws from each prior, applied to the sampled records, to show what the prior implies before seeing outcomes.
- Posterior predictive: 1,000 replicated outcome sets for bayes_weak. Compare the replicated and observed Fail rate overall, by tenth of previous_exam_score, and by exam_difficulty. exam_difficulty is not in core_4, so a mismatch there would show a limit of that model.

## Metrics and decision rule
Primary: log-loss. Also Brier, ROC-AUC, average precision, calibration intercept and slope. Relative change = (bayes_weak - glm_matched)/glm_matched in log-loss, on validation and on unused_training. With a 1% practical margin: better if both changes are at or below -1%, worse if both are at or above +1%, practically similar if both are strictly inside +/-1%, otherwise mixed. The same rule describes bayes_tight and bayes_wide. The margin is a judgement made in advance. Paired record bootstrap (1,000 resamples) gives marginal 95% intervals for fixed fitted models; it ignores sampling of the 10,000 records and multiplicity.
Coefficients: posterior mean and 95% credible interval beside the classical estimate and 95% Wald interval. Computing time is reported for the same machine.

## Small-sample study
For sample sizes 100, 250 and 1,000, draw 20 class-stratified samples from the training partition. On each, fit glm, bayes_weak and bayes_tight with core_4 and score log-loss on validation. The prior "helps" at a size if the median relative change in log-loss against glm is at or below -1% and the Bayesian model wins in at least 15 of 20 samples. Classical fits with separation (a coefficient above 10 in absolute standardized size) are counted and kept. R-hat above 1.01 or any divergence is counted and shown; these fits are for prediction comparison only, and no coefficient from them is interpreted.

## Not done here
Naive Bayes is not fitted; slide statements about it stay a method discussion and must be labelled so. No cut-off or cost result is produced. Whatever the result, the frozen Phase 4 models are not replaced.
