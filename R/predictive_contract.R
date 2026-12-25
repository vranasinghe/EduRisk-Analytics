predictive_contract <- function() {
  p <- leakage_policy()
  p$availability_class <- "Potentially available but timing unverified"
  p$availability_class[p$role == "identifier"] <- "Identifier"
  p$availability_class[p$role == "cohort_selector"] <- "Explicitly excluded"
  p$availability_class[p$role %in% c("target", "outcome_derived")] <- "Outcome-derived"
  p$availability_class[p$role == "post_exam"] <- "Available only during or after examination"
  p$retrospective_eligible <- p$role == "candidate_predictor"
  p$strict_prospective_eligible <- FALSE
  p$scenario <- "Retrospective synthetic snapshot benchmark; no verified prediction date"
  p$proposed_cutoff <- "Four weeks before examination is an unverified future collection scenario only"
  p
}

predictive_settings <- function() {
  list(
    version = "phase4-v1",
    split_seed = 42L,
    fold_seed = 4301L,
    folds = 5L,
    normalize = FALSE,
    threshold = .5,
    bootstrap_seed = 9104L,
    bootstrap_B = 200L,
    regression = c("mean", "previous", "full", "step_aic"),
    classification = c("majority", "previous", "full"),
    scenario = "Retrospective synthetic snapshot benchmark",
    calibration = "Platt on training out-of-fold probabilities; validation selects only"
  )
}

predictive_protocol <- function() {
  c(
    "# Phase 4 predictive protocol — frozen before splitting/fitting",
    "Authorization: the user's attached Phase 4 request supersedes the original phase numbering and now includes MLR, GLM, diagnostics, calibration and one final test release. It does not authorize PCA, Bayesian, cost optimization, experiments, time series or Shiny.",
    "Prior Phase 3.1 gate: 132 passing cases. Preserve and re-execute all 132, including the 19 corrections beyond the request's historical 113. No baseline outputs are regenerated.",
    "Synthetic retrospective benchmark only: all 36 candidate predictors in the existing leakage policy are eligible for this labelled snapshot comparison. No variable is verified available at a four-week cutoff. No strict operational early-warning model can be certified. All eight identifier/cohort/target/derived/post-exam fields are excluded from both predictor sets, including both targets. No features are chosen using full-cohort correlations.",
    "Before data access, write/hash the 44-row feature contract and this protocol. Stratify undergraduate 70/15/15 by pass_status with seed 42; per class use floor(.7*n), floor(.15*n), remainder test. Save IDs/source rows and immutable manifest independently. Five balanced training-only stratified folds, seed 4301. Previous full-cohort EDA/inference means this is an internal held-out benchmark, not external or completely unexplored validation.",
    "Reuse Phase 1 fit/apply preprocessing with explicit retrospective authorization. Fit medians/category levels in each analysis fold only; add numeric missing indicators; categorical missing level/dummy retained if observed in training. Novel categories deterministically fall back to the first observed training reference (no estimable unseen coefficient), with flags in raw encoding; zero-variance and linearly dependent columns are dropped using training QR only. A separate column map records original categories, references and exclusions. No target transform. OLS/GLM do not require normalization; default FALSE, optional numeric-only scaling implemented and tested with training means/SDs.",
    "Regression candidates: training mean, previous-score-only, full eligible MLR, backward AIC. Backward Gaussian AIC uses cached training crossproducts and exact one-column drop RSS increments, independently verified against MASS::stepAIC on deterministic fixtures; full fitting/selection repeats inside every fold. This replaces the original bidirectional stepwise search with prespecified backward-only search for resource control. Dummy contrasts are individual candidate terms; categorical blocks are not jointly selected. Post-selection inference is nominal/exploratory.",
    "Classification: training majority hard label with training failure prevalence for probability metrics, previous-score-only and full eligible binomial GLM. Response is explicitly integer 1{Fail}; never rely on factor order. No regularization dependency is installed for optional models. All candidates share splits/folds. Metrics use a fixed .50 failure-risk threshold; no threshold optimization.",
    "Selection criterion frozen: mean of five-fold mean RMSE and validation RMSE for regression; mean of CV mean log-loss and validation log-loss for classification. Lowest criterion wins; deterministic candidate-order ties. Training only fits final candidates; no train+validation refit. Validation is selection evidence and is not an unbiased final assessment.",
    "Calibration: fit Platt logistic recalibration on the selected classifier's training out-of-fold predictions only. Compare on validation; select Platt only if validation log-loss is smaller and Brier is no worse. Otherwise keep uncalibrated. No test selection/refitting. Export apparent calibration-fit source and evaluation limits. Test intercept/slope fits are evaluation summaries only and never change saved prediction models.",
    "Final release after pretest invariants pass: serialize chosen model/recipes/calibrator, selection evidence and evaluation settings; hash freeze manifest. Write a once-only evaluation-started receipt before reading test vault. Evaluate frozen chosen models and prespecified mean/prior-score/majority baselines in this one batch. No post-test revisions, calibration, policy selection or PCA/Bayesian comparisons on this same test as if untouched. Later development requires external data for a fresh final test.",
    "Regression RMSE/MAE in marks; R2=1-SSE/SST with assessment-sample mean for SST, NA for constant outcomes. Do not clip predictions or normalize target. lm 95% prediction intervals assume linear specification/common residual variance and approximate normality; report empirical coverage/width/out-of-range predictions without guarantees. No adjusted test R2 or MAPE. AIC/BIC only on same training sample/response.",
    "Failure metrics: accuracy, Fail recall/precision/F1, specificity/balanced accuracy, ROC rank AUC with ties, average precision (step-integral PR-AUC with ties grouped), log-loss (epsilon=1e-15), Brier, confusion counts and prevalence. Precision is NA when no alerts. Calibration: intercept-in-the-large with slope fixed at 1 and joint slope; undefined constant forecasts explicitly labelled. Reliability bins fixed [0,.1,...,1]. All figures/captions label synthetic retrospective data.",
    "Final uncertainty: 200 paired record bootstrap resamples of fixed test predictions, seed 9104, percentile marginal 95% intervals; no model refit. This conditions on fitted models and excludes training/selection and synthetic-to-real uncertainty. Wilson interval for test prevalence. Training CV fold SD describes resampling variability, not independent-replicate confidence intervals.",
    "Diagnostics before release: training residual/fitted, QQ, scale-location, leverage/Cook, numeric-column VIFs (not categorical GVIFs), auxiliary squared-residual LM and RESET-style sensitivity, HC3 coefficient SEs, observation-level influence flags retained. GLM convergence/boundary probabilities, deviance/Pearson residuals, leverage/Cook, case deletion DFBETAs and coefficient Wald summaries; empirical linearity checks via grouped residuals. No automatic observation deletion. Calibration/synthetic/cutoff limitations persist.",
    "Saved artifacts must reproduce predictions after RDS round trip. APIs require an exact predictor schema, validate types/ranges and reject reserved tokens, preserve None and handle novel categories explicitly. Original inputs/non-imputed cohort are never overwritten. Reruns use frozen cached artifacts and final evaluation receipt; they do not silently release the test again.",
    "References: https://stat.ethz.ch/R-manual/R-patched/library/stats/html/predict.lm.html ; https://stat.ethz.ch/R-manual/R-patched/library/stats/html/glm.html ; https://stat.ethz.ch/R-manual/R-patched/library/stats/html/extractAIC.html ."
  )
}
