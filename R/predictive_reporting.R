p4_metric_lines <- function(table, label) {
  unlist(lapply(seq_len(nrow(table)), function(i) {
    z <- table[i, ]
    n <- intersect(
      c(
        "rmse", "mae", "r2", "pi_coverage", "pi_mean_width", "out_of_range", "accuracy",
        "fail_recall", "fail_precision", "specificity", "fail_f1", "balanced_accuracy", "roc_auc",
        "pr_auc_average_precision", "log_loss", "brier", "tp", "fp", "tn", "fn", "prevalence",
        "citl", "slope"
      ),
      names(z)
    )
    paste0(
      "- ",
      label,
      " / ",
      z$configuration,
      if ("partition" %in% names(z)) paste0(" / ", z$partition) else "",
      ": ",
      paste(vapply(n, function(k) paste0(k, "=", inf_num(z[[k]])), character(1)), collapse = "; "),
      "."
    )
  }))
}

p4_write_reports <- function(root, developed, evaluation, diagnostics, split, manifest) {
  out <- file.path(root, "outputs/models")
  reg <- developed$final_regression
  cl <- developed$final_classification
  settings <- predictive_settings()
  contract <- predictive_contract()
  model_manifest <- do.call(rbind, lapply(c("regression", "classification"), function(kind) {
    m <- if (kind == "regression") reg else cl
    data.frame(
      kind = kind,
      configuration = m$configuration,
      family = if (kind == "regression") "Gaussian OLS" else "Binomial logistic",
      scenario = m$scenario,
      training_n = length(m$training_ids),
      raw_predictors = length(m$recipe$predictors),
      encoded_terms = length(stats::coef(m$fit)) - 1,
      formula = paste(deparse(stats::formula(m$fit)), collapse = " "),
      calibration = if (kind == "classification" && !is.null(m$calibrator)) {
        "OOF Platt selected on validation"
      } else {
        "none"
      },
      synthetic = TRUE
    )
  }))
  write_table(model_manifest, file.path(out, "model_manifest.csv"))
  for (kind in c("regression", "classification")) {
    m <- if (kind == "regression") reg else cl
    write_table(m$recipe$column_map, file.path(out, paste0(kind, "_column_manifest.csv")))
  }
  # AIC/BIC comparisons only for fits to exactly the same training target/records.
  ic <- do.call(rbind, lapply(names(developed$models$regression), function(n) {
    m <- developed$models$regression[[n]]
    data.frame(
      configuration = n,
      n = stats::nobs(m$fit),
      aic = stats::AIC(m$fit),
      bic = stats::BIC(m$fit),
      scope = "same training records and marks response only",
      synthetic = TRUE
    )
  }))
  write_table(ic, file.path(out, "training_information_criteria.csv"))
  lines <- c(
    "# Predictive modelling report — synthetic retrospective benchmarks",
    "",
    "Generated from saved results. No prospective student-outcome or causal intervention claim is made.",
    "",
    "## 1. Predictive objectives",
    "Estimate examination score in marks and P(Fail) for the validated undergraduate snapshot. Positive event is Fail=1. The PCA, Bayesian and cost policy work has its own reports.",
    "",
    "## 2. Synthetic-data limitations",
    "All records are synthetic, with clipping/calibration, implausible undergraduate ages and missing covariates. Prior full-cohort EDA/inference exposed this dataset; the holdout is internal, not completely independent of previous exploration or external validation. Coefficients describe conditional synthetic associations and cannot quantify marks gained by intervention. No accuracy or calibration metric establishes real-world utility, fairness or safety.",
    "",
    "## 3. Feature availability contract",
    "config/phase4_feature_contract.csv records all 44 variables and the timing/leakage classification. No student-level timestamps verify a pre-exam cutoff. The four-week scenario is only a future data-collection proposal. All 36 existing candidate fields are eligible for a retrospective snapshot comparison; zero are certified strict prospective predictors. Both outcomes, ID, education cohort, grades/performance band and examination response counts are excluded from both models. Final attendance/assignment/practice totals, preparation days and difficulty are timing-unverified retrospective variables. Global early-warning eligibility remains FALSE.",
    "",
    "## 4. Dataset partitioning",
    sprintf(
      "Deterministic seed %d: training %d, validation %d, final test %d. Stratification uses pass_status only to assign membership. Per class allocate floor(0.70*n), floor(0.15*n), remainder test. Actual IDs/source rows are in split_manifest.csv; training fold IDs in fold_manifest.csv (five folds, seed %d). No overlap and complete coverage were tested.",
      settings$split_seed,
      manifest$train,
      manifest$validation,
      manifest$test,
      settings$fold_seed
    ),
    "The split manifest's source_row indexes the validated non-imputed undergraduate cohort, not the original 100,000-row CSV. Student IDs provide the cross-source key.",
    "",
    "## 5. Leakage prevention",
    "Feature contract/settings were frozen before splits/fits (protocol_freeze.csv). Development functions receive training and validation only. The test vault is inaccessible through selection/preprocessing interfaces and its contents are read for final evaluation only after the model/evaluation freeze. Reading pass_status for initial stratification is the specified exception. evaluation_freeze.csv hashes selected models, recipes, development/baselines, split/fold manifests and test vault. evaluation_receipt.rds records one completed release before data access. Future reruns verify hashes and reuse test_evaluation.rds without a second release.",
    "",
    "## 6. Preprocessing",
    "Each CV fold and final training fit independently learns numeric medians, factor levels and reference coding through R/missing_data.R. Missing values are not dropped; None remains a real category. Numeric missing indicators and observed categorical missing levels are encoded. Novel categories map deterministically to the saved training reference because unseen dummy coefficients are not estimable; raw novelty flags are retained in encoding metadata but zero-variance flags cannot acquire coefficients. Zero-variance and dependent columns are identified on training only. Column manifests record each retained/dropped encoding. No normalization is needed for OLS/GLM; the optional numeric-only scaling path is tested. Outcomes are never normalized or imputed. Recipes store training IDs and can be audited in cv_recipes.rds.",
    "",
    "## 7. Cross-validation",
    "Five stratified training folds are shared across candidates. All imputation/encoding/selection is repeated inside analysis folds. cv_regression.csv, cv_classification.csv, cv_oof.csv, cv_audit.csv and cv_stepwise_trace.csv are executed evidence; fold SD describes variability, not independent-replicate uncertainty. Cached crossproduct backward AIC is tested against MASS::stepAIC on independent fixtures; it is backward-only, replacing the original bidirectional search for reproducible resource control. Individual dummy terms may be selected separately, so factor-level interpretations and post-selection p-values need caution."
  )
  for (i in seq_len(nrow(developed$selection))) {
    z <- developed$selection[i, ]
    lines <- c(
      lines,
      sprintf(
        "- %s / %s: CV mean %s=%s, fold SD=%s; validation=%s; frozen selection criterion=%s.",
        z$kind,
        z$configuration,
        z$metric,
        inf_num(z$cv_mean),
        inf_num(z$cv_sd),
        inf_num(z$validation),
        inf_num(z$criterion)
      )
    )
  }
  lines <- c(
    lines,
    "",
    "## 8. Regression benchmarks",
    p4_metric_lines(developed$performance$regression, "Regression"),
    paste(
      "Chosen regression configuration:",
      reg$configuration,
      "Formula:",
      paste(deparse(stats::formula(reg$fit)), collapse = " ")
    ),
    "Metrics: RMSE/MAE in marks; R2=1-SSE/SST (assessment mean defines SST). No adjusted test R2 or primary MAPE. Training information criteria compare the same training sample/response only; they are not test metrics. Coefficients/SEs/nominal marginal CIs and HC3 sensitivity are in regression_coefficients.csv. Full and stepwise coefficient uncertainty ignores adaptive selection; nominal post-selection inference is exploratory.",
    "",
    "## 9. Regression diagnostics",
    "In short: the marks model breaks two assumptions. The spread of its errors is uneven, and it misses a curve. The [statistical review](statistical_review.md) gives their size in marks, and the [model comparison](model_comparison.md) shows what curved inputs would change.",
    "Training-only residual/fitted, Q-Q, scale-location, leverage/Cook charts and full observation summaries are exported. Individual encoded-column VIFs are not categorical GVIFs. High leverage or Cook flags retain all records. An auxiliary squared-residual LM and RESET-style fitted-square/cube test check specified variance/mean departures; they cannot certify all assumptions. HC3 provides coefficient sensitivity, not robust prediction intervals. Classical lm prediction intervals assume suitable linear form, common residual variance and approximately normal errors; empirical coverage does not validate external coverage. Scores and intervals are unbounded, remain in marks, and are not clipped to improve metrics."
  )
  for (i in seq_len(nrow(diagnostics$regression$summary))) {
    z <- diagnostics$regression$summary[i, ]
    lines <- c(
      lines,
      paste0(
        "- ",
        z$metric,
        ": ",
        if (grepl("_p$", z$metric)) {
          inf_p(z$value, "p (unadjusted diagnostic)")
        } else {
          inf_num(z$value)
        },
        "."
      )
    )
  }
  diag_value <- function(n) {
    diagnostics$regression$summary$value[diagnostics$regression$summary$metric == n]
  }
  lines <- c(
    lines,
    paste0(
      "Diagnostic assessment: the squared-residual auxiliary test has ",
      inf_p(diag_value("heteroscedasticity_p")),
      " and RESET-style mean-specification test has ",
      inf_p(diag_value("reset_p")),
      ". These are exploratory assumption flags after selection, not proof that classic assumptions hold. HC3 addresses coefficient variance sensitivity but cannot repair mean misspecification or make the classic prediction intervals robust. Influence flags identify observations for sensitivity review; none was removed. No model was revised in response to final test results."
    )
  )
  for (kind in c("regression", "classification")) {
    v <- diagnostics[[kind]]$vif
    v <- v[is.finite(v$vif), ]
    if (nrow(v)) {
      top <- v[which.max(v$vif), ]
      lines <- c(
        lines,
        paste0(
          "- ",
          kind,
          " largest individual-column VIF: ",
          top$column,
          " = ",
          inf_num(top$vif),
          ". Correlated encoded predictors can destabilize separate conditional coefficients; VIF is not a causal or predictive-validity certificate. No post-test variable removal was performed."
        )
      )
    }
  }
  for (id in c(
      "regression_residuals", "regression_qq", "regression_scale_location", "regression_influence"
    )) {
    lines <- c(
      lines,
      paste0("![Synthetic training diagnostic: ", id, "](../outputs/models/figures/", id, ".png)")
    )
  }
  lines <- c(
    lines,
    "",
    "## 10. Classification benchmarks",
    p4_metric_lines(developed$performance$classification, "Classification"),
    paste("Chosen raw classifier:", cl$configuration),
    "Majority baseline always uses training prevalence for probability scoring and training majority for class prediction. Exact assessment majority accuracy and failure prevalence are calculated separately per split. Previous-score and full logistic share folds/partitions with MLR. No grade, exam score or post-exam response predictor is used. Numeric Fail=1 response avoids factor-order ambiguity.",
    "",
    "## 11. Classification evaluation",
    "All class metrics use fixed P(Fail)>=0.50. Fail recall/precision/F1, specificity, balanced accuracy, ROC-AUC, PR-AUC, Brier, log-loss and counts are exported. PR-AUC here means average precision (recall-step integral, ties grouped), not trapezoidal interpolation. Precision is unavailable when no alerts. Log-loss clips probabilities only for numerical evaluation at 1e-15; forecasts are not changed for scoring advantage. GLM diagnostic tables include convergence, near-boundary probabilities, deviance/Pearson residuals, leverage/Cook and DFBETAs. Residual charts assess mean/variance form; linear log-odds remains an assumption. Bernoulli residual normality is not required."
  )
  for (i in seq_len(nrow(diagnostics$classification$summary))) {
    z <- diagnostics$classification$summary[i, ]
    lines <- c(lines, paste0("- ", z$metric, ": ", inf_num(z$value), "."))
  }
  for (id in c(
      "classification_residuals", "classification_scale_location", "classification_influence"
    )) {
    lines <- c(
      lines,
      paste0("![Synthetic training diagnostic: ", id, "](../outputs/models/figures/", id, ".png)")
    )
  }
  lines <- c(
    lines,
    "",
    "## 12. Calibration",
    "Platt recalibration is fitted to training out-of-fold probabilities only. Validation chooses it only if log-loss decreases and Brier is no worse. This is a validation-selected calibration comparison, with no test-based fitting/selection. Coefficients and fit-source IDs are saved in development.rds. Reliability bins are fixed 0.1-wide; observed bin intervals are marginal Wilson intervals. Calibration intercept-in-the-large fixes slope=1; joint slope estimates may be undefined for constant forecasts. Test calibration regressions summarize assessment only and never update saved probabilities."
  )
  for (i in seq_len(nrow(developed$calibration_comparison))) {
    z <- developed$calibration_comparison[i, ]
    lines <- c(
      lines,
      sprintf(
        "- Validation %s: log-loss=%s, Brier=%s, chosen=%s.",
        z$method,
        inf_num(z$log_loss),
        inf_num(z$brier),
        z$chosen
      )
    )
  }
  delta <- developed$calibration_comparison$log_loss[1] -
    developed$calibration_comparison$log_loss[2]
  lines <- c(
    lines,
    paste0(
      "Validation log-loss improvement from the candidate calibration is ",
      inf_num(delta),
      ". Apply the frozen selection rule as written; a tiny improvement is not evidence of a practically meaningful calibration gain. Raw and chosen test summaries are reported without selecting between them after test release."
    )
  )
  lines <- c(
    lines,
    "",
    "## 13. Model selection",
    "The frozen criterion equally averages training-CV mean and validation RMSE (regression) or log-loss (classification). Lowest criterion wins with deterministic candidate-order ties; selection.csv contains all values. Final candidates are trained on training only, with no training+validation refit. Validation is selection evidence and not unbiased final performance. Optional ridge/LASSO/regularized GLM were omitted to avoid nonessential dependencies; this is not a claim they cannot improve the benchmark.",
    "",
    "## 14. Final held-out test performance",
    sprintf(
      "Final test: %d records, %d Fail, %d Pass; Fail prevalence=%s, Wilson 95%% interval [%s,%s]. This test has been consumed once.",
      evaluation$population$n,
      evaluation$population$fail,
      evaluation$population$pass,
      inf_num(evaluation$population$fail_prevalence),
      inf_num(evaluation$population$fail_prevalence_low),
      inf_num(evaluation$population$fail_prevalence_high)
    ),
    p4_metric_lines(evaluation$regression, "Frozen test regression"),
    p4_metric_lines(evaluation$classification, "Frozen test classification"),
    "test_uncertainty.csv contains 200 seeded paired-record bootstrap percentile marginal intervals for fixed predictions. They omit training/selection uncertainty and external/synthetic uncertainty. No model was retuned after assessment. test_predictions.csv, test_curves.csv, test_reliability.csv and test_calibration_comparison.csv support figures, confusion counts and calibration. Final selected plus prespecified baselines were evaluated in one batch. Test failures requiring new model development would require an external independent test for fresh final assessment."
  )
  uncertainty <- evaluation$uncertainty[
    evaluation$uncertainty$configuration == "selected" &
      evaluation$uncertainty$metric %in% c("rmse", "mae", "r2", "roc_auc", "pr_auc_average_precision", "log_loss", "brier", "fail_recall", "fail_precision"),

  ]
  for (i in seq_len(nrow(uncertainty))) {
    z <- uncertainty[i, ]
    lines <- c(
      lines,
      sprintf(
        "- %s %s: %s; marginal bootstrap 95%% CI [%s, %s] (%d valid resamples).",
        z$kind,
        z$metric,
        inf_num(z$estimate),
        inf_num(z$conf_low),
        inf_num(z$conf_high),
        z$valid_resamples
      )
    )
  }
  sel_r <- developed$selection[
    developed$selection$kind == "regression" & developed$selection$configuration == reg$configuration,

  ]
  sel_c <- developed$selection[
    developed$selection$kind == "classification" & developed$selection$configuration == cl$configuration,

  ]
  r <- evaluation$regression[evaluation$regression$configuration == "selected", ]
  c <- evaluation$classification[evaluation$classification$configuration == "selected", ]
  lines <- c(
    lines,
    sprintf(
      "Selected regression test RMSE minus CV mean=%s marks and minus validation RMSE=%s marks. Selected classifier test log-loss minus raw classifier CV mean=%s and minus raw validation log-loss=%s; the chosen test classifier may additionally use the validation-selected calibrator, so these are different probability configurations when recalibration was selected.",
      inf_num(r$rmse - sel_r$cv_mean),
      inf_num(r$rmse - sel_r$validation),
      inf_num(c$log_loss - sel_c$cv_mean),
      inf_num(c$log_loss - sel_c$validation)
    ),
    sprintf(
      "Interpretation: %d test score predictions are outside 0-100 and remain unclipped. The default classifier misses %d of %d synthetic failures while generating %d false alerts. Accuracy alone does not establish an effective early-warning service; no alternative threshold was chosen in this phase.",
      r$out_of_range,
      c$fn,
      evaluation$population$fail,
      c$fp
    )
  )
  for (id in c("test_score_predictions", "test_roc", "test_precision_recall", "test_calibration")) {
    lines <- c(
      lines,
      paste0("![Synthetic frozen test evidence: ", id, "](../outputs/models/figures/", id, ".png)")
    )
  }
  lines <- c(
    lines,
    "",
    "## 15. Operational limitations",
    "There is no validated prospective feature set or measurement date, no independent real-university cohort, no intervention trial, no policy/cost optimization and no deployed dashboard. High accuracy and close train/test metrics do not establish zero overfitting, no generalization risk or actionable causal gains. Missing-category/novel fallback, imputation compression, linear form, correlated predictors, synthetic clipping and conventional intervals limit reliability. Use only as a transparent statistical demonstration.",
    "",
    "## 16. Use of the test set",
    "The test set was released once, for the evaluation in this report. An earlier coursework script had already used the same undergraduate records with another split, so these records were not completely new: see [the history](../docs/test_set_history.md). The later PCA and Bayesian comparisons use training folds and validation records. The cost policy report scores the test set a second time and labels it as a repeat. New methods need new, independent data for a final evaluation.",
    "",
    "## How to run it again",
    sprintf(
      "Checks: %d; %d PASS, %d FAIL, %d SKIP. Run Rscript --vanilla scripts/run_analysis.R --step=models. The saved models and the saved test evaluation are reused; hashes of the split, the models and the evaluation are under outputs/models.",
      manifest$new_tests,
      manifest$passed,
      manifest$failed,
      manifest$skipped
    ),
    "To use the saved models, source scripts/predict_saved_models.R and call load_saved_predictive_models(root). Then use predict_exam_score() or predict_failure_probability() with the required input columns. Unknown columns, types and ranges are rejected. Loading a model never fits one.",
    "Method references: [R predict.lm](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/predict.lm.html), [R glm](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/glm.html), [R extractAIC](https://stat.ethz.ch/R-manual/R-patched/library/stats/html/extractAIC.html)."
  )
  writeLines(lines, file.path(root, "reports/predictive_modelling_report.md"))
}
