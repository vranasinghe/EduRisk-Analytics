inf_num <- function(x) if (is.na(x)) "unavailable" else trimws(formatC(x, digits = 6, format = "g"))

inf_p <- function(x, label = "p (unadjusted)") {
  if (is.na(x)) return(paste(label, "unavailable"))
  stopifnot(is.finite(x), x >= 0, x <= 1)
  if (x == 0) {
    paste(label, "< 1e-15 (numerical zero; exact magnitude unavailable)")
  } else {
    paste0(label, " = ", inf_num(x))
  }
}

inf_df <- function(z) {
  if (is.na(z$df1) && is.na(z$df2)) return("")
  if (is.na(z$df2)) return(paste0("df=", inf_num(z$df1)))
  paste0("df=(", inf_num(z$df1), ", ", inf_num(z$df2), ")")
}

inf_ci_text <- function(z) {
  if (!is.finite(z$conf_low) || !is.finite(z$conf_high)) {
    reason <- if ("ci_reason" %in% names(z) && !is.na(z$ci_reason) && nzchar(z$ci_reason)) {
      z$ci_reason
    } else {
      z$ci_method
    }
    return(paste0("95% CI unavailable (", reason, ")"))
  }
  paste0("95% marginal CI [", inf_num(z$conf_low), ", ", inf_num(z$conf_high), "]")
}

inf_result_text <- function(z) {
  paste0(
    z$id,
    " / ",
    z$term,
    ": ",
    z$method,
    "; statistic=",
    inf_num(z$statistic),
    if (nzchar(inf_df(z))) paste0("; ", inf_df(z)) else "",
    "; effect=",
    inf_num(z$effect),
    " (",
    z$effect_label,
    "); ",
    inf_ci_text(z),
    "; ",
    inf_p(z$p_value),
    "; ",
    inf_p(z$p_holm_family, "p (Holm-adjusted within family)"),
    "; ",
    inf_p(z$p_holm_global, "p (Holm-adjusted globally)"),
    ". CI method: ",
    z$ci_method,
    "."
  )
}

inf_f04_warning <- function(a) {
  d <- a$diagnostics[a$diagnostics$id == "F04" & a$diagnostics$scenario == "available_case", ]
  n <- as.numeric(d$value[d$check == "min_cell_n"])
  ratio <- as.numeric(d$value[d$check == "residual_group_variance_ratio"])
  paste0(
    "F04 limitation: the binned stress × anxiety factorial model has a minimum observed cell size of ",
    inf_num(n),
    " and residual cell-variance ratio ",
    inf_num(ratio),
    " (about ",
    formatC(ratio, digits = 2, format = "f"),
    "). Sparse-cell imbalance and unequal residual variation weaken classical F/interval approximations; HC3 also remains asymptotic and cannot cure a cell with very few observations. ",
    "S02 keeps stress and anxiety continuous and centred: additive-model main-effect tests and a full bilinear interaction test have HC3 Wald sensitivity, while full-model coefficients have HC3 marginal intervals. ",
    "S02 targets a different functional form on the same synthetic cohort; it and F04 are not independent replications, and agreement does not validate the bins, prove independence, or establish causal effects."
  )
}

inf_write_report <- function(registry, a, manifest, root) {
  z <- a$results[a$results$scenario == "available_case" & a$results$scope == "primary", ]
  lines <- c(
    "# Statistical inference report",
    "",
    "Written by R/inference_reporting.R from computed results.",
    sprintf(
      "Validation: %d tests passed, %d failed, %d skipped. Statistical computation warnings captured: %d.",
      manifest$passed,
      manifest$failed,
      manifest$skipped,
      manifest$statistical_warnings
    ),
    "",
    "## Scope and interpretation",
    "This is exploratory, retrospective inference on synthetic data. Effects, intervals and p-values characterize the supplied generator realization under statistical reference assumptions, not real student outcomes or causal intervention effects. The finite synthetic file is observed in full; sampling uncertainty is a hypothetical superpopulation/model demonstration, not uncertainty about its arithmetic totals.",
    "All formal hypotheses were recorded before Phase 3 execution, after Phase 0/2 full-cohort exploration. None is prospectively preregistered; internal future splits cannot undo that exploratory exposure. Fail is the operational event in proportion analyses, and examination scores remain marks. No predictor approval, final split, predictive model selection, PCA, Bayesian fitting, policy tuning, Shiny, push or deployment was performed.",
    "",
    "## Main points",
    paste(
      "Available-case attendance by income:",
      inf_result_text(z[z$id == "M03", ]),
      "This estimates observed High-minus-Low attendance, not the older median-imputed estimand; the gap does not identify a causal socioeconomic intervention effect in real students."
    ),
    paste(
      "Internet comparison:",
      inf_result_text(z[z$id == "P02", ]),
      "The raw p-value and marginal interval suggest a difference under that single comparison, but the within-family Holm value exceeds .05. Do not retain an unqualified multiplicity-adjusted significance claim or infer benefit from internet provision."
    ),
    "School and gender contrasts must be read with their intervals and the all-gender omnibus, not as evidence of no bias. Difficulty and wellbeing relationships are synthetic associations. A non-significant interaction does not establish independent mechanisms. Missing-attendance identification bounds below show that the full-cohort gap needs assumptions about unobserved attendance.",
    "",
    "### Prominent F04 sparse-cell and heteroscedasticity warning",
    inf_f04_warning(a),
    "",
    "## Data used",
    "The original non-imputed undergraduate artifact is matched to fresh validated source filtering. Meaningful None categories remain observed. Primary analysis retains every IQR-flagged value. Per-analysis available cases use precisely the listed variables. Equality at an IQR fence is retained by strict-outside flagging in the labelled sensitivity only.",
    "",
    "## Complete hypothesis registry and primary statistical results",
    "Machine registry: config/inference_hypotheses.csv and outputs/inference/hypothesis_registry.csv. Frozen protocol/hash/time: docs/PHASE3_ANALYSIS_PROTOCOL.md and outputs/inference/registry_freeze.csv. H1 is two-sided departure from H0 for every entry. Group orientation is explicit; units come from the data dictionary.",
    "Primary results: outputs/inference/statistical_inference_results.csv (scenario=available_case, scope=primary). Stored numerical p-values are preserved; displayed numerical zeros use the conservative inequality p < 1e-15 (exact magnitude unavailable), accounting for underflow or cancellation. Nonzero p-values retain significant digits/scientific notation. Every p-value is labelled unadjusted or Holm-adjusted within family/globally. CIs are marginal 95% unless explicitly labelled simultaneous; multiplicity-adjusted p-values do not turn marginal intervals into simultaneous intervals. Unavailable intervals have blank numeric CSV endpoints, ci_status=unavailable and an explicit ci_reason; no zero-width interval is substituted.",
    ""
  )
  for (i in seq_len(nrow(registry))) {
    r <- registry[i, ]
    acc <- a$accounting[a$accounting$id == r$id & a$accounting$scenario == "available_case", ]
    lines <- c(
      lines,
      paste0(
        "### ",
        r$id,
        " — ",
        r$outcome,
        " by ",
        r$group_a,
        if (nzchar(r$group_b)) paste0(" × ", r$group_b) else ""
      ),
      paste("Origin:", r$origin),
      paste(
        "Cohort:",
        r$cohort,
        "Group restriction/order:",
        if (nzchar(r$levels)) r$levels else "All observed groups; ordered labels in groups.csv"
      ),
      paste("H0:", r$H0, "H1:", r$H1),
      paste("Estimand:", r$estimand),
      paste("Family:", r$family, "Missing-data rule:", r$missing_rule),
      sprintf(
        "Denominator: source n=%d; used n=%d; group-restriction exclusions=%d; missing-variable exclusions=%d; outlier exclusions=0.",
        acc$n_total,
        acc$n_used,
        acc$restriction_removed,
        acc$missing_removed
      )
    )
    zz <- z[z$id == r$id, ]
    for (j in seq_len(nrow(zz))) lines <- c(lines, paste0("- ", inf_result_text(zz[j, ])))
    if (r$id == "F04") lines <- c(lines, paste0("**", inf_f04_warning(a), "**"))
    lines <- c(
      lines,
      "Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.",
      ""
    )
  }
  lines <- c(
    lines,
    "## Assumptions and justified alternatives",
    "Record independence is an unverified generator/reference-model assumption. Unique IDs do not prove independent sampling. Clipping, bounded scores, large n, categorical imbalance and missingness constrain interpretation. Group summaries, expected cells, standardized residuals, cell n, skewness/kurtosis, residual quantiles, maximum leverage/Cook distance and seeded subsample Shapiro results are in groups.csv, cells.csv and diagnostics.csv. Shapiro is a shape diagnostic, not an acceptance gate. No unrelated Levene test certifies a future regression model.",
    "Welch tests avoid pooled-variance assumptions. Every one-way mean analysis has a Welch omnibus alternative. Factorial tests use additive-model main effects and full-model interactions; significant interactions limit additive summaries. All such tests have HC3 Wald alternatives. legacy.csv retains original order-dependent Type-I sums of squares, separately from the order-invariant primary nested tests. Levene equivalents use median-centred absolute deviations and do not require car.",
    "Partial eta-squared intervals invert the classical noncentral F reference and transform lambda/(lambda+df_error); these are approximate fixed-design intervals. Cramer V intervals invert noncentral chi-square only when the required endpoints exist and the reported interval contains its uncorrected plug-in estimate. For C07 in three scenarios, CDF(stat; df=2, ncp=0) is about 0.0184509, below the upper-limit target .025; the CDF decreases with noncentrality, so no nonnegative upper-limit root exists. Phase 3.1 replaces the former [0,0] with an explicitly unavailable CI, not an arbitrary widened interval. This is a mathematical boundary problem, not insufficient display precision or evidence of equality. The frozen historical protocol/amendment remains archived; its earlier zero-substitution allowance is superseded by docs/PHASE3_FINAL_VERIFICATION.md. Brown-Forsythe effect/interval describe deviation-scale groups rather than a variance ratio. HC3 omnibus effect intervals remain unavailable; robust coefficient intervals are exported for continuous models, while classical partial eta-squared is retained only as a descriptive effect alongside robust tests. No robust coverage guarantee is implied for classical intervals.",
    "",
    "### Observed diagnostics and alternative tests"
  )
  diag <- a$diagnostics[a$diagnostics$scenario == "available_case", ]
  select <- diag$check %in%
    c(
      "minimum_expected", "fraction_expected_below_5", "Shapiro_p", "residual_skewness",
      "residual_excess_kurtosis", "min_cell_n", "variance_ratio", "residual_group_variance_ratio",
      "max_abs_fitted_bin_residual_mean", "fitted_bin_residual_sd_ratio"
    )
  for (i in which(select)) {
    lines <- c(
      lines,
      sprintf(
        "- %s: %s. %s",
        diag$id[i],
        if (diag$check[i] == "Shapiro_p") {
          inf_p(as.numeric(diag$value[i]), "Shapiro p (unadjusted diagnostic)")
        } else {
          paste0(diag$check[i], "=", inf_num(as.numeric(diag$value[i])))
        },
        diag$note[i]
      )
    )
  }
  sh <- diag[diag$check == "Shapiro_p", ]
  rat <- diag[diag$check == "residual_group_variance_ratio", ]
  lines <- c(
    lines,
    sprintf(
      "Assessment: %d of %d seeded residual Shapiro diagnostics are below .05 (unadjusted diagnostic flags, not confirmatory findings). Normal reference assumptions are approximate; large n and clipping make p-values sensitive. Among models with multiple nonempty cells, residual variance ratios range from %s to %s. These ratios motivate reading Welch/HC3 alternatives rather than certifying homoscedasticity. Continuous-model fitted-decile residual means/spreads assess departures from linear/bilinear mean and constant-variance specifications; a small diagnostic is not proof of correct functional form. Fitted-decile checks are restricted to continuous models because categorical fitted means may differ only by floating-point noise.",
      sum(as.numeric(sh$value) < .05),
      nrow(sh),
      inf_num(min(as.numeric(rat$value))),
      inf_num(max(as.numeric(rat$value)))
    )
  )
  alt <- a$results[
    a$results$scenario == "available_case" & a$results$scope == "robust_sensitivity",
  ]
  for (i in seq_len(nrow(alt))) lines <- c(lines, paste0("- ", inf_result_text(alt[i, ])))
  lines <- c(
    lines,
    "",
    "## Continuous variables, categorization and contrasts",
    "Legacy F03/F04 use exactly cut(x,3) observed-range bins, preserved to reconcile the academic task. bins.csv records every expanded endpoint/internal boundary, and groups.csv records actual cells. These bins have no validated clinical or educational meaning and are not primary measurement recommendations. Continuous S01/S02 retain the original scales, centred before interactions; coefficients.csv reports HC3 standard errors and 95% intervals. Linear and bilinear form assumptions remain; conclusions are not nonlinear dose-response or causal claims. Bin sensitivity and continuous tests target different estimands and their p-values must not be treated as independent replications.",
    "All Tukey-Kramer difficulty contrasts and pairwise Welch alternatives are in posthoc.csv. Tukey intervals are simultaneous under the common-variance model; Welch intervals use Bonferroni >=95% simultaneous coverage and Holm p-values within the three contrasts."
  )
  for (i in seq_len(nrow(a$posthoc))) {
    r <- a$posthoc[i, ]
    label <- if (r$method == "Tukey-Kramer difficulty") {
      "p (Tukey-adjusted)"
    } else {
      "p (Holm-adjusted within 3 contrasts)"
    }
    lines <- c(
      lines,
      sprintf(
        "- %s: %s; difference=%s marks; 95%% simultaneous CI [%s, %s]; %s; %s.",
        r$method,
        r$comparison,
        inf_num(r$estimate),
        inf_num(r$conf_low),
        inf_num(r$conf_high),
        inf_p(r$p_adjusted, label),
        r$interval
      )
    )
  }
  lines <- c(
    lines,
    "",
    "## Missing-data and outlier sensitivity",
    "Each registry entry was rerun under four fixed scenarios: primary exact-variable available cases; complete cases for all six incomplete fields; cohort-specific median/explicit missing-category single imputation; and exclusion strictly beyond relevant continuous-variable type-7 1.5-IQR fences. Binary codes remain categories and are not excluded by continuous fences. accounting.csv records disjoint exclusions and denominators. These scenarios are exploratory robustness demonstrations, not identification of MCAR/MAR/MNAR or valid multiple imputation. Single imputation artificially treats replacements as known and understates uncertainty. Available-case inference may be biased by unobserved missingness mechanisms. IQR exclusion changes the target population and is never the primary analysis. See docs/PHASE3_PROTOCOL_AMENDMENTS.md for the validation-triggered binary-code correction and added descriptive diagnostics, identified as post-protocol implementation clarifications.",
    "All scenario statistics/effects/intervals/p-values/adjustments are in statistical_inference_results.csv. The comparison below reports each primary term across scenarios without choosing a preferred scenario by significance."
  )
  for (id in registry$id) {
    for (term in unique(z$term[z$id == id])) {
      zz <- a$results[a$results$id == id & a$results$term == term & a$results$scope == "primary", ]
      lines <- c(
        lines,
        paste0(
          "- ",
          id,
          " / ",
          term,
          ": ",
          paste(
            vapply(
              seq_len(nrow(zz)),
              function(i) {
                paste0(
                  zz$scenario[i],
                  " effect ",
                  inf_num(zz$effect[i]),
                  "; ",
                  inf_ci_text(zz[i, ]),
                  "; ",
                  inf_p(zz$p_holm_family[i], "p (Holm-adjusted within family)")
                )
              },
              character(1)
            ),
            collapse = "; "
          )
        )
      )
    }
  }
  bound <- a$bounds
  low <- bound$lower_mean[bound$group == "High"] - bound$upper_mean[bound$group == "Low"]
  high <- bound$upper_mean[bound$group == "High"] - bound$lower_mean[bound$group == "Low"]
  lines <- c(
    lines,
    sprintf(
      "Attendance range-only missing-value bounds for High minus Low population means: [%s, %s] percentage points. These are identification bounds allowing all missing attendance to vary over 40-100, not confidence intervals or plausible missingness estimates. They show what is not identified without missingness assumptions.",
      inf_num(low),
      inf_num(high)
    ),
    "",
    "## Multiplicity and practical interpretation",
    "Holm adjusts primary rows within declared families, including all factorial terms, with a global Holm column for additional caution. Variance diagnostics and sensitivity scopes have their own families and are not used to select primary tests. The two education-level pass tests are algebraically redundant views retained for original scope, not independent corroboration. Coefficient intervals are marginal; coefficient p-values are Holm-adjusted within scenario as a separate exploratory family. Small p-values in large synthetic samples do not establish practical importance. No clinical or educational minimal important difference was established.",
    "",
    "## How to run it again",
    "Run Rscript --vanilla scripts/run_analysis.R --step=inference. The code is in R/inference_registry.R, R/04_statistical_inference.R, R/inference_pipeline.R and R/inference_reporting.R; the checks are in tests/cases/inference_cases.R and tests/cases/reporting_correction_cases.R.",
    sprintf(
      "Measured run: %d registry hypotheses; %d result rows (including alternatives/scenarios); %d checks, %d PASS / %d FAIL / %d SKIP. Statistical elapsed seconds: %s.",
      manifest$registry_hypotheses,
      manifest$result_rows,
      manifest$tests,
      manifest$passed,
      manifest$failed,
      manifest$skipped,
      inf_num(manifest$elapsed_seconds)
    ),
    "Results of the checks are in outputs/inference/all_tests.csv.",
    "All statistical warnings are kept in statistical_warnings.csv.",
    "",
    "## Limits",
    "No prospective sampling frame, real-university external validation, timestamps, verified cutoff, clustering metadata, exact generator commit or real intervention evidence is available. Missing-data scenarios do not resolve nonignorable missingness. Confidence intervals use theoretical reference assumptions and cannot supply real-world validity to synthetic records. Robust alternatives reduce specified variance assumptions but do not establish independence, linearity or causal identification.",
    "The fits in this report explain associations. They are not prediction models."
  )
  writeLines(lines, file.path(root, "reports/inference_report.md"))
}
