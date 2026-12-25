# Fixed before the first Phase 3 statistical result is generated.
inference_registry <- function() {
  rows <- list()
  add <- function(id, kind, y, a, b = "", levels = "", cohort = "undergraduate", family, source) {
    rows[[length(rows) + 1L]] <<- data.frame(
      id = id,
      kind = kind,
      outcome = y,
      group_a = a,
      group_b = b,
      levels = levels,
      cohort = cohort,
      family = family,
      source = source,
      origin = "Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA",
      missing_rule = "Available cases for exactly the listed variables; no imputation; retain IQR flags",
      stringsAsFactors = FALSE
    )
  }
  add(
    "M01",
    "welch",
    "exam_score",
    "school_type",
    levels = "Private|Public",
    family = "means",
    source = "R:690-692; slide 18"
  )
  add(
    "M02",
    "welch",
    "exam_score",
    "gender",
    levels = "Female|Male",
    family = "means",
    source = "R:695-696; slide 18; excludes Other only for historical contrast"
  )
  add(
    "M03",
    "welch",
    "attendance_percentage",
    "family_income",
    levels = "High|Low",
    family = "means",
    source = "R:699-700; slide 16"
  )
  add(
    "M04",
    "welch",
    "practice_tests_completed",
    "pass_status",
    levels = "Fail|Pass",
    family = "means",
    source = "R:703; slide 16"
  )
  add(
    "M05",
    "welch",
    "assignment_completion_rate",
    "pass_status",
    levels = "Fail|Pass",
    family = "means",
    source = "R:706; slide 16"
  )
  add(
    "M06",
    "welch",
    "exam_score",
    "education_level",
    levels = "High School|Undergraduate",
    cohort = "full",
    family = "cohort_context",
    source = "R:248"
  )
  add(
    "P01",
    "proportion",
    "pass_status",
    "urban_rural",
    family = "proportions",
    source = "R:710-714; slide 17; three groups"
  )
  add(
    "P02",
    "proportion",
    "pass_status",
    "internet_access",
    levels = "1|0",
    family = "proportions",
    source = "R:717-721; slide 17"
  )
  add(
    "P03",
    "proportion",
    "pass_status",
    "education_level",
    levels = "High School|Undergraduate",
    cohort = "full",
    family = "cohort_context",
    source = "R:253-257"
  )
  pairs <- list(
    c("study_environment", "performance_level"),
    c("school_type", "pass_status"),
    c("study_method", "motivation_level"),
    c("revision_frequency", "pass_status"),
    c("sleep_quality", "pass_status"),
    c("education_level", "pass_status"),
    c("education_level", "performance_level")
  )
  for (i in seq_along(pairs)) {
    add(
      sprintf("C%02d", i),
      "chi",
      pairs[[i]][2],
      pairs[[i]][1],
      cohort = if (i > 5) "full" else "undergraduate",
      family = if (i > 5) "cohort_context" else "categorical",
      source = if (i > 5) "R:260-264" else "R:724-736; slide 18"
    )
  }
  lev <- list(
    c("exam_score", "family_income"), c("study_hours_per_day", "school_type"),
    c("exam_score", "revision_frequency"), c("exam_score", "education_level")
  )
  for (i in seq_along(lev)) {
    add(
      sprintf("L%02d", i),
      "levene",
      lev[[i]][1],
      lev[[i]][2],
      cohort = if (i == 4) "full" else "undergraduate",
      family = "variance_diagnostics",
      source = if (i == 4) "R:268" else "R:740-746; slide 19"
    )
  }
  one <- list(
    c("exam_score", "exam_difficulty"),
    c("exam_score", "parent_education"),
    c("attendance_percentage", "class_participation"),
    c("exam_score", "gender")
  )
  for (i in seq_along(one)) {
    add(
      sprintf("A%02d", i),
      "oneway",
      one[[i]][1],
      one[[i]][2],
      family = "omnibus_means",
      source = if (i == 4) {
        "Phase 3 exploratory inclusion of Other gender"
      } else {
        "R:751-759; slide 20"
      }
    )
  }
  two <- list(
    c("exam_score", "exam_difficulty", "school_type"),
    c("exam_score", "family_income", "motivation_level"),
    c("exam_score", "class_participation", "time_management_score"),
    c("exam_score", "stress_level", "exam_anxiety_level"),
    c("exam_score", "education_level", "exam_difficulty")
  )
  for (i in seq_along(two)) {
    add(
      sprintf("F%02d", i),
      if (i %in% c(3, 4)) "binned_factorial" else "factorial",
      two[[i]][1],
      two[[i]][2],
      two[[i]][3],
      cohort = if (i == 5) "full" else "undergraduate",
      family = if (i == 5) "cohort_context" else "factorial",
      source = "R:271-273,762-771; slide 20; additive main effects plus interaction"
    )
  }
  add(
    "S01",
    "continuous",
    "exam_score",
    "class_participation",
    "time_management_score",
    family = "continuous_sensitivity",
    source = "Continuous replacement sensitivity for F03"
  )
  add(
    "S02",
    "continuous",
    "exam_score",
    "stress_level",
    "exam_anxiety_level",
    family = "continuous_sensitivity",
    source = "Continuous replacement sensitivity for F04"
  )
  r <- do.call(rbind, rows)
  r$estimand <- ifelse(
    r$kind == "welch",
    "Mean(first named group) minus mean(second), in outcome units",
    ifelse(
      r$kind == "proportion",
      "Failure risk difference first minus second for two groups; Cramer V for three-group omnibus",
      ifelse(
        r$kind == "chi",
        "Cramer V for categorical association",
        ifelse(
          r$kind == "levene",
          "Partial eta-squared for median-centred absolute deviations; not proof of equal variance",
          "Partial eta-squared for stated term; additive main effects and full-model interaction tested separately"
        )
      )
    )
  )
  r$H0 <- ifelse(
    r$kind == "welch",
    "Population mean difference = 0",
    ifelse(
      r$kind == "proportion",
      "Failure probabilities equal across listed groups",
      ifelse(
        r$kind == "chi",
        "Joint distribution factorizes (independence)",
        ifelse(
          r$kind == "levene",
          "Mean absolute deviations from group medians equal",
          "Specified term coefficients jointly zero in stated model"
        )
      )
    )
  )
  r$H1 <- "Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation"
  r$adjustment <- "Holm within declared family across primary available-case rows; global Holm also exported; diagnostics separate; sensitivity not selection"
  r
}

inference_protocol <- function() {
  c(
    "# Phase 3 hypothesis and analysis protocol",
    "Registry version 1; created before Phase 3 result generation on 24 November 2026 (Asia/Colombo).",
    "All hypotheses are exploratory retrospective analyses of synthetic data. Prior full-cohort EDA and historical Phase 0 reproductions preclude prospective preregistration or completely untouched exploratory independence.",
    "The code-generated registry is frozen/copied and hashed before statistical execution. Two-sided alpha .05 is a reporting convention. No equivalence margin or fairness estimand has been specified; non-rejection cannot establish equality, independence, fairness or causal impact.",
    "Primary cohort: validated non-imputed undergraduates; full-source education-level comparisons are separate context. Exact-variable available cases define each estimand. All analysis denominators, exclusions and group summaries are exported. None is a meaningful category. Missingness is not assumed MCAR/MAR/MNAR.",
    "Welch t tests use unpooled standard errors and mean differences with 95% t intervals. Failure is the operational event; two-group risk differences use Newcombe hybrid Wilson 95% intervals. prop.test(correct=FALSE) preserves the original omnibus method; geography has three groups, not two. All-group failure proportions receive Wilson intervals. Categorical associations use Pearson chi-square (Yates only for original 2x2 chi-square calls), expected cells and standardized residuals. Sparse tables use fixed-margin Monte Carlo p-values (seed 303, B=9999). Cramer V and noncentral chi-square intervals use the uncorrected statistic.",
    "Brown-Forsythe is an explicit median-centred Levene equivalent using absolute deviations and a one-way ANOVA, with diagnostic eta-squared and approximate interval; no car dependency or claim car::leveneTest ran. It tests those spreads only, not future regression residuals.",
    "One-way ANOVA is retained with partial eta-squared and an approximate noncentral-F interval. Welch one-way alternatives and pairwise Welch contrasts are always exported. Tukey-Kramer comparisons for difficulty preserve the academic method, with simultaneous 95% intervals; unequal variances/imbalance limit its coverage. Welch pairwise comparisons with Bonferroni simultaneous intervals and Holm p-values provide sensitivity.",
    "Factorial primary rows are order-invariant nested-model tests: each main effect in an additive model, plus interaction comparing full and additive models. Additive effects average over an assumed no-interaction structure and need caution when interaction is present. Original sequential Type-I ANOVA rows are retained separately and do not replace these estimands. HC3 robust Wald F sensitivity is always reported; inferential linear fits are cross-sectional explanatory tests, never Phase 4 predictive models.",
    "F03/F04 equal-width 3-bin transformations exactly retain original cut(x,3) semantics including 0.1% endpoint expansion; actual breaks and cell counts are exported. They are academic legacy sensitivities without clinical cutoffs, lose information, and depend on observed range. S01/S02 keep time management, stress and anxiety continuous, centred before interaction, with HC3 coefficient intervals and linearity caveats. No default categorization is endorsed.",
    "Primary records are never removed for IQR flags. A labelled sensitivity excludes values strictly outside per-variable type-7 1.5-IQR fences for the variables of that analysis only; values exactly on boundaries remain. Additional sensitivity uses complete cases for six originally incomplete fields, and a clearly labelled retrospective single median/explicit missing category scenario for the six fields (not a predictive preprocessing recipe or valid uncertainty propagation). Results across scenarios are not independent replications and are not selected by significance.",
    "Holm adjustments cover all primary rows within family, including factorial terms. A global Holm column is additional caution across all primary rows; repeated cohort proportion/chi-square tests are explicitly redundant. Tukey and pairwise comparisons have their own declared families. CIs are marginal 95% except labelled simultaneous contrasts. Partial eta-squared/Cramer V intervals invert noncentral reference distributions with boundary truncation at zero and are model-based approximations, not robust coverage guarantees. No uncertainty here validates synthetic-to-real transportability.",
    "Residual diagnostics include group variances, cell counts, residual quantiles, skewness, kurtosis, leverage, Cook distance, and deterministic subsample Shapiro diagnostics (maximum 5000; seed 303). Bounded/clipped observations and dependence of pass_status on exam_score must temper interpretation. Individual-record independence is a generator assumption, untestable from this snapshot. No clustered or repeated-measures inference is justified without metadata.",
    "References: R stats official documentation: https://stat.ethz.ch/R-manual/R-patched/library/stats/html/oneway.test.html ; https://stat.ethz.ch/R-manual/R-patched/library/stats/html/prop.test.html ; https://stat.ethz.ch/R-manual/R-patched/library/stats/html/TukeyHSD.html ; https://stat.ethz.ch/R-manual/R-patched/library/stats/html/p.adjust.html .",
    "No train/validation/test split, predictive tuning, calibration, threshold/policy selection, PCA, Bayesian fit, app, push or deployment belongs to Phase 3."
  )
}
