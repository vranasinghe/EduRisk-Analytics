# Statistical inference report

Written by R/inference_reporting.R from computed results.
Validation: 36 tests passed, 0 failed, 0 skipped. Statistical computation warnings captured: 0.

## Scope and interpretation
This is exploratory, retrospective inference on synthetic data. Effects, intervals and p-values characterize the supplied generator realization under statistical reference assumptions, not real student outcomes or causal intervention effects. The finite synthetic file is observed in full; sampling uncertainty is a hypothetical superpopulation/model demonstration, not uncertainty about its arithmetic totals.
All formal hypotheses were recorded before Phase 3 execution, after Phase 0/2 full-cohort exploration. None is prospectively preregistered; internal future splits cannot undo that exploratory exposure. Fail is the operational event in proportion analyses, and examination scores remain marks. No predictor approval, final split, predictive model selection, PCA, Bayesian fitting, policy tuning, Shiny, push or deployment was performed.

## Main points
Available-case attendance by income: M03 / first minus second: Welch two-sample t; statistic=31.1635; df=7584.95; effect=4.82599 (Mean difference (outcome units)); 95% marginal CI [4.52242, 5.12956]; p (unadjusted) = 9.94605e-201; p (Holm-adjusted within family) = 3.97842e-200; p (Holm-adjusted globally) = 4.07788e-199. CI method: Welch t 95% marginal. This estimates observed High-minus-Low attendance, not the older median-imputed estimand; the gap does not identify a causal socioeconomic intervention effect in real students.
Internet comparison: P02 / first minus second Fail: Uncorrected proportion chi-square; statistic=4.30374; df=1; effect=-0.0155712 (Failure risk difference (probability)); 95% marginal CI [-0.0308439, -0.000850453]; p (unadjusted) = 0.0380286; p (Holm-adjusted within family) = 0.0760571; p (Holm-adjusted globally) = 1. CI method: Newcombe hybrid Wilson 95% marginal. The raw p-value and marginal interval suggest a difference under that single comparison, but the within-family Holm value exceeds .05. Do not retain an unqualified multiplicity-adjusted significance claim or infer benefit from internet provision.
School and gender contrasts must be read with their intervals and the all-gender omnibus, not as evidence of no bias. Difficulty and wellbeing relationships are synthetic associations. A non-significant interaction does not establish independent mechanisms. Missing-attendance identification bounds below show that the full-cohort gap needs assumptions about unobserved attendance.

### Prominent F04 sparse-cell and heteroscedasticity warning
F04 limitation: the binned stress × anxiety factorial model has a minimum observed cell size of 5 and residual cell-variance ratio 2.06384 (about 2.06). Sparse-cell imbalance and unequal residual variation weaken classical F/interval approximations; HC3 also remains asymptotic and cannot cure a cell with very few observations. S02 keeps stress and anxiety continuous and centred: additive-model main-effect tests and a full bilinear interaction test have HC3 Wald sensitivity, while full-model coefficients have HC3 marginal intervals. S02 targets a different functional form on the same synthetic cohort; it and F04 are not independent replications, and agreement does not validate the bins, prove independence, or establish causal effects.

## Data used
The original non-imputed undergraduate artifact is matched to fresh validated source filtering. Meaningful None categories remain observed. Primary analysis retains every IQR-flagged value. Per-analysis available cases use precisely the listed variables. Equality at an IQR fence is retained by strict-outside flagging in the labelled sensitivity only.

## Complete hypothesis registry and primary statistical results
Machine registry: config/inference_hypotheses.csv and outputs/inference/hypothesis_registry.csv. Frozen protocol/hash/time: docs/PHASE3_ANALYSIS_PROTOCOL.md and outputs/inference/registry_freeze.csv. H1 is two-sided departure from H0 for every entry. Group orientation is explicit; units come from the data dictionary.
Primary results: outputs/inference/statistical_inference_results.csv (scenario=available_case, scope=primary). Stored numerical p-values are preserved; displayed numerical zeros use the conservative inequality p < 1e-15 (exact magnitude unavailable), accounting for underflow or cancellation. Nonzero p-values retain significant digits/scientific notation. Every p-value is labelled unadjusted or Holm-adjusted within family/globally. CIs are marginal 95% unless explicitly labelled simultaneous; multiplicity-adjusted p-values do not turn marginal intervals into simultaneous intervals. Unavailable intervals have blank numeric CSV endpoints, ci_status=unavailable and an explicit ci_reason; no zero-width interval is substituted.

### M01 — exam_score by school_type
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: Private|Public
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=36198; group-restriction exclusions=4050; missing-variable exclusions=0; outlier exclusions=0.
- M01 / first minus second: Welch two-sample t; statistic=1.53703; df=29930.5; effect=0.262446 (Mean difference (outcome units)); 95% marginal CI [-0.0722301, 0.597122]; p (unadjusted) = 0.124298; p (Holm-adjusted within family) = 0.248595; p (Holm-adjusted globally) = 1. CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### M02 — exam_score by gender
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: Female|Male
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=39449; group-restriction exclusions=799; missing-variable exclusions=0; outlier exclusions=0.
- M02 / first minus second: Welch two-sample t; statistic=0.133429; df=39441.4; effect=0.0213154 (Mean difference (outcome units)); 95% marginal CI [-0.2918, 0.334431]; p (unadjusted) = 0.893855; p (Holm-adjusted within family) = 0.893855; p (Holm-adjusted globally) = 1. CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### M03 — attendance_percentage by family_income
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: High|Low
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=10845; group-restriction exclusions=28243; missing-variable exclusions=1160; outlier exclusions=0.
- M03 / first minus second: Welch two-sample t; statistic=31.1635; df=7584.95; effect=4.82599 (Mean difference (outcome units)); 95% marginal CI [4.52242, 5.12956]; p (unadjusted) = 9.94605e-201; p (Holm-adjusted within family) = 3.97842e-200; p (Holm-adjusted globally) = 4.07788e-199. CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### M04 — practice_tests_completed by pass_status
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: Fail|Pass
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- M04 / first minus second: Welch two-sample t; statistic=-45.8749; df=17082; effect=-1.22792 (Mean difference (outcome units)); 95% marginal CI [-1.28039, -1.17546]; p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### M05 — assignment_completion_rate by pass_status
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: Fail|Pass
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- M05 / first minus second: Welch two-sample t; statistic=-29.2914; df=15262.4; effect=-4.08632 (Mean difference (outcome units)); 95% marginal CI [-4.35977, -3.81287]; p (unadjusted) = 1.53421e-183; p (Holm-adjusted within family) = 4.60263e-183; p (Holm-adjusted globally) = 6.13684e-182. CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### M06 — exam_score by education_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: High School|Undergraduate
H0: Population mean difference = 0 H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Mean(first named group) minus mean(second), in outcome units
Family: cohort_context Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- M06 / first minus second: Welch two-sample t; statistic=-0.533824; df=86338.2; effect=-0.0546081 (Mean difference (outcome units)); 95% marginal CI [-0.255108, 0.145892]; p (unadjusted) = 0.593465; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Welch t 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### P01 — pass_status by urban_rural
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Failure probabilities equal across listed groups H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Failure risk difference first minus second for two groups; Cramer V for three-group omnibus
Family: proportions Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- P01 / omnibus association: 3-sample test for equality of proportions without continuity correction; statistic=5.03872; df=2; effect=0.0111889 (Cramer V (uncorrected)); 95% marginal CI [0, 0.0201254]; p (unadjusted) = 0.0805111; p (Holm-adjusted within family) = 0.0805111; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### P02 — pass_status by internet_access
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: 1|0
H0: Failure probabilities equal across listed groups H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Failure risk difference first minus second for two groups; Cramer V for three-group omnibus
Family: proportions Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- P02 / first minus second Fail: Uncorrected proportion chi-square; statistic=4.30374; df=1; effect=-0.0155712 (Failure risk difference (probability)); 95% marginal CI [-0.0308439, -0.000850453]; p (unadjusted) = 0.0380286; p (Holm-adjusted within family) = 0.0760571; p (Holm-adjusted globally) = 1. CI method: Newcombe hybrid Wilson 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### P03 — pass_status by education_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: High School|Undergraduate
H0: Failure probabilities equal across listed groups H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Failure risk difference first minus second for two groups; Cramer V for three-group omnibus
Family: cohort_context Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- P03 / first minus second Fail: Uncorrected proportion chi-square; statistic=0.535598; df=1; effect=0.00197411 (Failure risk difference (probability)); 95% marginal CI [-0.00331864, 0.00724863]; p (unadjusted) = 0.464263; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Newcombe hybrid Wilson 95% marginal.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C01 — performance_level by study_environment
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: categorical Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C01 / omnibus association: Pearson's Chi-squared test; statistic=2.27534; df=4; effect=0.00531663 (Cramer V (uncorrected)); 95% marginal CI [0, 0.00951398]; p (unadjusted) = 0.685262; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C02 — pass_status by school_type
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: categorical Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C02 / omnibus association: Pearson's Chi-squared test; statistic=3.48345; df=2; effect=0.0093032 (Cramer V (uncorrected)); 95% marginal CI [0, 0.018106]; p (unadjusted) = 0.175218; p (Holm-adjusted within family) = 0.876091; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C03 — motivation_level by study_method
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: categorical Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C03 / omnibus association: Pearson's Chi-squared test; statistic=9.59494; df=8; effect=0.0109178 (Cramer V (uncorrected)); 95% marginal CI [0, 0.0143113]; p (unadjusted) = 0.294614; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C04 — pass_status by revision_frequency
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: categorical Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C04 / omnibus association: Pearson's Chi-squared test; statistic=2.39378; df=2; effect=0.00771206 (Cramer V (uncorrected)); 95% marginal CI [0, 0.0163578]; p (unadjusted) = 0.302132; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C05 — pass_status by sleep_quality
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: categorical Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=37513; group-restriction exclusions=0; missing-variable exclusions=2735; outlier exclusions=0.
- C05 / omnibus association: Pearson's Chi-squared test; statistic=1.62033; df=3; effect=0.00657219 (Cramer V (uncorrected)); 95% marginal CI [0, 0.0137763]; p (unadjusted) = 0.65479; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C06 — pass_status by education_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: cohort_context Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C06 / omnibus association: Pearson's Chi-squared test with Yates' continuity correction; statistic=0.524376; df=1; effect=0.0023143 (Cramer V (uncorrected)); 95% marginal CI [0, 0.00849529]; p (unadjusted) = 0.468981; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral chi-square 95% marginal, approximate; lower boundary may be zero.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### C07 — performance_level by education_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Joint distribution factorizes (independence) H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Cramer V for categorical association
Family: cohort_context Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- C07 / omnibus association: Pearson's Chi-squared test; statistic=0.0372466; df=2; effect=0.0006103 (Cramer V (uncorrected)); 95% CI unavailable (95% marginal CI unavailable: No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=0.018450934181523767 <= 0.025 and decreases for ncp>=0); p (unadjusted) = 0.981549; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: 95% marginal CI unavailable: No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=0.018450934181523767 <= 0.025 and decreases for ncp>=0.
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### L01 — exam_score by family_income
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Mean absolute deviations from group medians equal H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for median-centred absolute deviations; not proof of equal variance
Family: variance_diagnostics Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- L01 / a: Brown-Forsythe median-centred Levene equivalent; statistic=0.353434; df=(4, 40243); effect=3.51287e-05 (Partial eta squared); 95% marginal CI [0, 0.000115969]; p (unadjusted) = 0.841803; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### L02 — study_hours_per_day by school_type
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Mean absolute deviations from group medians equal H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for median-centred absolute deviations; not proof of equal variance
Family: variance_diagnostics Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- L02 / a: Brown-Forsythe median-centred Levene equivalent; statistic=0.909025; df=(2, 40245); effect=4.51725e-05 (Partial eta squared); 95% marginal CI [0, 0.00023206]; p (unadjusted) = 0.402925; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### L03 — exam_score by revision_frequency
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Mean absolute deviations from group medians equal H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for median-centred absolute deviations; not proof of equal variance
Family: variance_diagnostics Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- L03 / a: Brown-Forsythe median-centred Levene equivalent; statistic=0.992327; df=(2, 40245); effect=4.93118e-05 (Partial eta squared); 95% marginal CI [0, 0.00024269]; p (unadjusted) = 0.370722; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### L04 — exam_score by education_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Mean absolute deviations from group medians equal H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for median-centred absolute deviations; not proof of equal variance
Family: variance_diagnostics Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- L04 / a: Brown-Forsythe median-centred Levene equivalent; statistic=0.00225818; df=(1, 99998); effect=2.25823e-08 (Partial eta squared); 95% marginal CI [0, 8.32859e-06]; p (unadjusted) = 0.962099; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### A01 — exam_score by exam_difficulty
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: omnibus_means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- A01 / a: Nested-model partial F; statistic=2557.4; df=(2, 40245); effect=0.112761 (Partial eta squared); 95% marginal CI [0.107129, 0.118438]; p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### A02 — exam_score by parent_education
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: omnibus_means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=37661; group-restriction exclusions=0; missing-variable exclusions=2587; outlier exclusions=0.
- A02 / a: Nested-model partial F; statistic=0.358735; df=(4, 37656); effect=3.81051e-05 (Partial eta squared); 95% marginal CI [0, 0.000125908]; p (unadjusted) = 0.838098; p (Holm-adjusted within family) = 0.838098; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### A03 — attendance_percentage by class_participation
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: omnibus_means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=36337; group-restriction exclusions=0; missing-variable exclusions=3911; outlier exclusions=0.
- A03 / a: Nested-model partial F; statistic=1.02184; df=(2, 36334); effect=5.6244e-05 (Partial eta squared); 95% marginal CI [0, 0.000272891]; p (unadjusted) = 0.359942; p (Holm-adjusted within family) = 0.719883; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### A04 — exam_score by gender
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: omnibus_means Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- A04 / a: Nested-model partial F; statistic=1.65664; df=(2, 40245); effect=8.2321e-05 (Partial eta squared); 95% marginal CI [0, 0.000318776]; p (unadjusted) = 0.190792; p (Holm-adjusted within family) = 0.572375; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### F01 — exam_score by exam_difficulty × school_type
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: factorial Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- F01 / a: Nested-model partial F; statistic=2556.11; df=(2, 40243); effect=0.112715 (Partial eta squared); 95% marginal CI [0.107085, 0.118392]; p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F01 / b: Nested-model partial F; statistic=2.6532; df=(2, 40243); effect=0.000131841 (Partial eta squared); 95% marginal CI [0, 0.00041752]; p (unadjusted) = 0.0704382; p (Holm-adjusted within family) = 0.493067; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F01 / a:b: Nested-model partial F; statistic=1.04423; df=(4, 40239); effect=0.000103792 (Partial eta squared); 95% marginal CI [0, 0.00029183]; p (unadjusted) = 0.382604; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### F02 — exam_score by family_income × motivation_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: factorial Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- F02 / a: Nested-model partial F; statistic=157.493; df=(4, 40241); effect=0.0154137 (Partial eta squared); 95% marginal CI [0.0130523, 0.0178053]; p (unadjusted) = 5.70417e-134; p (Holm-adjusted within family) = 6.27459e-133; p (Holm-adjusted globally) = 2.22463e-132. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F02 / b: Nested-model partial F; statistic=0.510106; df=(2, 40241); effect=2.53519e-05 (Partial eta squared); 95% marginal CI [0, 0.000174349]; p (unadjusted) = 0.600436; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F02 / a:b: Nested-model partial F; statistic=0.690525; df=(8, 40233); effect=0.000137286 (Partial eta squared); 95% marginal CI [0, 0.00021817]; p (unadjusted) = 0.700353; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### F03 — exam_score by class_participation × time_management_score
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: factorial Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=36396; group-restriction exclusions=0; missing-variable exclusions=3852; outlier exclusions=0.
- F03 / a: Nested-model partial F; statistic=0.350283; df=(2, 36391); effect=1.92507e-05 (Partial eta squared); 95% marginal CI [0, 0.000160442]; p (unadjusted) = 0.704491; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F03 / b: Nested-model partial F; statistic=133.461; df=(2, 36391); effect=0.00728144 (Partial eta squared); 95% marginal CI [0.00562009, 0.00909128]; p (unadjusted) = 1.77843e-58; p (Holm-adjusted within family) = 1.60059e-57; p (Holm-adjusted globally) = 6.2245e-57. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F03 / a:b: Nested-model partial F; statistic=2.0416; df=(4, 36387); effect=0.000224382 (Partial eta squared); 95% marginal CI [0, 0.000529617]; p (unadjusted) = 0.0856931; p (Holm-adjusted within family) = 0.514158; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### F04 — exam_score by stress_level × exam_anxiety_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: factorial Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- F04 / a: Nested-model partial F; statistic=282.784; df=(2, 40243); effect=0.0138591 (Partial eta squared); 95% marginal CI [0.0116637, 0.0161824]; p (unadjusted) = 1.10478e-122; p (Holm-adjusted within family) = 1.10478e-121; p (Holm-adjusted globally) = 4.19818e-121. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F04 / b: Nested-model partial F; statistic=23.209; df=(2, 40243); effect=0.00115211 (Partial eta squared); 95% marginal CI [0.000563831, 0.00188101]; p (unadjusted) = 8.4386e-11; p (Holm-adjusted within family) = 6.75088e-10; p (Holm-adjusted globally) = 2.78474e-09. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F04 / a:b: Nested-model partial F; statistic=0.975741; df=(4, 40239); effect=9.69852e-05 (Partial eta squared); 95% marginal CI [0, 0.000277307]; p (unadjusted) = 0.41931; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
**F04 limitation: the binned stress × anxiety factorial model has a minimum observed cell size of 5 and residual cell-variance ratio 2.06384 (about 2.06). Sparse-cell imbalance and unequal residual variation weaken classical F/interval approximations; HC3 also remains asymptotic and cannot cure a cell with very few observations. S02 keeps stress and anxiety continuous and centred: additive-model main-effect tests and a full bilinear interaction test have HC3 Wald sensitivity, while full-model coefficients have HC3 marginal intervals. S02 targets a different functional form on the same synthetic cohort; it and F04 are not independent replications, and agreement does not validate the bins, prove independence, or establish causal effects.**
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### F05 — exam_score by education_level × exam_difficulty
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: full Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: cohort_context Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=100000; used n=100000; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- F05 / a: Nested-model partial F; statistic=0.0374753; df=(1, 99996); effect=3.74768e-07 (Partial eta squared); 95% marginal CI [0, 3.67512e-05]; p (unadjusted) = 0.846501; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F05 / b: Nested-model partial F; statistic=6265.61; df=(2, 99996); effect=0.111362 (Partial eta squared); 95% marginal CI [0.107799, 0.114943]; p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- F05 / a:b: Nested-model partial F; statistic=0.874167; df=(2, 99994); effect=1.74841e-05 (Partial eta squared); 95% marginal CI [0, 9.15769e-05]; p (unadjusted) = 0.417212; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### S01 — exam_score by class_participation × time_management_score
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: continuous_sensitivity Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=36396; group-restriction exclusions=0; missing-variable exclusions=3852; outlier exclusions=0.
- S01 / a: Nested-model partial F; statistic=0.363552; df=(2, 36392); effect=1.99794e-05 (Partial eta squared); 95% marginal CI [0, 0.000163405]; p (unadjusted) = 0.695205; p (Holm-adjusted within family) = 0.954859; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- S01 / b: Nested-model partial F; statistic=441.71; df=(1, 36392); effect=0.011992 (Partial eta squared); 95% marginal CI [0.00987446, 0.0143066]; p (unadjusted) = 1.74704e-97; p (Holm-adjusted within family) = 8.73522e-97; p (Holm-adjusted globally) = 6.28936e-96. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- S01 / a:b: Nested-model partial F; statistic=0.739354; df=(2, 36390); effect=4.06334e-05 (Partial eta squared); 95% marginal CI [0, 0.000231334]; p (unadjusted) = 0.477429; p (Holm-adjusted within family) = 0.954859; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

### S02 — exam_score by stress_level × exam_anxiety_level
Origin: Exploratory retrospective; fixed before Phase 3 execution, after full-cohort EDA
Cohort: undergraduate Group restriction/order: All observed groups; ordered labels in groups.csv
H0: Specified term coefficients jointly zero in stated model H1: Two-sided difference/association, or at least one nonzero coefficient; no causal interpretation
Estimand: Partial eta-squared for stated term; additive main effects and full-model interaction tested separately
Family: continuous_sensitivity Missing-data rule: Available cases for exactly the listed variables; no imputation; retain IQR flags
Denominator: source n=40248; used n=40248; group-restriction exclusions=0; missing-variable exclusions=0; outlier exclusions=0.
- S02 / a: Nested-model partial F; statistic=455.493; df=(1, 40245); effect=0.0111913 (Partial eta squared); 95% marginal CI [0.00924299, 0.0133187]; p (unadjusted) = 1.66222e-100; p (Holm-adjusted within family) = 9.97331e-100; p (Holm-adjusted globally) = 6.15021e-99. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- S02 / b: Nested-model partial F; statistic=58.6561; df=(1, 40245); effect=0.00145536 (Partial eta squared); 95% marginal CI [0.00080609, 0.00229395]; p (unadjusted) = 1.91973e-14; p (Holm-adjusted within family) = 7.67891e-14; p (Holm-adjusted globally) = 6.52707e-13. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
- S02 / a:b: Nested-model partial F; statistic=1.24101; df=(1, 40244); effect=3.08362e-05 (Partial eta squared); 95% marginal CI [0, 0.000234709]; p (unadjusted) = 0.265283; p (Holm-adjusted within family) = 0.795849; p (Holm-adjusted globally) = 1. CI method: Noncentral F 95%, approximate lambda/(lambda+df_error).
Interpretation: exploratory synthetic association/difference only. Assess magnitude and interval together with multiplicity; non-rejection does not establish equality, independence, equivalence or fairness.

## Assumptions and justified alternatives
Record independence is an unverified generator/reference-model assumption. Unique IDs do not prove independent sampling. Clipping, bounded scores, large n, categorical imbalance and missingness constrain interpretation. Group summaries, expected cells, standardized residuals, cell n, skewness/kurtosis, residual quantiles, maximum leverage/Cook distance and seeded subsample Shapiro results are in groups.csv, cells.csv and diagnostics.csv. Shapiro is a shape diagnostic, not an acceptance gate. No unrelated Levene test certifies a future regression model.
Welch tests avoid pooled-variance assumptions. Every one-way mean analysis has a Welch omnibus alternative. Factorial tests use additive-model main effects and full-model interactions; significant interactions limit additive summaries. All such tests have HC3 Wald alternatives. legacy.csv retains original order-dependent Type-I sums of squares, separately from the order-invariant primary nested tests. Levene equivalents use median-centred absolute deviations and do not require car.
Partial eta-squared intervals invert the classical noncentral F reference and transform lambda/(lambda+df_error); these are approximate fixed-design intervals. Cramer V intervals invert noncentral chi-square only when the required endpoints exist and the reported interval contains its uncorrected plug-in estimate. For C07 in three scenarios, CDF(stat; df=2, ncp=0) is about 0.0184509, below the upper-limit target .025; the CDF decreases with noncentrality, so no nonnegative upper-limit root exists. Phase 3.1 replaces the former [0,0] with an explicitly unavailable CI, not an arbitrary widened interval. This is a mathematical boundary problem, not insufficient display precision or evidence of equality. The frozen historical protocol/amendment remains archived; its earlier zero-substitution allowance is superseded by docs/PHASE3_FINAL_VERIFICATION.md. Brown-Forsythe effect/interval describe deviation-scale groups rather than a variance ratio. HC3 omnibus effect intervals remain unavailable; robust coefficient intervals are exported for continuous models, while classical partial eta-squared is retained only as a descriptive effect alongside robust tests. No robust coverage guarantee is implied for classical intervals.

### Observed diagnostics and alternative tests
- M01: variance_ratio=1.01132. Welch does not require equal variances; large n supports approximation, not independence
- M02: variance_ratio=1.00194. Welch does not require equal variances; large n supports approximation, not independence
- M03: variance_ratio=1.09996. Welch does not require equal variances; large n supports approximation, not independence
- M04: variance_ratio=1.39977. Welch does not require equal variances; large n supports approximation, not independence
- M05: variance_ratio=1.09345. Welch does not require equal variances; large n supports approximation, not independence
- M06: variance_ratio=1.00008. Welch does not require equal variances; large n supports approximation, not independence
- P01: minimum_expected=1804.17. Expected-cell adequacy: none below 1 and at most 20% below 5
- P01: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- P02: minimum_expected=759.815. Expected-cell adequacy: none below 1 and at most 20% below 5
- P02: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- P03: minimum_expected=9100.48. Expected-cell adequacy: none below 1 and at most 20% below 5
- P03: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C01: minimum_expected=766.406. Expected-cell adequacy: none below 1 and at most 20% below 5
- C01: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C02: minimum_expected=910.968. Expected-cell adequacy: none below 1 and at most 20% below 5
- C02: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C03: minimum_expected=1606.51. Expected-cell adequacy: none below 1 and at most 20% below 5
- C03: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C04: minimum_expected=1822.16. Expected-cell adequacy: none below 1 and at most 20% below 5
- C04: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C05: minimum_expected=1273.82. Expected-cell adequacy: none below 1 and at most 20% below 5
- C05: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C06: minimum_expected=9100.48. Expected-cell adequacy: none below 1 and at most 20% below 5
- C06: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- C07: minimum_expected=5183.14. Expected-cell adequacy: none below 1 and at most 20% below 5
- C07: fraction_expected_below_5=0. Monte Carlo used if inadequacy criterion holds; seed 303
- L01: residual_skewness=0.940344. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- L01: residual_excess_kurtosis=0.572173. Assess with residual quantiles; large-n tests detect tiny deviations
- L01: Shapiro p (unadjusted diagnostic) = 5.85584e-44. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- L01: min_cell_n=4008. Small/empty factorial cells constrain inference
- L01: residual_group_variance_ratio=1.05985. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- L02: residual_skewness=1.98557. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- L02: residual_excess_kurtosis=5.97299. Assess with residual quantiles; large-n tests detect tiny deviations
- L02: Shapiro p (unadjusted diagnostic) = 1.17401e-57. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- L02: min_cell_n=4050. Small/empty factorial cells constrain inference
- L02: residual_group_variance_ratio=1.11944. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- L03: residual_skewness=0.93646. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- L03: residual_excess_kurtosis=0.549753. Assess with residual quantiles; large-n tests detect tiny deviations
- L03: Shapiro p (unadjusted diagnostic) = 6.61165e-44. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- L03: min_cell_n=8101. Small/empty factorial cells constrain inference
- L03: residual_group_variance_ratio=1.00544. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- L04: residual_skewness=0.92952. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- L04: residual_excess_kurtosis=0.529028. Assess with residual quantiles; large-n tests detect tiny deviations
- L04: Shapiro p (unadjusted diagnostic) = 6.06588e-43. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- L04: min_cell_n=40248. Small/empty factorial cells constrain inference
- L04: residual_group_variance_ratio=1.00101. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- A01: residual_skewness=-0.0557926. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- A01: residual_excess_kurtosis=-0.0754328. Assess with residual quantiles; large-n tests detect tiny deviations
- A01: Shapiro p (unadjusted diagnostic) = 0.0023882. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- A01: min_cell_n=10003. Small/empty factorial cells constrain inference
- A01: residual_group_variance_ratio=1.02866. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- A02: residual_skewness=-0.0568231. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- A02: residual_excess_kurtosis=-0.0975979. Assess with residual quantiles; large-n tests detect tiny deviations
- A02: Shapiro p (unadjusted diagnostic) = 7.37738e-07. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- A02: min_cell_n=1925. Small/empty factorial cells constrain inference
- A02: residual_group_variance_ratio=1.04076. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- A03: residual_skewness=-0.162367. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- A03: residual_excess_kurtosis=-0.246444. Assess with residual quantiles; large-n tests detect tiny deviations
- A03: Shapiro p (unadjusted diagnostic) = 8.24821e-16. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- A03: min_cell_n=9119. Small/empty factorial cells constrain inference
- A03: residual_group_variance_ratio=1.02423. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- A04: residual_skewness=-0.0579042. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- A04: residual_excess_kurtosis=-0.0990681. Assess with residual quantiles; large-n tests detect tiny deviations
- A04: Shapiro p (unadjusted diagnostic) = 6.59905e-07. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- A04: min_cell_n=799. Small/empty factorial cells constrain inference
- A04: residual_group_variance_ratio=1.00443. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- F01: residual_skewness=-0.0557604. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- F01: residual_excess_kurtosis=-0.0746523. Assess with residual quantiles; large-n tests detect tiny deviations
- F01: Shapiro p (unadjusted diagnostic) = 0.00189916. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- F01: min_cell_n=975. Small/empty factorial cells constrain inference
- F01: residual_group_variance_ratio=1.07314. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- F02: residual_skewness=-0.0583546. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- F02: residual_excess_kurtosis=-0.0925791. Assess with residual quantiles; large-n tests detect tiny deviations
- F02: Shapiro p (unadjusted diagnostic) = 2.27976e-05. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- F02: min_cell_n=781. Small/empty factorial cells constrain inference
- F02: residual_group_variance_ratio=1.12068. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- F03: residual_skewness=-0.055096. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- F03: residual_excess_kurtosis=-0.0919178. Assess with residual quantiles; large-n tests detect tiny deviations
- F03: Shapiro p (unadjusted diagnostic) = 9.61909e-06. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- F03: min_cell_n=141. Small/empty factorial cells constrain inference
- F03: residual_group_variance_ratio=1.29338. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- F04: residual_skewness=-0.0529533. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- F04: residual_excess_kurtosis=-0.0975831. Assess with residual quantiles; large-n tests detect tiny deviations
- F04: Shapiro p (unadjusted diagnostic) = 1.98247e-05. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- F04: min_cell_n=5. Small/empty factorial cells constrain inference
- F04: residual_group_variance_ratio=2.06384. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- F05: residual_skewness=-0.0559725. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- F05: residual_excess_kurtosis=-0.0641224. Assess with residual quantiles; large-n tests detect tiny deviations
- F05: Shapiro p (unadjusted diagnostic) = 0.00620165. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- F05: min_cell_n=10003. Small/empty factorial cells constrain inference
- F05: residual_group_variance_ratio=1.0358. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- S01: residual_skewness=-0.0540975. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- S01: residual_excess_kurtosis=-0.0919956. Assess with residual quantiles; large-n tests detect tiny deviations
- S01: Shapiro p (unadjusted diagnostic) = 1.22552e-05. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- S01: min_cell_n=9052. Small/empty factorial cells constrain inference
- S01: residual_group_variance_ratio=1.02086. Descriptive heteroscedasticity magnitude for this model's own cells; use Welch/HC3 sensitivity, not unrelated Levene tests
- S01: max_abs_fitted_bin_residual_mean=0.409403. Fitted-decile residual means assess departures from mean specification; no normality or linearity guarantee
- S01: fitted_bin_residual_sd_ratio=1.03948. Fitted-decile spread ratio assesses nonconstant residual variation
- S02: residual_skewness=-0.0509702. Bounded/clipped synthetic values; shape diagnostics do not establish independence
- S02: residual_excess_kurtosis=-0.0996977. Assess with residual quantiles; large-n tests detect tiny deviations
- S02: Shapiro p (unadjusted diagnostic) = 5.71783e-05. Deterministic maximum 5000 residual subsample; not proof of normality; n= 5000
- S02: min_cell_n=40248. Small/empty factorial cells constrain inference
- S02: max_abs_fitted_bin_residual_mean=0.149476. Fitted-decile residual means assess departures from mean specification; no normality or linearity guarantee
- S02: fitted_bin_residual_sd_ratio=1.06402. Fitted-decile spread ratio assesses nonconstant residual variation
Assessment: 15 of 15 seeded residual Shapiro diagnostics are below .05 (unadjusted diagnostic flags, not confirmatory findings). Normal reference assumptions are approximate; large n and clipping make p-values sensitive. Among models with multiple nonempty cells, residual variance ratios range from 1.00101 to 2.06384. These ratios motivate reading Welch/HC3 alternatives rather than certifying homoscedasticity. Continuous-model fitted-decile residual means/spreads assess departures from linear/bilinear mean and constant-variance specifications; a small diagnostic is not proof of correct functional form. Fitted-decile checks are restricted to continuous models because categorical fitted means may differ only by floating-point noise.
- A01 / a: Welch one-way sensitivity; statistic=2563.65; df=(2, 21363.3); effect=unavailable (Omnibus mean equality test); 95% CI unavailable (Welch omnibus has no scalar effect CI; see pairwise mean differences); p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Welch omnibus has no scalar effect CI; see pairwise mean differences.
- A02 / a: Welch one-way sensitivity; statistic=0.35811; df=(4, 10399.8); effect=unavailable (Omnibus mean equality test); 95% CI unavailable (Welch omnibus has no scalar effect CI; see pairwise mean differences); p (unadjusted) = 0.838531; p (Holm-adjusted within family) = 0.838531; p (Holm-adjusted globally) = 1. CI method: Welch omnibus has no scalar effect CI; see pairwise mean differences.
- A03 / a: Welch one-way sensitivity; statistic=1.02855; df=(2, 19463.8); effect=unavailable (Omnibus mean equality test); 95% CI unavailable (Welch omnibus has no scalar effect CI; see pairwise mean differences); p (unadjusted) = 0.357544; p (Holm-adjusted within family) = 0.715088; p (Holm-adjusted globally) = 1. CI method: Welch omnibus has no scalar effect CI; see pairwise mean differences.
- A04 / a: Welch one-way sensitivity; statistic=1.66155; df=(2, 2167.88); effect=unavailable (Omnibus mean equality test); 95% CI unavailable (Welch omnibus has no scalar effect CI; see pairwise mean differences); p (unadjusted) = 0.190086; p (Holm-adjusted within family) = 0.570257; p (Holm-adjusted globally) = 1. CI method: Welch omnibus has no scalar effect CI; see pairwise mean differences.
- F01 / a: HC3 robust Wald F sensitivity; statistic=2562.21; df=(2, 40243); effect=0.112715 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F01 / b: HC3 robust Wald F sensitivity; statistic=2.65325; df=(2, 40243); effect=0.000131841 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.0704344; p (Holm-adjusted within family) = 0.486914; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F01 / a:b: HC3 robust Wald F sensitivity; statistic=1.06215; df=(4, 40239); effect=0.000103792 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.373422; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F02 / a: HC3 robust Wald F sensitivity; statistic=157.312; df=(4, 40241); effect=0.0154137 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 8.13581e-134; p (Holm-adjusted within family) = 8.94939e-133; p (Holm-adjusted globally) = 1.78988e-132. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F02 / b: HC3 robust Wald F sensitivity; statistic=0.510943; df=(2, 40241); effect=2.53519e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.599933; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F02 / a:b: HC3 robust Wald F sensitivity; statistic=0.694817; df=(8, 40233); effect=0.000137286 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.696543; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F03 / a: HC3 robust Wald F sensitivity; statistic=0.350084; df=(2, 36391); effect=1.92507e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.704632; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F03 / b: HC3 robust Wald F sensitivity; statistic=133.145; df=(2, 36391); effect=0.00728144 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 2.43544e-58; p (Holm-adjusted within family) = 2.19189e-57; p (Holm-adjusted globally) = 4.38379e-57. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F03 / a:b: HC3 robust Wald F sensitivity; statistic=2.17069; df=(4, 36387); effect=0.000224382 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.0695591; p (Holm-adjusted within family) = 0.486914; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F04 / a: HC3 robust Wald F sensitivity; statistic=297.732; df=(2, 40243); effect=0.0138591 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 4.40654e-129; p (Holm-adjusted within family) = 4.40654e-128; p (Holm-adjusted globally) = 9.25374e-128. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F04 / b: HC3 robust Wald F sensitivity; statistic=24.4292; df=(2, 40243); effect=0.00115211 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 2.49436e-11; p (Holm-adjusted within family) = 1.99549e-10; p (Holm-adjusted globally) = 3.99098e-10. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F04 / a:b: HC3 robust Wald F sensitivity; statistic=1.08582; df=(4, 40239); effect=9.69852e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.361554; p (Holm-adjusted within family) = 1; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F05 / a: HC3 robust Wald F sensitivity; statistic=0.0374922; df=(1, 99996); effect=3.74768e-07 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.846467; p (Holm-adjusted within family) = 0.846467; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F05 / b: HC3 robust Wald F sensitivity; statistic=6271.55; df=(2, 99996); effect=0.111362 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); p (Holm-adjusted globally) < 1e-15 (numerical zero; exact magnitude unavailable). CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- F05 / a:b: HC3 robust Wald F sensitivity; statistic=0.867912; df=(2, 99994); effect=1.74841e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.41983; p (Holm-adjusted within family) = 0.83966; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S01 / a: HC3 robust Wald F sensitivity; statistic=0.363072; df=(2, 36392); effect=1.99794e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.695539; p (Holm-adjusted within family) = 0.960778; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S01 / b: HC3 robust Wald F sensitivity; statistic=438.73; df=(1, 36392); effect=0.011992 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 7.64172e-97; p (Holm-adjusted within family) = 3.82086e-96; p (Holm-adjusted globally) = 1.45193e-95. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S01 / a:b: HC3 robust Wald F sensitivity; statistic=0.733174; df=(2, 36390); effect=4.06334e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.480389; p (Holm-adjusted within family) = 0.960778; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S02 / a: HC3 robust Wald F sensitivity; statistic=475.829; df=(1, 40245); effect=0.0111913 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 7.01267e-105; p (Holm-adjusted within family) = 4.2076e-104; p (Holm-adjusted globally) = 1.40253e-103. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S02 / b: HC3 robust Wald F sensitivity; statistic=60.439; df=(1, 40245); effect=0.00145536 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 7.76914e-15; p (Holm-adjusted within family) = 3.10766e-14; p (Holm-adjusted globally) = 1.32075e-13. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.
- S02 / a:b: HC3 robust Wald F sensitivity; statistic=1.3498; df=(1, 40244); effect=3.08362e-05 (Partial eta squared (classical descriptive)); 95% CI unavailable (Robust omnibus effect CI unavailable; see HC3 coefficient intervals); p (unadjusted) = 0.245319; p (Holm-adjusted within family) = 0.735958; p (Holm-adjusted globally) = 1. CI method: Robust omnibus effect CI unavailable; see HC3 coefficient intervals.

## Continuous variables, categorization and contrasts
Legacy F03/F04 use exactly cut(x,3) observed-range bins, preserved to reconcile the academic task. bins.csv records every expanded endpoint/internal boundary, and groups.csv records actual cells. These bins have no validated clinical or educational meaning and are not primary measurement recommendations. Continuous S01/S02 retain the original scales, centred before interactions; coefficients.csv reports HC3 standard errors and 95% intervals. Linear and bilinear form assumptions remain; conclusions are not nonlinear dose-response or causal claims. Bin sensitivity and continuous tests target different estimands and their p-values must not be treated as independent replications.
All Tukey-Kramer difficulty contrasts and pairwise Welch alternatives are in posthoc.csv. Tukey intervals are simultaneous under the common-variance model; Welch intervals use Bonferroni >=95% simultaneous coverage and Holm p-values within the three contrasts.
- Tukey-Kramer difficulty: Hard-Easy; difference=-15.1006 marks; 95% simultaneous CI [-15.5955, -14.6056]; p (Tukey-adjusted) < 1e-15 (numerical zero; exact magnitude unavailable); 95% familywise under homoscedastic model.
- Tukey-Kramer difficulty: Medium-Easy; difference=-7.3264 marks; 95% simultaneous CI [-7.75421, -6.89858]; p (Tukey-adjusted) < 1e-15 (numerical zero; exact magnitude unavailable); 95% familywise under homoscedastic model.
- Tukey-Kramer difficulty: Medium-Hard; difference=7.77416 marks; 95% simultaneous CI [7.34605, 8.20227]; p (Tukey-adjusted) < 1e-15 (numerical zero; exact magnitude unavailable); 95% familywise under homoscedastic model.
- Pairwise Welch difficulty: Hard-Easy; difference=-15.1006 marks; 95% simultaneous CI [-15.6055, -14.5956]; p (Holm-adjusted within 3 contrasts) < 1e-15 (numerical zero; exact magnitude unavailable); Bonferroni simultaneous >=95% within 3 difficulty contrasts.
- Pairwise Welch difficulty: Medium-Easy; difference=-7.3264 marks; 95% simultaneous CI [-7.76115, -6.89164]; p (Holm-adjusted within 3 contrasts) < 1e-15 (numerical zero; exact magnitude unavailable); Bonferroni simultaneous >=95% within 3 difficulty contrasts.
- Pairwise Welch difficulty: Medium-Hard; difference=7.77416 marks; 95% simultaneous CI [7.33498, 8.21334]; p (Holm-adjusted within 3 contrasts) < 1e-15 (numerical zero; exact magnitude unavailable); Bonferroni simultaneous >=95% within 3 difficulty contrasts.

## Missing-data and outlier sensitivity
Each registry entry was rerun under four fixed scenarios: primary exact-variable available cases; complete cases for all six incomplete fields; cohort-specific median/explicit missing-category single imputation; and exclusion strictly beyond relevant continuous-variable type-7 1.5-IQR fences. Binary codes remain categories and are not excluded by continuous fences. accounting.csv records disjoint exclusions and denominators. These scenarios are exploratory robustness demonstrations, not identification of MCAR/MAR/MNAR or valid multiple imputation. Single imputation artificially treats replacements as known and understates uncertainty. Available-case inference may be biased by unobserved missingness mechanisms. IQR exclusion changes the target population and is never the primary analysis. See docs/PHASE3_PROTOCOL_AMENDMENTS.md for the validation-triggered binary-code correction and added descriptive diagnostics, identified as post-protocol implementation clarifications.
All scenario statistics/effects/intervals/p-values/adjustments are in statistical_inference_results.csv. The comparison below reports each primary term across scenarios without choosing a preferred scenario by significance.
- M01 / first minus second: available_case effect 0.262446; 95% marginal CI [-0.0722301, 0.597122]; p (Holm-adjusted within family) = 0.248595; six_field_complete effect 0.413913; 95% marginal CI [-0.0198593, 0.847685]; p (Holm-adjusted within family) = 0.122901; retrospective_single_imputation effect 0.262446; 95% marginal CI [-0.0722301, 0.597122]; p (Holm-adjusted within family) = 0.248595; iqr_exclusion_sensitivity effect 0.301616; 95% marginal CI [-0.0278696, 0.631101]; p (Holm-adjusted within family) = 0.145566
- M02 / first minus second: available_case effect 0.0213154; 95% marginal CI [-0.2918, 0.334431]; p (Holm-adjusted within family) = 0.893855; six_field_complete effect -0.213345; 95% marginal CI [-0.61765, 0.19096]; p (Holm-adjusted within family) = 0.30101; retrospective_single_imputation effect 0.0213154; 95% marginal CI [-0.2918, 0.334431]; p (Holm-adjusted within family) = 0.893855; iqr_exclusion_sensitivity effect 0.0545963; 95% marginal CI [-0.253769, 0.362962]; p (Holm-adjusted within family) = 0.728576
- M03 / first minus second: available_case effect 4.82599; 95% marginal CI [4.52242, 5.12956]; p (Holm-adjusted within family) = 3.97842e-200; six_field_complete effect 4.9218; 95% marginal CI [4.55288, 5.29073]; p (Holm-adjusted within family) = 5.5312e-141; retrospective_single_imputation effect 4.36281; 95% marginal CI [4.08689, 4.63874]; p (Holm-adjusted within family) = 3.88601e-199; iqr_exclusion_sensitivity effect 4.66394; 95% marginal CI [4.36328, 4.9646]; p (Holm-adjusted within family) = 6.47111e-191
- M04 / first minus second: available_case effect -1.22792; 95% marginal CI [-1.28039, -1.17546]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); six_field_complete effect -1.24732; 95% marginal CI [-1.31464, -1.18001]; p (Holm-adjusted within family) = 2.83642e-271; retrospective_single_imputation effect -1.22792; 95% marginal CI [-1.28039, -1.17546]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); iqr_exclusion_sensitivity effect -1.08339; 95% marginal CI [-1.13432, -1.03246]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable)
- M05 / first minus second: available_case effect -4.08632; 95% marginal CI [-4.35977, -3.81287]; p (Holm-adjusted within family) = 4.60263e-183; six_field_complete effect -4.08553; 95% marginal CI [-4.43908, -3.73197]; p (Holm-adjusted within family) = 4.41392e-110; retrospective_single_imputation effect -4.08632; 95% marginal CI [-4.35977, -3.81287]; p (Holm-adjusted within family) = 4.60263e-183; iqr_exclusion_sensitivity effect -3.98908; 95% marginal CI [-4.25779, -3.72037]; p (Holm-adjusted within family) = 9.35307e-181
- M06 / first minus second: available_case effect -0.0546081; 95% marginal CI [-0.255108, 0.145892]; p (Holm-adjusted within family) = 1; six_field_complete effect -0.0329476; 95% marginal CI [-0.292324, 0.226429]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect -0.0546081; 95% marginal CI [-0.255108, 0.145892]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect -0.0715021; 95% marginal CI [-0.26915, 0.126146]; p (Holm-adjusted within family) = 1
- P01 / omnibus association: available_case effect 0.0111889; 95% marginal CI [0, 0.0201254]; p (Holm-adjusted within family) = 0.0805111; six_field_complete effect 0.0142299; 95% marginal CI [0, 0.0257464]; p (Holm-adjusted within family) = 0.172882; retrospective_single_imputation effect 0.0111889; 95% marginal CI [0, 0.0201254]; p (Holm-adjusted within family) = 0.0805111; iqr_exclusion_sensitivity effect 0.0111889; 95% marginal CI [0, 0.0201254]; p (Holm-adjusted within family) = 0.0805111
- P02 / first minus second Fail: available_case effect -0.0155712; 95% marginal CI [-0.0308439, -0.000850453]; p (Holm-adjusted within family) = 0.0760571; six_field_complete effect -0.0155398; 95% marginal CI [-0.0353077, 0.00331167]; p (Holm-adjusted within family) = 0.172882; retrospective_single_imputation effect -0.0155712; 95% marginal CI [-0.0308439, -0.000850453]; p (Holm-adjusted within family) = 0.0760571; iqr_exclusion_sensitivity effect -0.0155712; 95% marginal CI [-0.0308439, -0.000850453]; p (Holm-adjusted within family) = 0.0760571
- P03 / first minus second Fail: available_case effect 0.00197411; 95% marginal CI [-0.00331864, 0.00724863]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.00328658; 95% marginal CI [-0.0035578, 0.010101]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.00197411; 95% marginal CI [-0.00331864, 0.00724863]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.00197411; 95% marginal CI [-0.00331864, 0.00724863]; p (Holm-adjusted within family) = 1
- C01 / omnibus association: available_case effect 0.00531663; 95% marginal CI [0, 0.00951398]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.00659912; 95% marginal CI [0, 0.0118759]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.00531663; 95% marginal CI [0, 0.00951398]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.00531663; 95% marginal CI [0, 0.00951398]; p (Holm-adjusted within family) = 1
- C02 / omnibus association: available_case effect 0.0093032; 95% marginal CI [0, 0.018106]; p (Holm-adjusted within family) = 0.876091; six_field_complete effect 0.0102274; 95% marginal CI [0, 0.0214132]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.0093032; 95% marginal CI [0, 0.018106]; p (Holm-adjusted within family) = 0.876091; iqr_exclusion_sensitivity effect 0.0093032; 95% marginal CI [0, 0.018106]; p (Holm-adjusted within family) = 0.876091
- C03 / omnibus association: available_case effect 0.0109178; 95% marginal CI [0, 0.0143113]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.0107214; 95% marginal CI [0, 0.0135297]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.0109178; 95% marginal CI [0, 0.0143113]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.0109178; 95% marginal CI [0, 0.0143113]; p (Holm-adjusted within family) = 1
- C04 / omnibus association: available_case effect 0.00771206; 95% marginal CI [0, 0.0163578]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.0152635; 95% marginal CI [0, 0.0268401]; p (Holm-adjusted within family) = 0.298962; retrospective_single_imputation effect 0.00771206; 95% marginal CI [0, 0.0163578]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.00771206; 95% marginal CI [0, 0.0163578]; p (Holm-adjusted within family) = 1
- C05 / omnibus association: available_case effect 0.00657219; 95% marginal CI [0, 0.0137763]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.0113103; 95% marginal CI [0, 0.0211937]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.00808834; 95% marginal CI [0, 0.0142896]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.00657219; 95% marginal CI [0, 0.0137763]; p (Holm-adjusted within family) = 1
- C06 / omnibus association: available_case effect 0.0023143; 95% marginal CI [0, 0.00849529]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.00385328; 95% marginal CI [0, 0.0118641]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.0023143; 95% marginal CI [0, 0.00849529]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.0023143; 95% marginal CI [0, 0.00849529]; p (Holm-adjusted within family) = 1
- C07 / omnibus association: available_case effect 0.0006103; 95% CI unavailable (95% marginal CI unavailable: No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=0.018450934181523767 <= 0.025 and decreases for ncp>=0); p (Holm-adjusted within family) = 1; six_field_complete effect 0.00203799; 95% marginal CI [0, 0.00740516]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.0006103; 95% CI unavailable (95% marginal CI unavailable: No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=0.018450934181523767 <= 0.025 and decreases for ncp>=0); p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.0006103; 95% CI unavailable (95% marginal CI unavailable: No positive noncentral chi-square upper-endpoint root: CDF(stat; df, ncp=0)=0.018450934181523767 <= 0.025 and decreases for ncp>=0); p (Holm-adjusted within family) = 1
- L01 / a: available_case effect 3.51287e-05; 95% marginal CI [0, 0.000115969]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.000100644; 95% marginal CI [0, 0.000318649]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 3.51287e-05; 95% marginal CI [0, 0.000115969]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 8.22903e-05; 95% marginal CI [0, 0.000244861]; p (Holm-adjusted within family) = 1
- L02 / a: available_case effect 4.51725e-05; 95% marginal CI [0, 0.00023206]; p (Holm-adjusted within family) = 1; six_field_complete effect 2.85855e-05; 95% marginal CI [0, 0.000239855]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 4.51725e-05; 95% marginal CI [0, 0.00023206]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 2.57122e-05; 95% marginal CI [0, 0.000177781]; p (Holm-adjusted within family) = 1
- L03 / a: available_case effect 4.93118e-05; 95% marginal CI [0, 0.00024269]; p (Holm-adjusted within family) = 1; six_field_complete effect 8.57079e-05; 95% marginal CI [0, 0.000412996]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 4.93118e-05; 95% marginal CI [0, 0.00024269]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 4.92636e-05; 95% marginal CI [0, 0.000243042]; p (Holm-adjusted within family) = 1
- L04 / a: available_case effect 2.25823e-08; 95% marginal CI [0, 8.32859e-06]; p (Holm-adjusted within family) = 1; six_field_complete effect 3.21352e-06; 95% marginal CI [0, 9.27879e-05]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 2.25823e-08; 95% marginal CI [0, 8.32859e-06]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 6.26853e-07; 95% marginal CI [0, 4.2341e-05]; p (Holm-adjusted within family) = 1
- A01 / a: available_case effect 0.112761; 95% marginal CI [0.107129, 0.118438]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); six_field_complete effect 0.111298; 95% marginal CI [0.104076, 0.118599]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); retrospective_single_imputation effect 0.112761; 95% marginal CI [0.107129, 0.118438]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); iqr_exclusion_sensitivity effect 0.110236; 95% marginal CI [0.104639, 0.115882]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable)
- A02 / a: available_case effect 3.81051e-05; 95% marginal CI [0, 0.000125908]; p (Holm-adjusted within family) = 0.838098; six_field_complete effect 8.42713e-05; 95% marginal CI [0, 0.00027405]; p (Holm-adjusted within family) = 0.728844; retrospective_single_imputation effect 9.71822e-05; 95% marginal CI [0, 0.000240922]; p (Holm-adjusted within family) = 0.723263; iqr_exclusion_sensitivity effect 4.47975e-05; 95% marginal CI [0, 0.000148109]; p (Holm-adjusted within family) = 0.872255
- A03 / a: available_case effect 5.6244e-05; 95% marginal CI [0, 0.000272891]; p (Holm-adjusted within family) = 0.719883; six_field_complete effect 0.000117112; 95% marginal CI [0, 0.000486938]; p (Holm-adjusted within family) = 0.48541; retrospective_single_imputation effect 5.05456e-05; 95% marginal CI [0, 0.000245795]; p (Holm-adjusted within family) = 0.723263; iqr_exclusion_sensitivity effect 4.58517e-05; 95% marginal CI [0, 0.000246403]; p (Holm-adjusted within family) = 0.872255
- A04 / a: available_case effect 8.2321e-05; 95% marginal CI [0, 0.000318776]; p (Holm-adjusted within family) = 0.572375; six_field_complete effect 0.000220546; 95% marginal CI [0, 0.000696858]; p (Holm-adjusted within family) = 0.208468; retrospective_single_imputation effect 8.2321e-05; 95% marginal CI [0, 0.000318776]; p (Holm-adjusted within family) = 0.572375; iqr_exclusion_sensitivity effect 0.00012373; 95% marginal CI [0, 0.000402793]; p (Holm-adjusted within family) = 0.251244
- F01 / a: available_case effect 0.112715; 95% marginal CI [0.107085, 0.118392]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); six_field_complete effect 0.11121; 95% marginal CI [0.103989, 0.118509]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); retrospective_single_imputation effect 0.112715; 95% marginal CI [0.107085, 0.118392]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); iqr_exclusion_sensitivity effect 0.110201; 95% marginal CI [0.104604, 0.115846]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable)
- F01 / b: available_case effect 0.000131841; 95% marginal CI [0, 0.00041752]; p (Holm-adjusted within family) = 0.493067; six_field_complete effect 0.000168945; 95% marginal CI [0, 0.000596695]; p (Holm-adjusted within family) = 0.907956; retrospective_single_imputation effect 0.000131841; 95% marginal CI [0, 0.00041752]; p (Holm-adjusted within family) = 0.493067; iqr_exclusion_sensitivity effect 0.000146568; 95% marginal CI [0, 0.000445569]; p (Holm-adjusted within family) = 0.368902
- F01 / a:b: available_case effect 0.000103792; 95% marginal CI [0, 0.00029183]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.000154421; 95% marginal CI [0, 0.00044628]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.000103792; 95% marginal CI [0, 0.00029183]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 9.80184e-05; 95% marginal CI [0, 0.000279809]; p (Holm-adjusted within family) = 1
- F02 / a: available_case effect 0.0154137; 95% marginal CI [0.0130523, 0.0178053]; p (Holm-adjusted within family) = 6.27459e-133; six_field_complete effect 0.015328; 95% marginal CI [0.0122979, 0.0184087]; p (Holm-adjusted within family) = 1.67411e-78; retrospective_single_imputation effect 0.0154137; 95% marginal CI [0.0130523, 0.0178053]; p (Holm-adjusted within family) = 6.27459e-133; iqr_exclusion_sensitivity effect 0.0151272; 95% marginal CI [0.0127827, 0.0175023]; p (Holm-adjusted within family) = 7.28704e-130
- F02 / b: available_case effect 2.53519e-05; 95% marginal CI [0, 0.000174349]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.000129692; 95% marginal CI [0, 0.000514742]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 2.53519e-05; 95% marginal CI [0, 0.000174349]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 1.57902e-05; 95% marginal CI [0, 0.000138512]; p (Holm-adjusted within family) = 1
- F02 / a:b: available_case effect 0.000137286; 95% marginal CI [0, 0.00021817]; p (Holm-adjusted within family) = 1; six_field_complete effect 0.000225962; 95% marginal CI [0, 0.000357737]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.000137286; 95% marginal CI [0, 0.00021817]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.000121433; 95% marginal CI [0, 0.00018348]; p (Holm-adjusted within family) = 1
- F03 / a: available_case effect 1.92507e-05; 95% marginal CI [0, 0.000160442]; p (Holm-adjusted within family) = 1; six_field_complete effect 2.52959e-05; 95% marginal CI [0, 0.000225704]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 3.60466e-05; 95% marginal CI [0, 0.00020721]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 3.37337e-05; 95% marginal CI [0, 0.000211832]; p (Holm-adjusted within family) = 1
- F03 / b: available_case effect 0.00728144; 95% marginal CI [0.00562009, 0.00909128]; p (Holm-adjusted within family) = 1.60059e-57; six_field_complete effect 0.00599417; 95% marginal CI [0.00417358, 0.00804043]; p (Holm-adjusted within family) = 2.45668e-31; retrospective_single_imputation effect 0.00637557; 95% marginal CI [0.00489703, 0.00798924]; p (Holm-adjusted within family) = 1.15339e-55; iqr_exclusion_sensitivity effect 0.00855236; 95% marginal CI [0.00674124, 0.0105117]; p (Holm-adjusted within family) = 4.27004e-67
- F03 / a:b: available_case effect 0.000224382; 95% marginal CI [0, 0.000529617]; p (Holm-adjusted within family) = 0.514158; six_field_complete effect 0.000200019; 95% marginal CI [0, 0.000541771]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 0.000214084; 95% marginal CI [0, 0.000498254]; p (Holm-adjusted within family) = 0.493067; iqr_exclusion_sensitivity effect 6.0004e-05; 95% marginal CI [0, 0.000193538]; p (Holm-adjusted within family) = 1
- F04 / a: available_case effect 0.0138591; 95% marginal CI [0.0116637, 0.0161824]; p (Holm-adjusted within family) = 1.10478e-121; six_field_complete effect 0.0141064; 95% marginal CI [0.0112739, 0.0171514]; p (Holm-adjusted within family) = 2.59864e-74; retrospective_single_imputation effect 0.0138591; 95% marginal CI [0.0116637, 0.0161824]; p (Holm-adjusted within family) = 1.10478e-121; iqr_exclusion_sensitivity effect 0.00488562; 95% marginal CI [0.00352421, 0.00640088]; p (Holm-adjusted within family) = 8.98068e-38
- F04 / b: available_case effect 0.00115211; 95% marginal CI [0.000563831, 0.00188101]; p (Holm-adjusted within family) = 6.75088e-10; six_field_complete effect 0.000681885; 95% marginal CI [0.000152917, 0.00144739]; p (Holm-adjusted within family) = 0.00209892; retrospective_single_imputation effect 0.00115211; 95% marginal CI [0.000563831, 0.00188101]; p (Holm-adjusted within family) = 6.75088e-10; iqr_exclusion_sensitivity effect 0.00119828; 95% marginal CI [0.00056505, 0.00198987]; p (Holm-adjusted within family) = 3.98082e-09
- F04 / a:b: available_case effect 9.69852e-05; 95% marginal CI [0, 0.000277307]; p (Holm-adjusted within family) = 1; six_field_complete effect 2.68975e-05; 95% marginal CI [0, 4.9415e-05]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 9.69852e-05; 95% marginal CI [0, 0.000277307]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 0.000261943; 95% marginal CI [0, 0.00059655]; p (Holm-adjusted within family) = 0.368902
- F05 / a: available_case effect 3.74768e-07; 95% marginal CI [0, 3.67512e-05]; p (Holm-adjusted within family) = 1; six_field_complete effect 2.01952e-06; 95% marginal CI [0, 8.30321e-05]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 3.74768e-07; 95% marginal CI [0, 3.67512e-05]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 1.26447e-06; 95% marginal CI [0, 5.03458e-05]; p (Holm-adjusted within family) = 1
- F05 / b: available_case effect 0.111362; 95% marginal CI [0.107799, 0.114943]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); six_field_complete effect 0.110628; 95% marginal CI [0.106035, 0.115252]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); retrospective_single_imputation effect 0.111362; 95% marginal CI [0.107799, 0.114943]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable); iqr_exclusion_sensitivity effect 0.109272; 95% marginal CI [0.105727, 0.112837]; p (Holm-adjusted within family) < 1e-15 (numerical zero; exact magnitude unavailable)
- F05 / a:b: available_case effect 1.74841e-05; 95% marginal CI [0, 9.15769e-05]; p (Holm-adjusted within family) = 1; six_field_complete effect 2.60387e-05; 95% marginal CI [0, 0.00014447]; p (Holm-adjusted within family) = 1; retrospective_single_imputation effect 1.74841e-05; 95% marginal CI [0, 9.15769e-05]; p (Holm-adjusted within family) = 1; iqr_exclusion_sensitivity effect 1.27664e-05; 95% marginal CI [0, 7.84477e-05]; p (Holm-adjusted within family) = 1
- S01 / a: available_case effect 1.99794e-05; 95% marginal CI [0, 0.000163405]; p (Holm-adjusted within family) = 0.954859; six_field_complete effect 2.71498e-05; 95% marginal CI [0, 0.000233812]; p (Holm-adjusted within family) = 0.923295; retrospective_single_imputation effect 3.74712e-05; 95% marginal CI [0, 0.00021124]; p (Holm-adjusted within family) = 0.940953; iqr_exclusion_sensitivity effect 3.12551e-05; 95% marginal CI [0, 0.000204066]; p (Holm-adjusted within family) = 1
- S01 / b: available_case effect 0.011992; 95% marginal CI [0.00987446, 0.0143066]; p (Holm-adjusted within family) = 8.73522e-97; six_field_complete effect 0.0108239; 95% marginal CI [0.00838672, 0.0135598]; p (Holm-adjusted within family) = 1.79012e-58; retrospective_single_imputation effect 0.0108326; 95% marginal CI [0.00891644, 0.0129282]; p (Holm-adjusted within family) = 1.25602e-96; iqr_exclusion_sensitivity effect 0.0110095; 95% marginal CI [0.00897546, 0.0132433]; p (Holm-adjusted within family) = 3.49764e-88
- S01 / a:b: available_case effect 4.06334e-05; 95% marginal CI [0, 0.000231334]; p (Holm-adjusted within family) = 0.954859; six_field_complete effect 0.000126421; 95% marginal CI [0, 0.000507595]; p (Holm-adjusted within family) = 0.650731; retrospective_single_imputation effect 3.6836e-05; 95% marginal CI [0, 0.000209455]; p (Holm-adjusted within family) = 0.940953; iqr_exclusion_sensitivity effect 4.62264e-05; 95% marginal CI [0, 0.000247669]; p (Holm-adjusted within family) = 1
- S02 / a: available_case effect 0.0111913; 95% marginal CI [0.00924299, 0.0133187]; p (Holm-adjusted within family) = 9.97331e-100; six_field_complete effect 0.0112312; 95% marginal CI [0.00874683, 0.0140135]; p (Holm-adjusted within family) = 1.4438e-60; retrospective_single_imputation effect 0.0111913; 95% marginal CI [0.00924299, 0.0133187]; p (Holm-adjusted within family) = 9.97331e-100; iqr_exclusion_sensitivity effect 0.00446728; 95% marginal CI [0.00319413, 0.00595003]; p (Holm-adjusted within family) = 5.68822e-36
- S02 / b: available_case effect 0.00145536; 95% marginal CI [0.00080609, 0.00229395]; p (Holm-adjusted within family) = 7.67891e-14; six_field_complete effect 0.00107385; 95% marginal CI [0.000407022, 0.00205646]; p (Holm-adjusted within family) = 1.38134e-06; retrospective_single_imputation effect 0.00145536; 95% marginal CI [0.00080609, 0.00229395]; p (Holm-adjusted within family) = 7.67891e-14; iqr_exclusion_sensitivity effect 0.00124158; 95% marginal CI [0.000618938, 0.0020777]; p (Holm-adjusted within family) = 1.07431e-10
- S02 / a:b: available_case effect 3.08362e-05; 95% marginal CI [0, 0.000234709]; p (Holm-adjusted within family) = 0.795849; six_field_complete effect 2.2413e-05; 95% marginal CI [0, 0.0002994]; p (Holm-adjusted within family) = 0.923295; retrospective_single_imputation effect 3.08362e-05; 95% marginal CI [0, 0.000234709]; p (Holm-adjusted within family) = 0.795849; iqr_exclusion_sensitivity effect 5.27468e-07; 95% marginal CI [0, 8.30284e-05]; p (Holm-adjusted within family) = 1
Attendance range-only missing-value bounds for High minus Low population means: [-1.35831, 10.175] percentage points. These are identification bounds allowing all missing attendance to vary over 40-100, not confidence intervals or plausible missingness estimates. They show what is not identified without missingness assumptions.

## Multiplicity and practical interpretation
Holm adjusts primary rows within declared families, including all factorial terms, with a global Holm column for additional caution. Variance diagnostics and sensitivity scopes have their own families and are not used to select primary tests. The two education-level pass tests are algebraically redundant views retained for original scope, not independent corroboration. Coefficient intervals are marginal; coefficient p-values are Holm-adjusted within scenario as a separate exploratory family. Small p-values in large synthetic samples do not establish practical importance. No clinical or educational minimal important difference was established.

## How to run it again
Run Rscript --vanilla scripts/run_analysis.R --step=inference. The code is in R/inference_registry.R, R/04_statistical_inference.R, R/inference_pipeline.R and R/inference_reporting.R; the checks are in tests/cases/inference_cases.R and tests/cases/reporting_correction_cases.R.
Measured run: 31 registry hypotheses; 280 result rows (including alternatives/scenarios); 36 checks, 36 PASS / 0 FAIL / 0 SKIP. Statistical elapsed seconds: 12.3767.
Results of the checks are in outputs/inference/all_tests.csv.
All statistical warnings are kept in statistical_warnings.csv.

## Limits
No prospective sampling frame, real-university external validation, timestamps, verified cutoff, clustering metadata, exact generator commit or real intervention evidence is available. Missing-data scenarios do not resolve nonignorable missingness. Confidence intervals use theoretical reference assumptions and cannot supply real-world validity to synthetic records. Robust alternatives reduce specified variance assumptions but do not establish independence, linearity or causal identification.
The fits in this report explain associations. They are not prediction models.
