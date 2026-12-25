# Data quality report

Source: original synthetic student_exam_performance.csv. No causal or external-generalization claim is made.

No observations were imputed or removed for missing predictors; categorical whitespace/blanks were normalized only in memory.

## Cohort verification

- full: 100000 rows, 44 variables; Pass=77389, Fail=22611 (22.61100% Fail); duplicate rows=0, duplicate IDs=0; complete records=59798; missing cells=49196.
- undergraduate: 40248 rows, 44 variables; Pass=31195, Fail=9053 (22.49304% Fail); duplicate rows=0, duplicate IDs=0; complete records=24182; missing cells=19608.

## Missingness

- full / parent_education: 6526 missing (6.52600%).
- full / previous_gpa: 7793 missing (7.79300%).
- full / attendance_percentage: 9863 missing (9.86300%).
- full / notes_quality: 8407 missing (8.40700%).
- full / sleep_quality: 6994 missing (6.99400%).
- full / time_management_score: 9613 missing (9.61300%).
- undergraduate / parent_education: 2587 missing (6.42765%).
- undergraduate / previous_gpa: 3167 missing (7.86871%).
- undergraduate / attendance_percentage: 3911 missing (9.71725%).
- undergraduate / notes_quality: 3356 missing (8.33830%).
- undergraduate / sleep_quality: 2735 missing (6.79537%).
- undergraduate / time_management_score: 3852 missing (9.57066%).

Joint patterns (including complete rows) are in missing_patterns.csv. Literal NA/Unknown tokens and normalized whitespace counts are in ingestion_log.csv. Device None remains a meaningful category.

## Validation, distributions and suspicious values

Schema/range/category/outcome/duplicate errors: 0 . No invalid record was silently removed.
Full education-level and pass/fail distributions are in category_distributions.csv; cohort_filter_log.csv records every exclusion reason. All identifiers are preserved in the non-imputed undergraduate RDS.
All numerical variables, including score quantiles/ranges/zero counts, are summarized in numeric_summary.csv. Score bins/counts are in score_distribution.csv. These are quality summaries, not Phase 2 inferential analysis.

- Age below 18 (synthetic realism concern, not invalid): 23092. Records retained.
- Stress at ceiling 10 (generator clipping): 28061. Records retained.
- Score equals zero (MAPE would be undefined): 1. Records retained.

## Target-derived features and limitations

Never use student_id, targets exam_score/pass_status, score-derived performance_grade/performance_level or post-exam questions_correct/questions_attempted as early-warning predictors. education_level is a cohort selector. Every candidate remains conditional on verified cutoff availability; see config/leakage_policy.csv.
Pass/grade/performance rules and questions_correct <= questions_attempted are checked. Synthetic generator ranges are enforced, not interpreted as real student population bounds.
No timestamps/repeated measures exist. Single synthetic snapshot cannot establish intervention effectiveness or deployment validity. Exact generator commit/download chain is unknown. Previous Phase 0 explored the full dataset; no future internal holdout can be described as an externally unseen cohort.
No training/validation/test partition, learned source-cohort imputation, PCA, predictive fitting, Bayesian analysis or Shiny work was performed. Missingness mechanism in a real university is unknown.

See docs/data_provenance.md. Checks/test results are separate from these quality statistics.
