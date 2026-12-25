# Data dictionary — synthetic student examination dataset

Generated from the Phase 1 contract and observed normalized, non-imputed source data.
Observed type describes R storage after strict token parsing; CSV itself stores text. Bounds/categories describe the documented synthetic generator, not real university eligibility.
No feature is approved for strict early warning until a cutoff and measurement availability are documented. Missing values remain NA in source cohorts.

## student_id

Synthetic record identifier

- Expected type: character; observed normalized type: character.
- Generator identifier format STU_######. Basis: Generator identifier format STU_######.
- Missing-value policy: Required; missing values fail this source contract.
- Role: identifier.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Identifier memorization; no substantive predictive meaning.
- Early-warning eligibility: FALSE; Never a predictor.

## age

Age in years

- Expected type: integer; observed normalized type: integer.
- Range: 14 to 20. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## gender

Reported gender category

- Expected type: character; observed normalized type: character.
- Categories: Female|Male|Other. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## education_level

Education cohort

- Expected type: character; observed normalized type: character.
- Categories: High School|Undergraduate. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: cohort_selector.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Cohort membership used for filtering, not modelling.
- Early-warning eligibility: FALSE; Filter only; constant in undergraduate cohort.

## school_type

School governance type

- Expected type: character; observed normalized type: character.
- Categories: Charter|Private|Public. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## family_income

Household income band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Lower-Middle|Middle|Upper-Middle. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## parent_education

Parent education category

- Expected type: character; observed normalized type: character.
- Categories: Associate|Bachelor|Doctorate|High School|Master. Basis: Generator enumerated categories.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit explicit missing category.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## urban_rural

Residential location category

- Expected type: character; observed normalized type: character.
- Categories: Rural|Suburban|Urban. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## previous_exam_score

Prior examination score in marks

- Expected type: double; observed normalized type: double.
- Range: 30 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Prior by name; chronology must be confirmed.
- Leakage risk: Verify prior exam/GPA predates target and chosen cutoff; correlated baseline pair.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## previous_gpa

Prior GPA on 1-4 scale

- Expected type: double; observed normalized type: double.
- Range: 1 to 4. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit median with indicator.
- Role: candidate_predictor.
- Before examination: Prior by name; chronology must be confirmed.
- Leakage risk: Verify prior exam/GPA predates target and chosen cutoff; correlated baseline pair.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## attendance_percentage

Attendance percentage

- Expected type: double; observed normalized type: double.
- Range: 40 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit median with indicator.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Possible final-semester/exam total; cannot relabel as cutoff snapshot.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## assignment_completion_rate

Assignments completed as a percentage

- Expected type: double; observed normalized type: double.
- Range: 20 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Possible final-semester/exam total; cannot relabel as cutoff snapshot.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## class_participation

Class participation band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Medium. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## study_hours_per_day

Daily study hours

- Expected type: double; observed normalized type: double.
- Range: 0.5 to 12. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## self_study_hours

Daily self-study hours

- Expected type: double; observed normalized type: double.
- Range: 0.2 to 10. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## private_tuition

Private tuition indicator

- Expected type: integer; observed normalized type: integer.
- Range: 0 to 1. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## online_learning_hours

Online learning hours

- Expected type: double; observed normalized type: double.
- Range: 0 to 15. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## study_consistency

Study consistency band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Medium. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## study_environment

Study environment category

- Expected type: character; observed normalized type: character.
- Categories: Moderate|Noisy|Quiet. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## study_method

Study method

- Expected type: character; observed normalized type: character.
- Categories: Flashcards|Group Study|Practice Tests|Self-Reading|Summarizing. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## revision_frequency

Revision frequency

- Expected type: character; observed normalized type: character.
- Categories: Daily|Rarely|Weekly. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## practice_tests_completed

Practice test count

- Expected type: integer; observed normalized type: integer.
- Range: 0 to Inf. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Possible final-semester/exam total; cannot relabel as cutoff snapshot.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## notes_quality

Notes quality band

- Expected type: character; observed normalized type: character.
- Categories: Average|Excellent|Poor. Basis: Generator enumerated categories.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit explicit missing category.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## sleep_hours

Sleep hours

- Expected type: double; observed normalized type: double.
- Range: 3 to 11. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## sleep_quality

Sleep quality category

- Expected type: character; observed normalized type: character.
- Categories: Excellent|Fair|Good|Poor. Basis: Generator enumerated categories.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit explicit missing category.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## daily_screen_time

Daily screen time hours

- Expected type: double; observed normalized type: double.
- Range: 1 to 14. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## physical_activity_hours

Physical activity hours

- Expected type: double; observed normalized type: double.
- Range: 0 to 12. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## break_frequency

Break frequency

- Expected type: character; observed normalized type: character.
- Categories: Frequently|Occasionally|Rarely. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## stress_level

Stress index

- Expected type: integer; observed normalized type: integer.
- Range: 1 to 10. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## motivation_level

Motivation band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Medium. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## internet_access

Internet access indicator

- Expected type: integer; observed normalized type: integer.
- Range: 0 to 1. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## device_availability

Device access category

- Expected type: character; observed normalized type: character.
- Categories: Dedicated|None|Shared. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## educational_app_usage

Educational app usage band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Moderate. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## online_course_hours

Online course hours

- Expected type: double; observed normalized type: double.
- Range: 0 to 20. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## exam_difficulty

Target examination difficulty tier

- Expected type: character; observed normalized type: character.
- Categories: Easy|Hard|Medium. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Unverified; exclude if assigned or judged after the exam.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## exam_preparation_days

Final preparation days

- Expected type: integer; observed normalized type: integer.
- Range: 1 to 30. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Possible final-semester/exam total; cannot relabel as cutoff snapshot.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## questions_attempted

Questions attempted in target exam

- Expected type: integer; observed normalized type: integer.
- Range: 85 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: post_exam.
- Before examination: No; target examination responses.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never an early-warning predictor.

## questions_correct

Questions correct in target exam

- Expected type: integer; observed normalized type: integer.
- Range: 0 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: post_exam.
- Before examination: No; target examination responses.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never an early-warning predictor.

## time_management_score

Time management index

- Expected type: double; observed normalized type: double.
- Range: 10 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Blank -> NA; retain un-imputed; future training-fit median with indicator.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## exam_anxiety_level

Exam anxiety index

- Expected type: double; observed normalized type: double.
- Range: 1 to 10. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: candidate_predictor.
- Before examination: Plausible; measurement date unverified.
- Leakage risk: Time of measurement unknown; no timestamps.
- Early-warning eligibility: FALSE; Requires documented prediction-time scenario.

## exam_score

Target examination score in marks

- Expected type: double; observed normalized type: double.
- Range: 0 to 100. Basis: Generator clipping/distribution bounds; practice count has no fixed upper bound.
- Missing-value policy: Required; missing values fail this source contract.
- Role: target.
- Before examination: No; target exam outcome.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never a predictor of either target.

## performance_grade

Score-derived grade

- Expected type: character; observed normalized type: character.
- Categories: A|B|C|D|F. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: outcome_derived.
- Before examination: No; derived from target score.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never a predictor.

## pass_status

Score-derived pass/fail status

- Expected type: character; observed normalized type: character.
- Categories: Fail|Pass. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: target.
- Before examination: No; target exam outcome.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never a predictor of either target.

## performance_level

Score-derived performance band

- Expected type: character; observed normalized type: character.
- Categories: High|Low|Medium. Basis: Generator enumerated categories.
- Missing-value policy: Required; missing values fail this source contract.
- Role: outcome_derived.
- Before examination: No; derived from target score.
- Leakage risk: Direct target or post-outcome leakage.
- Early-warning eligibility: FALSE; Never a predictor.

