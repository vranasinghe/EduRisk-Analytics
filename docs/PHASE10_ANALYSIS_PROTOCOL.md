# Phase 10 experimental-design protocol — frozen before any sample size is computed

Phase number follows docs/MASTER_SPEC.md (Phase 10, Academic Task 6, audit item A25). On 25 December 2026 the user authorized the experimental design. The time-series half of Phase 10 (Task 9), Shiny and the final report are not part of this work.

This file fixes how the planning numbers are calculated. The trial itself is described in reports/trial_protocol.md. **No trial has been run. No student received anything.**

## Questions
1. How many students does each design on the slides need: completely randomised (CRD), blocked (RCBD), and blocked with the previous score as a covariate (ANCOVA)?
2. How do dropout, sharing of materials, and randomising whole tutorial groups change that number?
3. Do the formulas hold for these skewed, capped marks when checked by simulation?
4. How large must the effect of support be before the Phase 9 alert policy is worth using?

## What was already known
From Phases 2 to 4 and a check today, on the training records: exam mark SD 15.85, correlation with the previous score 0.498, 22.5% failing, and mean marks of 69.2, 62.2 and 54.2 for easy, medium and hard exams. Phase 9 showed that the 0.13 cut-off loses to 0.50 when help prevents only 25% of the missed-failure cost. No sample size had been computed.

## Planning inputs
The 28,173 training records only. Validation and test records are not used. `exam_score` stands in for the trial exam and `previous_exam_score` for the baseline. These are synthetic, so a university must replace them with its own exam data before using any sample size.

## Smallest effect worth detecting
3 marks out of 100, set before computing any sample size. This is about 0.19 SD. Kraft (2020) puts typical field trials in education between 0.05 and 0.20 SD. Yang et al. (2021) report about 0.50 SD for classroom quizzing, which would be about 8 marks. The plan uses the smaller value because the control group also gets normal support. Effects of 2, 3, 4, 5 and 8 marks are all shown.

## Designs
Two equal groups, two-sided 5% test, 80% power (90% also shown).
- crd: students randomised without blocks; one-way ANOVA (the same as a t test).
- rcbd: three blocks (low, middle, high) at the thirds of the previous score; treatment + block.
- ancova: the same blocks for randomising; treatment + block + previous score.
- ancova_difficulty: also adjusts for exam difficulty. Sensitivity only, because students on one course sit one exam.
Sample sizes use the noncentral t distribution with the residual SD of each model in the planning records.
Rule: start with crd and move to the next design only if it needs at least 5% fewer students than the design chosen so far.

## Real-world adjustments
- Dropout 15%: divide by 0.85. Consent 70%: divide again by 0.70 for invitations.
- Sharing: if a share c of the control group gets the practice tests, the effect shrinks to (1 - c) times its size. c = 0, 0.1, 0.2, 0.3. Students in the support group who do not use it have the same effect.
- Tutorial groups of 25 randomised instead of students: intraclass correlation 0.01, 0.05 and 0.10, t test on group means with 2k - 2 degrees of freedom.

## Other outcomes
- Failing the exam (below 50): sample size and power for a comparison of two proportions if every supported student gains 3 marks.
- Smallest effect detectable inside one block.

## Simulation (every outcome is SIMULATED)
2,000 simulated trials per scenario. Students are drawn with replacement from the planning records, randomised by the project code, given the assumed effect, capped at 100 and analysed with each design.
- No effect: false-positive rate. Accept if at or below 0.065.
- 3 marks: power. The formula is supported if simulated and calculated power differ by at most 0.03.
- 20% of controls get the support.
- Uneven dropout: 15% leave both groups, but in the control group 40% of the failing students leave.
One simulated trial is analysed in full to show that the analysis plan runs. Its numbers are not findings.

## Link to the alert policy (descriptive)
On the 18,173 records used in Phase 9: add the same gain, from 0 to 25 marks, to every alerted student and count who still fails. Costs stay 100 per student who fails and 15 per alert to a student who would have passed anyway. Compare the 0.1304 cut-off, the 0.50 cut-off and no alerts. Report the smallest gain at which 0.1304 costs no more than each of the others. A constant gain for everybody is an assumption. Phase 9 policies and results are not changed.

## Not done here
No causal effect is estimated. No weekly or repeated measurements are created. Ethics approval, consent and course details belong to the university.

## References
- Borm, G. F., Fransen, J., & Lemmens, W. A. J. G. (2007). A simple sample size formula for analysis of covariance in randomized clinical trials. Journal of Clinical Epidemiology, 60(12), 1234-1238.
- Hopewell, S., et al. (2025). CONSORT 2025 statement: updated guideline for reporting randomised trials. BMJ, 389, e081123.
- Kraft, M. A. (2020). Interpreting effect sizes of education interventions. Educational Researcher, 49(4), 241-253.
- Yang, C., Luo, L., Vadillo, M. A., Yu, R., & Shanks, D. R. (2021). Testing (quizzing) boosts classroom learning: A systematic and meta-analytic review. Psychological Bulletin, 147(4), 399-435.
