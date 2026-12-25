# Trial protocol: weekly practice tests with feedback

**PROPOSAL. No trial has been run**, no ethics approval has been requested and no student has taken part. Sample sizes come from synthetic records and must be recalculated with real exam data.

## Question

Do weekly practice tests with feedback, added to usual support, raise undergraduate exam marks compared with usual support alone?

## Design

Two equal groups, students randomised inside blocks of previous exam score, phased rollout. Everyone gets the practice tests by the end of the semester.

![Trial plan](../outputs/experiment/figures/trial_plan.png)

| When | Support first | Support later |
|---|---|---|
| Week 0 | Consent, previous score, randomise | Consent, previous score, randomise |
| Weeks 1-7 | Usual support + weekly practice test | Usual support |
| Week 8 | Main exam | Main exam |
| Weeks 9-14 | Practice tests continue | Practice tests start |
| Final exam | Recorded | Recorded |

The main comparison is in week 8 because after that both groups have support. The final exam can only compare early with late support.

## Eligibility

- Included: undergraduates on the chosen course, aged 18 or over, with a previous exam score, who give written consent.
- Not included: students who will not sit the week 8 exam.
- Students with approved exam adjustments are included, and the adjustments stay the same in both groups.

## Support and comparison

- Support: one short practice test each week for seven weeks, with correct answers and feedback within two days.
- Comparison: the tutoring, materials and office hours the course normally offers. Nothing is taken away.
- Use is recorded: tests started and finished, in both groups.

## Randomisation

- Three blocks by previous score: low, middle and high thirds of the enrolled students (64.5 and 74.4 in the planning records).
- 1:1 inside each block, in small sets of random size 4 or 6, using `design_randomise()` in `R/12_experimental_design.R`.
- A person outside the teaching team creates the list with a new secret seed. Staff see a student's group only after consent and the previous score are recorded.
- Students and tutors will know the group. Exam markers must not.
- `outputs/experiment/example_allocation_SIMULATED.csv` shows the format. It must not be used for a real trial.

## Outcomes

- **Primary outcome:** mark (0 to 100) in the week 8 exam. Same exam and time for both groups.
- Secondary outcomes: failing that exam (below 50), practice tests finished, attendance, and self-rated stress.
- Final exam mark: descriptive only.

## Number of students

Randomise 780 students (390 per group), so invite about 1,115 if 70% consent. After 15% dropout at least 662 marks are expected. This gives 80% power for a gain of 3 marks at the 5% level, with an SD of 13.7 after adjusting for block and previous score.

If about a fifth of the later group are expected to use the material early, randomise 1,218 instead. The study is too small to settle failure rates, which would need 1,830 marks.

## Analysis

1. Main analysis: ANCOVA with mark = group + block + previous score. Report the difference in marks with its 95% interval. Every student counts in the group they were randomised to, whether or not they used the support.
2. Checks: the same model with robust (HC3) standard errors, the blocked ANOVA without the previous score, and the group x block interaction. The interaction is exploratory.
3. Failing: difference in failure rates, tested with a Mantel-Haenszel test across blocks. Secondary p-values use the Holm correction.
4. No interim look at the main outcome.

What the result will mean, fixed now:

| 95% interval for the gain | Conclusion |
|---|---|
| Entirely above 0 | Support raises marks |
| Includes 0, and stays below 3 marks | A gain worth having is unlikely |
| Includes 0 and 3 marks | Not settled |
| Entirely below 0 | Support lowers marks; stop the rollout |

Before linking support to the Phase 9 alert rule, compare the gain with 2.7 marks (needed to beat no alerts) and 3.7 marks (needed to beat the 50% cut-off). Both use invented costs.

## Dropout and missing marks

- Record who leaves, when, and why, by group and block. Offer a second exam date to everyone who misses the first.
- The main analysis uses all students with a mark. It is repeated with multiple imputation from the previous score, group and block.
- Then lower the missing marks in one group step by step and report how large the shift must be to change the conclusion.
- Simulation shows that uneven dropout is the most serious threat, even at 15% in total.

## Sharing between groups

- Give access through personal logins, change questions between weeks, and ask students not to share before week 8.
- Measure sharing with system logs and a short question in week 8.
- Randomise whole tutorial groups only if sharing cannot be controlled. That needs more students and a mixed model.

## Ethics and safety

- Ethics approval, informed consent and the right to leave without any effect on grades.
- The week 8 exam must not decide grades or progression, because only one group has had the practice tests by then.
- Group allocation is never used in grading. Usual help is never refused, and a member of staff contacts any student in serious difficulty, in either group.
- Store only the data needed, with codes instead of names. The previous score and stress answers are confidential.
- Everyone gets the practice tests from week 9.

## Reporting

Register the plan before the first student is invited. Report with the CONSORT 2025 checklist and flow diagram, whatever the result.

## The university must decide

- Course, dates, exam and person responsible.
- SD, correlation and dropout from its own past exams, then a new sample size.
- Smallest gain worth paying for, and real costs.
- Ethics committee, data protection and consent forms.
