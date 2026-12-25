# EduRisk Analytics

**Estimating the risk of failing an exam, and deciding when an alert is worth its cost.** One-page summary.

> **All student records are synthetic,** so nothing here is proven for real students.

## The question

A model can give every student a risk of failing. That does not say whom to offer help. This project uses 40,248 synthetic undergraduate records to go from a prediction to a decision, and shows how sure each step is.

## What was found

| Question | Answer |
|---|---|
| How good are the predictions? | Marks: typical error 9.55, against 15.80 for guessing the average. Failure: ROC AUC 0.883. Both on 6,039 test records, scored once |
| Is accuracy enough? | No. 84.1% sounds good, but saying that everyone passes gives 77.5%, and at a 50% limit the model finds only 51.4% of failing students |
| When should an alert be raised? | From a risk of 13.0%, if a missed failure costs 100 units and a false alert 15. On other records this finds 90.2% of failing students instead of 56.1%, and alerts 44.6% of all instead of 17.9% |
| Do complex methods help? | Little. Ten inputs work as well as 36. A Bayesian model predicts the same, but shows its doubt |
| Who gets false alerts? | 37.9% of passing students with low family income, against 20.5% with high income |

![Right and wrong decisions at an alert limit of 50% and of 13.0%](../outputs/decision/figures/confusion_matrices.png)

The costs are assumptions, not money. The 13.0% limit is cheaper only if support works; in a planning calculation it must add about 3.7 marks. Nobody was helped, so no saving was measured.

## How the work was done

- **Methods:** hypothesis tests with effect sizes, linear and logistic regression, principal components, Bayesian regression, cost-based decisions and a check of mistakes by group.
- **Care:** plans locked before the models were built, test records scored once for the final models, main results calculated a second time in Python.
- **Tools:** R, Stan, Shiny, testthat and renv; a dashboard shows all results and a cost simulator.

## What it cannot show

The data come from a program, the test is internal, and nobody has checked when each input would be known. A support trial and weekly records are only planned. The project began as coursework by a group of four; one member made this version later, and AI assistants wrote and checked a large part of it.
