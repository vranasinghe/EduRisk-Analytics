# History of the test records

A test is only fair if the records were not seen before. This page lists every use of the 6,039 test records, so readers can judge the results.

## What happened

| Order | Use | What was seen | Effect on fairness |
|---|---|---|---|
| 1 | The first coursework script split the same undergraduate records 80/20 in another way, fitted models and reported test results | Records that are now in the test part, in both roles | It was roughly known which inputs work and how good the results can be |
| 2 | Tables, charts and hypothesis tests used all 40,248 undergraduate records | All marks, including those now in the test part | The hypotheses are exploratory |
| 3 | Models step, 23 November 2026: the plan, the split and the final models were fixed first; then the test part was scored once | Scores of the final models and simple comparisons | This is the published test result |
| 4 | Alert limits, 25 December 2026: the fixed limits were scored on the same records a second time | Costs and alerts | Labelled as a repeat, not used to choose a limit |
| 5 | Portfolio Phase 04: a second program calculated the published numbers again | The same numbers | No new model and no new choice |
| 6 | Portfolio Phase 05: new models were compared on training and validation records only | Nothing; the test part was removed before any fit | None. The new models have no test result |
| 7 | Portfolio Phases 06 to 08: views of the components and the Bayesian model, alert limits, and errors by group | Nothing new; only training and validation records, and the saved result of row 4 | None |
| 8 | Portfolio Phase 10: the published models can be fitted again in a new copy of the project | Nothing; the test records are written to their file and are not scored | None |

The app also shows all undergraduate records on its Explore page, including the test part.

The steps for principal components and the Bayesian model removed the test part before any calculation.

The overlap between the split in row 1 and the split used now was not counted.

## What this means

- The test result is a **fair internal check of the saved models**. No input, limit or setting was changed because of it.
- It is **not independent evidence**. The records were known before, and they come from the same program as the training records.
- The test part is **used up**. A new or changed model must not be scored on it and called tested.
- The validation records were also used several times: to choose the models, to compare principal components and Bayesian models, and to choose alert limits. Small differences on them mean little.

## Rule from now on

New models are compared on the training folds and the validation records only. They are labelled "not tested". A final test needs new records. The program that made the data could create some with another random seed. That would test the model on the same rules again, not on real students.
