# Tests

| Command | What it does |
|---|---|
| `Rscript --vanilla scripts/run_tests.R` | Runs all tests. Add part names to run only some, `--jobs=2` for a small computer, `--summary=<file>` to write a table |
| `Rscript --vanilla scripts/check_code.R` | Reads the code without running it: files that cannot be read, functions that do not exist, wrong arguments, packages missing from `renv.lock` |
| `Rscript --vanilla scripts/check_repository.R` | Searches the whole Git history for private details, large files and files that do not belong there. After `git config core.hooksPath scripts/hooks` it also runs before every push |
| `Rscript --vanilla scripts/run_demo.R` | Runs the main steps with invented records |
| `python tests/independent/recalculate.py` | Calculates the results a second time in Python; needs the raw data |

The latest counts are in [test_summary.md](test_summary.md).

## Without the raw data

The raw data and large model files are not in the public folder. There, the tests use the invented records of the demo. Checks that need the real records, such as "40,248 undergraduates", are skipped one by one with their names. The column `data` in `tests/expected_tests.csv` says which these are.

A pass in the public folder shows that the code calculates correctly. That the published numbers follow from the real file is only checked where that file is present.

## What is tested

Each row names examples, not all tests.

| Topic | Examples |
|---|---|
| Data loading | `Malformed or empty CSV rejected`, `Original CSV loads from portable root` |
| Data schema | `Missing columns rejected`, `Range violations reported without dropping records` |
| Feature transformations | `Numeric imputation uses training median despite shifted evaluation data`, `Missing categories are explicit without missing encoded values` |
| Dataset separation | `Partition IDs are disjoint and cover every fixture record`, `Production split covers all 40248 undergraduates with no overlap` |
| Data leakage protections | `Feature manifest excludes both targets IDs and all post-exam fields`, `Evaluation mutation cannot alter fitted preprocessing`, `Model selection signature cannot receive the test vault` |
| Metric calculations | `RMSE MAE and SSE SST R2 match hand calculations`, `Failure confusion metrics and rank AUC match a hand fixture` |
| PCA transformations | `Loadings and eigenvalues match an independent correlation eigen-decomposition`, `Imputation centring and scaling come from training rows only` |
| Alert limit | `Formula cut-off is 15/115 and matches the pass-probability form`, `Grid search equals a direct search and prefers the lower cut-off on ties` |
| Costs | `Event is Fail: a missed failure costs 100 and an unnecessary alert 15`, `support is charged for every alert, right or wrong` |
| Saved models | `Saved-model round-trip reproduces score intervals and failure risks`, `A bundle that is missing or was changed is refused` |
| App start | `The app starts in its own process, answers and stays up`, `the app starts from the project folder and shows its first page` |
| Invalid input | `Each invalid input is refused with a message that names the field`, `Invalid costs are refused in plain words` |
| Reproducibility | `CV folds are deterministic stratified training partitions`, `a rebuilt model must give the published coefficients` |

## GitHub Actions

[.github/workflows/checks.yml](../.github/workflows/checks.yml) installs R and the recorded packages on Windows and Linux, checks the code, runs the demo and runs all tests, including a start of the app. It has only the right to read the code.

It runs after every push. **On 26 December 2026 it passed on both systems**: 440 tests passed, 0 failed, and 104 were skipped because they need private files. This says nothing about later versions, so look at the newest run.

Code coverage was not measured.
