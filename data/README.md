# Data

The raw data are **synthetic**: a program made them, and no real student is described. They are not stored in this folder.

## Get the raw file

1. Open the [dataset page on Kaggle](https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset). Its licence is CC BY-NC-SA 4.0 (checked on 25 December 2026). [LICENSE-DATA.md](LICENSE-DATA.md) explains what that means here.
2. Run `Rscript --vanilla scripts/get_data.R --from=<the downloaded csv or zip file>`. It checks the file and puts it in `data/raw/`.
3. Run `Rscript --vanilla scripts/run_analysis.R --step=quality`.

Without the raw data, `Rscript --vanilla scripts/run_demo.R` runs the main steps with invented records.

The file has 100,000 rows, 44 columns and 25,749,462 bytes. Its MD5 hash must be the one in [config/input_hashes.csv](../config/input_hashes.csv). A file with another hash is refused, because the saved results belong to this exact file. The dataset page may offer a newer version one day; that version would not work here.

## Files kept on one computer only

Git ignores the files below. They hold full student records or are large models. Without them the app still works, and the tests use invented records. Checks that need the files are skipped one by one with a message.

| File | Made by |
|---|---|
| `outputs/data_quality/undergraduate_non_imputed.rds` | step `quality` |
| `outputs/models/test_vault.rds`, `development.rds`, `linear_model.rds`, `logistic_model.rds`, `cv_recipes.rds`, `cv_oof.csv`, `classification_observations.csv`, `regression_observations.csv` | step `models` |
| `outputs/pca/predictions.rds` | step `pca` |
| `outputs/bayesian/predictions.rds`, `outputs/bayesian/fits/full_36_*.rds` | step `bayesian` with `--refit` |

In a new copy, the step `models` makes its files again without scoring the test records. The list of rebuilt files is `outputs/models/rebuilt_files.csv`, also kept on one computer only. See [docs/reproducibility.md](../docs/reproducibility.md).

More about the source: [docs/data_provenance.md](../docs/data_provenance.md) and [docs/data_card.md](../docs/data_card.md). Meaning of each column: [docs/DATA_DICTIONARY.md](../docs/DATA_DICTIONARY.md).
