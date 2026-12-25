# How to reproduce the results

Run every command in the project folder. You need R 4.5.1. Python is only needed for one extra check.

## Commands

| Goal | Command | Time |
|---|---|---|
| Try the code with invented records; needs no package and no data | `Rscript --vanilla scripts/run_demo.R` | seconds |
| Install the recorded packages (downloads them) | `Rscript --vanilla scripts/setup_environment.R` | minutes, depends on the connection |
| Open the app at http://127.0.0.1:4173 | `Rscript --vanilla scripts/run_app.R` | seconds |
| Say where to get the raw data | `Rscript --vanilla scripts/get_data.R` | |
| Check the downloaded file and put it in its place | `Rscript --vanilla scripts/get_data.R --from=<csv or zip file>` | seconds |
| Run the whole analysis again | `Rscript --vanilla scripts/run_analysis.R --step=all --refit` | about 18 minutes on a fast laptop |
| Run one step | `Rscript --vanilla scripts/run_analysis.R --step=quality` | |
| Run all tests | `Rscript --vanilla scripts/run_tests.R` | about two minutes |
| Write the research report and the summary again; `--pdf` also prints them and needs Python with Playwright and PyMuPDF, and Microsoft Edge | `Rscript --vanilla scripts/build_reports.R --pdf` | seconds |
| Write the case study again; `--pictures` also draws the pictures and needs Python with Playwright, and Microsoft Edge | `Rscript --vanilla scripts/build_assets.R --pictures` | seconds |
| Write the folder for a web host; uploads nothing, see [deployment.md](deployment.md) | `Rscript --vanilla scripts/build_deployment.R` | seconds |
| Check the code without running it | `Rscript --vanilla scripts/check_code.R` | seconds |

After the setup, `renv::restore()`, `testthat::test_dir("tests")` and `shiny::runApp()` also work in an R session started in this folder.

## The demo is not the analysis

`scripts/run_demo.R` invents 3,000 records with its own simple rules, runs the data checks, divides the records and fits four models. It writes to `outputs/demo/`, and every file there is labelled DEMONSTRATION DATA. Its numbers show that the code works. They are not results of this project.

## What a new copy does not contain

Git leaves out the raw data, tables with full student records and large model files; [data/README.md](../data/README.md) lists them. Each step says which file is missing and which step makes it. `--refit` runs the Bayesian sampler again; leave it out when its files are there.

**The test records are not used again.** The step `models` fits the published models once more from training and validation records. It keeps them only if the records are divided as published and the coefficients agree to six decimal places. Then it reuses the saved test result. [History of the test records](test_set_history.md) explains why.

## Settings

All settings are in `config/`. They were fixed before the results they belong to, and their hashes are checked at every run. `config/data_schema.csv` holds the rules for each column: a file with a missing column, a wrong type or a value out of range is refused.

## Random seeds

| Use | Seed | Set in |
|---|---|---|
| Training, validation and test parts | 42 | `R/predictive_contract.R` |
| Five folds of the training part | 4301 | `R/predictive_contract.R` |
| Intervals of the test results | 9104 | `R/predictive_contract.R` |
| Points drawn in scatter charts | 42 | `R/eda_descriptive.R` |
| Intervals in the model comparison: bootstrap | 5105 | `config/model_comparison_settings.csv` |
| Trial plan: simulation | 10101 | `config/phase10_design_settings.csv` |
| Trial plan: demo | 10102 | `config/phase10_design_settings.csv` |
| PCA: bootstrap | 7107 | `config/phase7_pca_settings.csv` |
| PCA: parallel | 7108 | `config/phase7_pca_settings.csv` |
| PCA: plot sample | 7109 | `config/phase7_pca_settings.csv` |
| Bayesian model: sample | 8101 | `config/phase8_bayesian_settings.csv` |
| Bayesian model: sampler | 8102 | `config/phase8_bayesian_settings.csv` |
| Bayesian model: bootstrap | 8104 | `config/phase8_bayesian_settings.csv` |
| Bayesian model: predictive | 8105 | `config/phase8_bayesian_settings.csv` |
| Bayesian model: small | 8103 | `config/phase8_bayesian_settings.csv` |
| Cost policy: selection | 9101 | `config/phase9_decision_settings.csv` |
| Cost policy: evaluation | 9102 | `config/phase9_decision_settings.csv` |
| Weekly plan (simulated): panel | 10201 | `config/timeseries_settings.csv` |
| Weekly plan (simulated): recovery | 10202 | `config/timeseries_settings.csv` |
| Weekly plan (simulated): detection | 10203 | `config/timeseries_settings.csv` |
| Demo records | 1 | `R/demo.R` |

## Generated files

Everything in `outputs/`, the reports named in [analysis_steps.md](analysis_steps.md) and `dashboard/data/` is written by code. Do not edit these files. Each step lists its result files with their hashes in `outputs/<step folder>/artifact_manifest.csv`. The app only reads saved files and never fits a model.

## What was tested

On 25 December 2026 the whole path was tried in a new folder that held only the public files, on Windows 11 with R 4.5.1:

- All 133 recorded packages were installed into an empty library in about four minutes, without a compiler.
- All 13 steps ran from the raw file to the app without an error.
- Every number in the result tables was the same as the published one. Only running times, dates and file hashes that depend on them differed.

On Linux (Ubuntu 24.04, R 4.5.1) the packages, the demo, the code check, the app and all tests that need no private file work. With the raw file, the steps `quality`, `exploration` and `inference` finish, and `models` fits the published models again: more than one million saved numbers were compared, and every relative difference is smaller than one in a billion. Then `models` stops on purpose, because it compares files byte by byte with the frozen ones, and the last digits differ. **So the complete analysis runs on Windows only.**

Not tested: macOS and other versions of R.
