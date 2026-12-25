# Test summary

These tables were written by `scripts/run_tests.R --summary=<file>`. They are local runs. On 26 December 2026 the workflow also ran on GitHub, on Windows and on Ubuntu 24.04. Each run had 440 tests passed, 0 failed and 104 skipped. Eight tests of a video script and one of short texts were removed later, together with those texts. [testing.md](testing.md) explains the tests.

## With the real data, Windows

Run on 2026-12-25 with R version 4.5.1 (2025-06-13 ucrt) on Windows 11 x64 (build 26300).

| Part | Tests | Passed | Failed | Skipped |
|---|---|---|---|---|
| app_pages | 16 | 16 | 0 | 0 |
| assets | 6 | 6 | 0 | 0 |
| bayesian_checks | 24 | 24 | 0 | 0 |
| bayesian_results | 15 | 15 | 0 | 0 |
| checks | 9 | 9 | 0 | 0 |
| comparison | 12 | 12 | 0 | 0 |
| dashboard | 28 | 28 | 0 | 0 |
| decisions | 13 | 13 | 0 | 0 |
| deployment | 10 | 10 | 0 | 0 |
| exploration | 38 | 38 | 0 | 0 |
| foundation | 39 | 39 | 0 | 0 |
| groups | 16 | 16 | 0 | 0 |
| inference | 37 | 37 | 0 | 0 |
| models | 55 | 55 | 0 | 0 |
| pca | 42 | 42 | 0 | 0 |
| policy | 27 | 27 | 0 | 0 |
| posterior | 10 | 10 | 0 | 0 |
| readme | 7 | 7 | 0 | 0 |
| release | 9 | 9 | 0 | 0 |
| report | 7 | 7 | 0 | 0 |
| reporting | 19 | 19 | 0 | 0 |
| repository | 3 | 3 | 0 | 0 |
| reproduce | 14 | 14 | 0 | 0 |
| review | 12 | 12 | 0 | 0 |
| trial | 27 | 27 | 0 | 0 |
| weekly | 27 | 27 | 0 | 0 |
| workspace | 13 | 13 | 0 | 0 |
| **All** | **535** | **535** | **0** | **0** |

## Public copy without private files, Windows

Run on 2026-12-25 with R version 4.5.1 (2025-06-13 ucrt) on Windows 11 x64 (build 26300).

| Part | Tests | Passed | Failed | Skipped |
|---|---|---|---|---|
| app_pages | 16 | 16 | 0 | 0 |
| assets | 6 | 6 | 0 | 0 |
| bayesian_checks | 24 | 22 | 0 | 2 |
| bayesian_results | 14 | 0 | 0 | 14 |
| checks | 9 | 9 | 0 | 0 |
| comparison | 12 | 11 | 0 | 1 |
| dashboard | 28 | 24 | 0 | 4 |
| decisions | 13 | 13 | 0 | 0 |
| deployment | 10 | 10 | 0 | 0 |
| exploration | 38 | 29 | 0 | 9 |
| foundation | 39 | 29 | 0 | 10 |
| groups | 16 | 15 | 0 | 1 |
| inference | 37 | 26 | 0 | 11 |
| models | 55 | 35 | 0 | 20 |
| pca | 42 | 28 | 0 | 14 |
| policy | 27 | 18 | 0 | 9 |
| posterior | 10 | 10 | 0 | 0 |
| readme | 7 | 7 | 0 | 0 |
| release | 9 | 9 | 0 | 0 |
| report | 7 | 7 | 0 | 0 |
| reporting | 19 | 19 | 0 | 0 |
| repository | 3 | 3 | 0 | 0 |
| reproduce | 14 | 14 | 0 | 0 |
| review | 12 | 12 | 0 | 0 |
| trial | 27 | 19 | 0 | 8 |
| weekly | 27 | 26 | 0 | 1 |
| workspace | 13 | 13 | 0 | 0 |
| **All** | **534** | **430** | **0** | **104** |

## Fresh Git clone without private files, Linux (Ubuntu 24.04 in Docker)

This run belongs to Phase 11. The tests of the README, the research report, the portfolio assets, the package for a web host and the Git repository came later. They first ran on Linux in the workflow on GitHub.

Run on 2026-12-25 with R version 4.5.1 (2025-06-13) on Ubuntu 24.04.3 LTS.

| Part | Tests | Passed | Failed | Skipped |
|---|---|---|---|---|
| app_pages | 16 | 16 | 0 | 0 |
| bayesian_checks | 24 | 22 | 0 | 2 |
| bayesian_results | 14 | 0 | 0 | 14 |
| checks | 9 | 9 | 0 | 0 |
| comparison | 12 | 11 | 0 | 1 |
| dashboard | 28 | 24 | 0 | 4 |
| decisions | 13 | 13 | 0 | 0 |
| exploration | 38 | 29 | 0 | 9 |
| foundation | 39 | 29 | 0 | 10 |
| groups | 16 | 15 | 0 | 1 |
| inference | 37 | 26 | 0 | 11 |
| models | 55 | 35 | 0 | 20 |
| pca | 42 | 28 | 0 | 14 |
| policy | 27 | 18 | 0 | 9 |
| posterior | 10 | 10 | 0 | 0 |
| release | 9 | 9 | 0 | 0 |
| reporting | 19 | 19 | 0 | 0 |
| reproduce | 14 | 14 | 0 | 0 |
| review | 12 | 12 | 0 | 0 |
| trial | 27 | 19 | 0 | 8 |
| weekly | 27 | 26 | 0 | 1 |
| workspace | 13 | 13 | 0 | 0 |
| **All** | **501** | **397** | **0** | **104** |

Skipped tests need the raw data or other files that are kept on one computer.
