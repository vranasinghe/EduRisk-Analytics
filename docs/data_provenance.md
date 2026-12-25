# Where the data come from

## Facts checked on 25 December 2026

| Question | Finding | How it was checked |
|---|---|---|
| Source | [Kaggle dataset](https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset) by Mobeen Fatima, first and only version, 19 August 2026 | Kaggle's public dataset information |
| Licence of the data | CC BY-NC-SA 4.0 | Same |
| Same file? | Same name, same size (25,749,462 bytes), same number of rows and columns | Same, compared with the local file |
| Same content? | **Not proven.** Kaggle gives no hash of the CSV file, and no new copy was downloaded for comparison | |
| Program that made the data | [Generator on GitHub](https://github.com/MobeenFatimaa/Student-Exam-Performance-Academic-Success-Dataset-Generator), MIT licence, random seed 42 | Repository and its code were read, not run |
| Real student data inside? | None found. The program reads no input file | Code of `generate_dataset.py` |

The MIT licence covers the program. The data have their own, stricter licence, and this project follows that one.

## The file used here

`data/raw/student_exam_performance.csv`, SHA-256 `59194c1ecab01b34fa2486e40b9b764a09a7f3763d4886552332856b2d94598d`. The code checks its MD5 hash in [config/input_hashes.csv](../config/input_hashes.csv) before each run and refuses any other file. The date of the original download was not written down.

## What the project does with it

1. Checks columns, types, ranges and categories. A wrong value stops the run; nothing is dropped silently.
2. Keeps the 40,248 undergraduate records. Missing values stay missing.
3. Splits them into training, validation and test records with a fixed seed.

Results of the checks are in `outputs/data_quality`. The limits of the data are in the [data card](data_card.md).

## Rules inside the data

Pass means a mark of 50 or more. Grades use 85, 75, 65 and 50 marks; performance bands use 80 and 60. The number of questions answered belongs to the exam itself, so it is never used to predict the result. Limits such as 10 to 100 for time management come from the generator, not from real universities.
