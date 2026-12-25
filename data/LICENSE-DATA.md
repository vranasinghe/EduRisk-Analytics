# Licence of the data

The data come from:

- **Title:** Student Exam Performance & Success Dataset
- **Author:** Mobeen Fatima
- **Source:** https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset (version 1)
- **Licence:** [Creative Commons Attribution-NonCommercial-ShareAlike 4.0 International](https://creativecommons.org/licenses/by-nc-sa/4.0/) (CC BY-NC-SA 4.0)

The author provides the data as they are, without warranty, and has not reviewed or approved this project.

## What this covers

The files in [files_with_records.csv](files_with_records.csv) hold student records or student numbers from this dataset. They are shared under the same licence, CC BY-NC-SA 4.0:

- **Give credit** and keep this notice.
- They are **not for commercial** use.
- If you share a changed version, use the same licence.

The raw CSV file is not included. [README.md](README.md) says how to get it.

This notice does not cover the code, reports and texts of this project. See [docs/licences.md](../docs/licences.md) for those.

## What was changed

- Only the 40,248 records with education level "Undergraduate" are used.
- Empty category cells are marked as missing. No value was filled in, except inside models.
- The app file leaves out the student number, the education level and four other columns, and keeps 36 inputs, the mark and the pass or fail result.
- Predictions, a split into training, validation and test records, and model results were added.
