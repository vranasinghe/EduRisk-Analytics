# Data card

| | |
|---|---|
| Name | Student Exam Performance & Success Dataset, version 1 |
| Author | Mobeen Fatima |
| Source | [Kaggle](https://www.kaggle.com/datasets/mobeenfatimah/student-exam-performance-and-success-dataset) |
| Licence | [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/); see [data/LICENSE-DATA.md](../data/LICENSE-DATA.md) |
| Size | 100,000 records, 44 columns, 25,749,462 bytes |
| Kind | **Synthetic.** One record per student, no dates |
| Used here | 40,248 undergraduate records |
| Result to predict | Exam mark (0 to 100) and pass or fail (pass from 50 marks) |
| Fails | 9,053 of 40,248 (22.5%) |

## How the data were made

A Python program drew every value with a random number generator and then calculated the marks with a formula. The program reads no other data. The dataset page calls the data "semi-synthetic", but the published program shows no real student records.

## Columns

Background, earlier results, study habits, sleep and stress, access to technology, and the exam itself. [DATA_DICTIONARY.md](DATA_DICTIONARY.md) explains all 44.

Six columns have missing values. The program removed them on purpose, at random. No record was dropped because of that.

## Good uses

- Practising and showing statistical methods.
- Discussing how alert limits and costs work.

## Not for

- Decisions about real students.
- Claims about cause and effect, or about what support would achieve.
- Claims about fairness between real groups. The [group check](../reports/responsible_use.md) describes the model on made-up records only.
- Commercial use. The licence does not allow it.

## Known limits

- The links between inputs and marks were written into the program. A model that finds them again proves little about real students.
- Values are cut off at fixed limits. For example, 70% of the undergraduate records have the highest stress level, 10.
- 23,092 undergraduates (57%) are 14 to 17 years old, which is not realistic.
- No column says when a value was known, so use before an exam is not proven.
- All records were explored before the test set was split off. The test is internal, not independent.

## Privacy

No real person is described. Student numbers such as `STU_000001` were made by the program.
