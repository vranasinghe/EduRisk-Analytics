# Privacy check

Date: 25 December 2026, repeated on 26 December 2026 before the first public version. Result: **no private detail was found in the public files.**

## What was searched

Every public file, including the parts one cannot see at first sight:

| Kind | How |
|---|---|
| Text, code, tables | Full text |
| Saved R files | Unpacked, then full text |
| 52 PDF files | Text and hidden properties |
| 52 pictures | Text recognition on this computer, and hidden properties |

Searched for: student registration numbers, names, email addresses, the group code, the university's name, names of computer users and folders, passwords and keys, and words from private letters. The list of names is kept in the private folder.

To be sure that the search works, false details were planted in a text file, a saved R file and a picture. All were found.

## Results

| Item | Found in public files | Note |
|---|---|---|
| Student registration numbers | 0 | |
| Names of group members | 0 | One name was found in the hidden properties of the original slides, which are not part of this folder |
| Private email addresses | 0 | `renv.lock` holds public addresses of package authors |
| Letters to or from other people | 0 | |
| University and group codes | 0 | |
| Computer user names and folders | 0 | |
| Passwords, keys, private links | 0 | |

Student numbers such as `STU_000001` belong to synthetic records, not to people. The dataset author's name is public and must be shown, because the licence asks for credit.

No page claims that an outside expert checked the work.

## How it stays clean

- `tests/test-workspace.R` searches all public text, tables and saved R files each time the tests run.
- `tests/test-release.R` checks the data notice, the list of files with student records and the permissions.
- PDF files and pictures were searched by hand-run tools. This was done again before the first Git commit, and must be repeated whenever charts, screenshots or reports are added.
- `scripts/check_repository.R` searches every saved version in the Git history, not only the latest files.

## Permissions

Six questions had to be answered before publishing. The owner reported all answers on 26 December 2026, and [config/publication_blockers.csv](../config/publication_blockers.csv) lists them:

- All four group members and the module agree that this version is published.
- The original is described as joint work of four students, without names.
- The code is under the MIT licence, and texts and results are under CC BY-NC-SA 4.0: [licences.md](licences.md).
- The 11 files in [files_with_records.csv](../data/files_with_records.csv) are shared under CC BY-NC-SA 4.0, only for non-commercial use. The licence of the data permits this with credit. This is a careful reading, not legal advice.
- The statement about AI help in [contributions.md](contributions.md) is correct and allowed.
