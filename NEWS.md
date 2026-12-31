# Changelog

Downloads record the app version in `scrutiny_app_version`. Those from 0.3.0 or earlier don't.

## 0.4.0 (in development)

Compared with 0.3.0, the last deployed version.

### Tests

- New setting "SD reported as" for GRIMMER and DEBIT: sample SD (the default, as before), population SD, either, or standard error.
- Optional minimum and maximum columns. GRIM and GRIMMER then also check whether means and SDs are possible within these bounds, in a new "Bounds" column. The summary counts such cases.
- DEBIT tests percentages, with SDs in percentage points or as proportions.
- As a standard error, DEBIT also accepts the textbook formula for proportions, sqrt(p * (1 - p) / N).
- A note says how many SDs that fail DEBIT as sample SDs would fit as population SDs.
- Percentages below 0 or above 100 are refused, and so are their SDs in DEBIT. Before, `145.5` could be shown as consistent.
- A test is called uninformative if it can't fail, whatever the reported values. For example, GRIM is uninformative for means with two decimal places if N is 100 or more. Such cases are shown as "Consistent (uninformative)". GRIM called them "Not testable (sample too large)" before, and GRIMMER didn't point them out.
- Inconsistency rates only cover informative cases. In dispersed sequences, uninformative ones don't count as hits.
- "Restore decimal zeros" is now "Reported decimal places". It also drops zeros beyond that number, which spreadsheets may add: with 2, `1.710` is tested as 1.71. Before, it was tested at three decimal places, which flagged correct values. A note appears if most values end in zero.
- Rows with numbers too large for a test are left out and named, along with the reason. Before, one of them stopped the whole test.
- Sample sizes with a floating-point artefact, like `28.999999999999996`, are rounded, not truncated.
- The app says that its tests assume whole-number data.

### Reading data

- Columns are chosen from dropdowns, not typed in.
- Decimal commas are read in all files, not just in semicolon-separated ones. The app doesn't guess the decimal mark: values like `1,200`, `1.200`, or `4,10` need a choice on the "Data upload" page. Values with both marks, like `1,234.5`, don't.
- Numbers with a raised decimal point (`5·23`), a typographic minus sign, or a Unicode hyphen are read. A raised point is never taken for a thousands separator.
- Invisible characters around numbers, such as non-breaking spaces, are ignored. Before, they stopped the test.
- Files with dates are read. Before, they stopped with an error.
- Accented letters from files in a Windows encoding are shown correctly, and commas within a column name no longer break semicolon- or tab-separated files.
- An upload resets the settings about the last file.
- A note appears if a file from the INSPECT-SR Consistency Tester has rows of a type that the chosen test is not meant for, such as "Any mean".

### Results and downloads

- Select a row in "Results by case" to see why it is consistent or inconsistent.
- Case numbers are the row numbers of the upload.
- Downloads record the settings, in columns that start with `test_`, and the versions of the app and of scrutiny.
- Uninformative cases are `TRUE` in `consistency` instead of `NA`, and `TRUE` in the new column `uninformative`.
- Names of columns in the summary that only cover informative cases say so: `testable_cases` is now `informative_cases`, and `inconsistency_rate` is `inconsistency_rate_informative_cases`.
- Uploaded columns are kept even if they are named like a result, such as `consistency` or `reason`.
- A download can be uploaded and tested again. Its earlier results are replaced.
- Excel on Windows shows accented letters in downloads correctly.
