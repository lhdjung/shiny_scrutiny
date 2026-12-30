# Changelog

Downloads of test results record the app version in `scrutiny_app_version`. In 0.4.0 and 0.4.1, the column was called `app_version`. Earlier downloads have none.

## 0.5.1

- "Restore decimal zeros" is now "Reported decimal places". It also drops zeros beyond that number, which spreadsheets may add: with 2, `1.710` is tested as 1.71. Before, it was tested at three decimal places, which flagged correct values. A note appears if most values end in zero.
- Means and SDs that the app tested are read without asking if the download is uploaded again.
- Values with both marks, like `1,234.5` or `1.234,5`, are read without asking.
- The "Data upload" page says how the chosen decimal mark reads values like `3.456`.
- An uploaded `consistency` column is kept unless it is from an earlier test. So are other columns named like results.
- The summary of dispersed sequences shows means and SDs as tested, such as `4.10` instead of `4.1`.
- DEBIT's summary has the number of testable cases.
- Downloads: new columns `test_decimal_mark`, `test_items_averaged`, `test_decimal_places_mean`, `test_decimal_places_sd`, and, for dispersed sequences, `test_dispersion`. Those of duplicate analysis have `test_decimal_mark`.

## 0.5.0

- Strings are only read as numbers if there is no doubt which number they denote. The app no longer detects the decimal mark: values like `1,200`, `1.200`, or `4,10` need a choice on the "Data upload" page. Before, other values or the column separator could settle it.
- Values that don't fit the chosen decimal mark are refused by the tests and left as text elsewhere, with a note. `3,12` was read as 3.12 even with a decimal point.
- `5'11` is no longer read as 511. Dates, times, and `T` / `F` stay as uploaded.
- Duplicate analysis finds numbers in columns that also contain text.
- An upload also resets "Mean or percentage?".
- An items column only stops the tests that use it.
- Testing a downloaded file again doesn't pile up columns from the earlier test.

## 0.4.4

- Inconsistency rates only cover testable cases.
- An upload resets the decimal mark, restored zeros, and items per score.
- Downloads: the names of the columns with inconsistency rates now end in `_testable_cases`.

## 0.4.3

- The app asks for the decimal mark if the tested columns don't show it.

## 0.4.2

- The decimal mark is taken from the means and SDs, not from any column.
- Untestable value sets don't count as hits in dispersed sequences.
- Downloads: `data_type` is now `test_data_type`, and `app_version` is `scrutiny_app_version`.

## 0.4.1

- Sample sizes stored as text, like `25.0`, are tested.
- Downloads: `rounding` is now `test_rounding`.

## 0.4.0

- Sample sizes with a floating-point artefact are rounded, not truncated.
- GRIMMER rows with a sample too large to test are no longer shown as passes.
- Columns are chosen from dropdowns, and decimal commas are read outside of semicolon files.
