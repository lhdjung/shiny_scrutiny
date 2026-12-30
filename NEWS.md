# Changelog

Downloads of test results record the app version in `scrutiny_app_version`.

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

## 0.4.3

- The app asks for the decimal mark if the tested columns don't show it.

## 0.4.2

- The decimal mark is taken from the means and SDs, not from any column.
- Untestable value sets don't count as hits in dispersed sequences.

## 0.4.1

- Sample sizes stored as text, like `25.0`, are tested.

## 0.4.0

- Sample sizes with a floating-point artefact are rounded, not truncated.
- GRIMMER rows with a sample too large to test are no longer shown as passes.
- Columns are chosen from dropdowns, and decimal commas are read outside of semicolon files.
