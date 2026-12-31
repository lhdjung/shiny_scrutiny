# AGENTS.md: shiny_scrutiny

Guidance for AI agents working on this app. How to run it is in `README.md`.

## Purpose

A graphical interface to the R package
[scrutiny](https://github.com/lhdjung/scrutiny). Users upload a CSV or TSV file, choose
columns, and test all rows with GRIM, GRIMMER or DEBIT, or look for duplicates.

The [INSPECT-SR Consistency Tester](https://github.com/lhdjung/inspect-sr-means-variances)
is the sister app. It is for a few values that are typed in, and it is meant to be easy
and simple. Features for many rows or for experts belong here.

## No fixed-bug archaeology

Describe how things are and why, never how they used to be broken. This applies to
this file, code comments, test names, the README and the app itself.

- Don't list fixed bugs, earlier wrong versions, or who found what and when. Git has
  the history.
- If a fixed bug taught something that still matters, write down the rule and its
  reason, without the story.
- A regression test states the behavior it protects.
- Only `NEWS.md` looks back, and it compares with the last deployed version.
- Remove entries from this file once they no longer apply.

## Principles

- **A false flag is the worst error.** An "Inconsistent" can cast doubt on honest
  authors. If a report has several plausible readings, accept it if one fits.
- **"Uninformative" is categorical.** A test is uninformative if and only if it can't
  fail with this sample size, these items and these decimal places. Never use pass
  rates, thresholds or words like "weak". The result stays consistent, but
  inconsistency rates only cover informative cases.
- **Don't guess.** The app asks for the decimal mark if a value like `1,200` or `4,10`
  has two readings. Characters with only one reading, like a raised decimal point, are
  converted. Soft hyphens are left in, because some PDFs use them as minus signs.
- **Nothing disappears silently.** Rows that can't be tested are left out, counted and
  named, along with the reason. One bad row must not stop the others.
- **Results can be traced back.** Case numbers are the row numbers of the upload, and
  downloads record the settings and versions.

## What belongs where

| Task | Package |
|---|---|
| GRIM, GRIMMER, DEBIT, explanations, sequences, plots | [scrutiny](https://github.com/lhdjung/scrutiny) |
| Limits of the mean and SD, given minimum and maximum | [strait](https://github.com/ianhussey/strait) |
| Reading files, display, wording | this app |

Don't write new statistical code here if it belongs in one of these packages. Open an
issue there instead, if the user agrees.

- **strait** is not used yet. The plan is to switch once it is on CRAN and its results
  have a stable format. Until then, keep `check_bounds()` and `whole_number_sd_max()`
  correct, but don't extend them. The switch needs
  [#39](https://github.com/ianhussey/strait/issues/39) (false flags if the limits have
  decimals), [#40](https://github.com/ianhussey/strait/issues/40) (population SDs and
  standard errors) and [#41](https://github.com/ianhussey/strait/issues/41) (one invalid
  row stops all others).
- **scrutiny** could replace `fits_textbook_se()`
  ([#97](https://github.com/lhdjung/scrutiny/issues/97)) and `grimmer_uninformative()`
  ([#98](https://github.com/lhdjung/scrutiny/issues/98)).

Known gaps:

- A mean and an SD can pass GRIMMER and the bounds separately although no data have
  both, such as 1.3 and 0.9 with N = 9 on a 1-5 scale. `strait::brimmest()` tests them
  together.
- GRIM and GRIMMER plots show a raw error if the means have no decimal places.
- If scrutiny refuses thousands of rows, finding the reasons takes minutes; see
  `why_refused()`.

## Statistical facts that are easy to get wrong

- Decimal places are part of the data: 4.1 and 4.10 are different reports. All columns
  are read as text, and the decimal places are counted there. A lost zero causes no
  error but makes the tests more permissive.
- Spreadsheets drop trailing zeros or pad with them. That is what "Reported decimal
  places" is for.
- GRIM and GRIMMER assume whole-number raw data. Correct means of continuous data would
  be flagged.
- GRIM with 2 decimal places is uninformative from N = 100 on, but also for some lower
  N, depending on the rounding method. Check such statements for every N, not for a
  sample of them.
- A large N doesn't make GRIMMER uninformative. If the mean and the sample SD both have
  decimals, it never is (with one item).
- For N below 5, `grimmer_uninformative()` always says no, although GRIMMER can be
  uninformative there. This errs on the safe side: only a label is missing.
- DEBIT is never uninformative, because an SD can always be too large.
- The SD of a percentage may be reported in percentage points (51.0) or as a proportion
  (0.51). Its standard error may come from the sample SD or from
  `sqrt(p * (1 - p) / N)`.
- The highest SD of whole numbers is often below the Bhatia-Davis bound, because the
  scores can't always be split between minimum and maximum in the right proportion.
- Many wrong SDs in GRIMMER also fit as population SDs, so a hint about these is only
  useful for DEBIT.

## Code

- `app.R` has the interface and the reactives, `scripts/functions.R` the helpers that
  work without Shiny.
- Force reactives before passing them to scrutiny. A `validate()` message that is
  evaluated within scrutiny shows up as a raw error.
- `audit()` refuses edited mapper output. Keep the original, and format or rename only
  the copy that is shown or downloaded.
- Floating-point tolerances must grow with the numbers. Avoid small differences between
  huge numbers. Test with large ranges, not just with rating scales.
- Uploads can have thousands of rows, so use vectorized code, and explain only the
  selected case.
- Some logic also exists in the sister app: `whole_number_sd_max()`,
  `grimmer_uninformative()`, the textbook standard error, the cleaning of numbers, and
  the byte-order mark that Excel needs in CSV files. If you change one, check the other
  app. With the same settings, both must give the same verdicts: run a few thousand
  random cases through both to compare.
- Users may upload downloads from either app. Both kinds must be read correctly.

## Tests

- `Rscript tests.R` takes about 3 minutes and must print "All checks passed." It writes
  `Rplots.pdf` into the working directory, so run it in a copy of the repo.
- Test the app through its reactives with `shiny::testServer()`, not just the helpers.
- Compare statistical code with brute force: enumerate the possible data sets, and don't
  reuse the app's own formulas for the expected result.
- Show that a check can fail: break the code on purpose and see whether the check
  catches it.

## Versions and Git

- Don't raise the version with commits. Between deployments, `app_version` in
  `scripts/functions.R` is the last deployed version plus `.9000`, and all changes go
  into one "in development" entry in `NEWS.md`. Leave out bugs that existed only between
  deployments.
- Commit, push or deploy only if the user asks. Stage files by name, never with
  `git add -A` or `git add .`.
- Never delete or commit the CSV files in the root folder, even though the app doesn't
  use them. Other untracked files are untracked on purpose, too.
