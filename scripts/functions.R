# General helpers ---------------------------------------------------------

# Shown in the title and recorded in downloads. The last deployed version plus
# .9000 while in development. Only a deployment gets a new number; until then,
# changes go into one "in development" entry in NEWS.md.
app_version <- "0.3.0.9000"

# Consistency testing -----------------------------------------------------

select_rounding_method <- function(rounding) {
  switch(
    rounding,
    "Up or down" = "up_or_down",
    "Up" = "up",
    "Down" = "down",
    "Ceiling or floor" = "ceiling_or_floor",
    "Ceiling" = "ceiling",
    "Floor" = "floor",
    "Truncate" = "trunc",
    "Anti-truncate" = "anti_trunc"
  )
}

plot_test_results <- function(df, name_test, size_text) {
  if (any(name_test == c("GRIM", "GRIMMER"))) {
    suppressWarnings(
      grim_plot_grid(df) + theme(text = element_text(size = size_text))
    )
  } else if (name_test == "DEBIT") {
    suppressWarnings(
      debit_plot(df) +
        theme_minimal(base_size = size_text) +
        theme(aspect.ratio = 1)
    )
  } else {
    stop(paste("No visualization defined for", name_test))
  }
}

# Display labels for result columns, by name after title-casing. A column that
# scrutiny adds or drops upstream then keeps its raw name instead of silently
# taking the label of a different column.
result_labels <- function(percent) {
  mean_label <- if (isTRUE(percent)) "Percentage" else "Mean"
  labels <- c(
    X = mean_label,
    Sd = "SD",
    Items_averaged = "Items averaged",
    Digits_x = paste0("Decimal places (", tolower(mean_label), ")"),
    Digits_sd = "Decimal places (SD)",
    Exp_incon = paste0(
      "Expected inconsistency rate for random ",
      tolower(mean_label),
      "s"
    ),
    Diff_var = "Step difference to reported",
    Var = "Variable"
  )
  set_names(names(labels), labels)
}

# The app only tests whole-number data, so `data_type` is "integer" throughout
# and not worth a column on screen. Downloads record it with the settings.
# `case` is the row number in the upload. Names are made unique because the
# user's other columns can clash with a label, such as "N" with `n`.
rename_after_testing <- function(df, percent, case = NULL) {
  df$data_type <- NULL
  # Uploaded ones are worth keeping. They were set aside before testing.
  is_own <- names(df) %in% paste0(".", c(columns_of_test, columns_of_app))
  names(df)[is_own] <- str_remove(names(df)[is_own], "^\\.")
  if (!is.null(case)) {
    df <- as_tibble(c(list(case = case), as.list(df)), .name_repair = "minimal")
  }
  labels <- result_labels(percent)
  names_new <- str_to_title(names(df))
  is_labelled <- names_new %in% labels
  names_new[is_labelled] <- names(labels)[match(names_new[is_labelled], labels)]
  names(df) <- make.unique(names_new)
  df
}

rename_after_testing_seq <- function(df, percent) {
  df <- rename_after_testing(df, percent)
  df$Variable <- unname(c(
    x = if (isTRUE(percent)) "Percentage" else "Mean",
    sd = "SD",
    n = "N"
  )[df$Variable])
  df
}

rename_after_audit <- function(df, percent) {
  values <- if (isTRUE(percent)) "percentages" else "means"
  cols <- c(
    "All cases" = "all_cases",
    "Informative cases" = "testable_cases",
    "Inconsistent cases" = "incon_cases",
    "Inconsistency rate (informative cases)" = "emp_incon",
    "Failed GRIM" = "fail_grim",
    "Failed GRIMMER (test 1)" = "fail_test1",
    "Failed GRIMMER (test 3)" = "fail_test3",
    "Cases checked against bounds" = "bounds_cases",
    "Cases out of bounds" = "out_of_bounds",
    "Distinct sample sizes" = "distinct_n",
    "Rows excluded (missing values)" = "excluded_rows",
    "Rows excluded (could not be tested)" = "refused_rows"
  )
  cols[paste0(
    "Expected inconsistency rate for random ",
    values,
    " (informative cases)"
  )] <- "exp_incon"
  cols["Inconsistency rate / expected rate"] <- "ratio"
  cols[paste("Mean of", values)] <- "mean_x"
  # DEBIT's SDs may be on two scales, so their mean is on one.
  cols[paste0(
    "Mean of SDs",
    if (isTRUE(percent)) " (percentage points)"
  )] <- "mean_sd"
  rename(df, any_of(cols))
}

# For GRIM on percentages, "Mean" becomes "Percentage", as in the tables above.
rename_after_audit_seq <- function(df, percent = FALSE) {
  df$data_type <- NULL
  vars <- c(
    x = if (isTRUE(percent)) "Percentage" else "Mean",
    sd = "SD",
    n = "N"
  )
  labels <- c(
    case = "Case",
    vars,
    items_averaged = "Items averaged",
    consistency = "Consistency",
    hits_total = "Total number of hits"
  )
  for (v in names(vars)) {
    least <- paste("Least step difference in", vars[[v]])
    labels[paste0(
      c("hits_", "diff_", "diff_", "diff_"),
      v,
      c("", "", "_up", "_down")
    )] <-
      c(
        paste("Hits for", vars[[v]]),
        least,
        paste(least, c("(upward)", "(downward)"))
      )
  }
  rename(df, any_of(set_names(names(labels), labels)))
}


# Duplicate analysis ------------------------------------------------------

rename_duplicate_count_df <- function(df) {
  df |>
    set_names(c(
      "Value",
      "Frequency",
      "Locations",
      "Number of locations"
    ))
}

special_colnames_count_colpair <- c(
  "Duplicate count (values in both columns)",
  "Total number of column-1 values",
  "Total number of column-2 values",
  "Proportion of column-1 values also in column 2",
  "Proportion of column-2 values also in column 1"
)

rename_duplicate_count_colpair_df <- function(df) {
  df |>
    set_names(c(
      "Original column 1",
      "Original column 2",
      special_colnames_count_colpair
    ))
}

rename_duplicate_summary <- function(df, function_ending) {
  df$term <- switch(
    function_ending,
    "count" = c("Frequency", "Number of locations"),
    "count_colpair" = special_colnames_count_colpair,
    "tally" = c(head(df$term, -1L), "Total")
  )

  df |>
    set_names(c(
      "Term",
      "Mean",
      "SD",
      "Median",
      "Minimum",
      "Maximum",
      "Number of missing values",
      "Proportion of missing values"
    ))
}


# UI helpers --------------------------------------------------------------

# The app can't tell what kind of data a mean summarizes, so the user must know.
text_whole_numbers <- paste(
  "The consistency tests assume that the raw data are whole numbers, such as",
  "counts, ratings, or age in years. Leave out means of continuous",
  "measurements, such as weight or reaction time: these would be flagged as",
  "inconsistent even if they are correct."
)

# A plain <select> because, unlike selectize, it lets the user go back to "".
select_column <- function(id, label) {
  selectInput(id, label, c("Upload data first" = ""), selectize = FALSE)
}

# Help sits on an icon in the header rather than on the whole card, where it
# popped up over the table whenever the pointer was on it. A button, so that it
# can be reached by keyboard and by tapping.
card_header_help <- function(title, help) {
  card_header(
    title,
    tooltip(
      tags$button(
        type = "button",
        class = "btn btn-link p-0 ms-1 align-baseline",
        `aria-label` = paste("About:", title),
        "\u24d8"
      ),
      help
    )
  )
}

# On screen, a verdict reads better as a word than as TRUE / FALSE. Downloads
# keep the logical column for analysis.
label_consistency <- function(df) {
  df$Consistency <- if_else(
    df$Consistency,
    "Consistent",
    "Inconsistent",
    missing = "Undecidable"
  )
  # The summary of dispersed sequences has no such column.
  df$Consistency[df[["Uninformative"]] %in% TRUE] <- "Consistent (uninformative)"
  df$Uninformative <- NULL
  df
}

# Tests all rows of `input`, which is test_input() or a part of it. `textbook` says
# which standard errors only pass by the textbook formula. NULL if it wasn't tried.
test_rows <- function(input, name_test, percent, sd_meaning, rounding) {
  if (name_test == "DEBIT" && percent) {
    input <- as_proportions(input, rounding, sd_meaning)
  }
  out <- switch(
    name_test,
    "GRIM" = grim_map(
      input$df,
      digits_x = input$digits_x,
      data_type = "integer",
      x_meaning = if (percent) "percentage" else "mean",
      rounding = rounding
    ),
    "GRIMMER" = grimmer_map(
      input$df,
      digits_x = input$digits_x,
      digits_sd = input$digits_sd,
      data_type = "integer",
      sd_meaning = sd_meaning,
      rounding = rounding
    ),
    "DEBIT" = debit_map(
      input$df,
      digits_x = input$digits_x,
      digits_sd = input$digits_sd,
      data_type = "integer",
      sd_meaning = sd_meaning,
      rounding = rounding
    )
  )
  textbook <- if (name_test == "DEBIT" && sd_meaning == "se") {
    fits_textbook_se(out, rounding)
  }
  if (!is.null(textbook)) {
    out$consistency <- out$consistency | textbook
  }
  list(
    input = input,
    out = out,
    textbook = textbook,
    uninformative = is_uninformative(out, sd_meaning, rounding)
  )
}

input_rows <- function(input, rows) {
  lapply(input, \(x) if (is.data.frame(x)) x[rows, ] else x[rows])
}

# Applies `test` to all `rows` that scrutiny doesn't refuse. It refuses, for example,
# numbers that are too large for an exact test, and a single one would stop the test
# of all others. `result` is NULL if none is left.
test_accepted <- function(rows, test) {
  result <- tryCatch(test(rows), error = \(e) NULL)
  refused <- tibble(row = integer(0L), reason = character(0L))
  if (is.null(result)) {
    refused <- tibble(row = rows, reason = why_refused(rows, test))
    refused <- filter(refused, !is.na(reason))
    accepted <- setdiff(rows, refused$row)
    result <- if (length(accepted) > 0L) test(accepted)
  }
  list(result = result, refused = refused)
}

# The first line of scrutiny's error for each row, or NA if there is none. The error
# for many rows only names the first one, so those are tried in smaller groups.
# ponytail: each error takes about 0.04 s, so thousands of refused rows take minutes.
why_refused <- function(rows, test) {
  reason <- tryCatch(
    {
      test(rows)
      NA_character_
    },
    error = \(e) str_extract(conditionMessage(e), "^.*")
  )
  if (is.na(reason) || length(rows) == 1L) {
    return(rep(reason, length(rows)))
  }
  size <- if (length(rows) > 50L) 50L else 1L
  groups <- split(rows, (seq_along(rows) - 1L) %/% size)
  unlist(lapply(groups, why_refused, test), use.names = FALSE)
}

# For a message, such as "case 3, 7 (n is too large for GRIMMER)"
name_refused <- function(case, reason) {
  cases <- vapply(split(case, reason), FUN.VALUE = "", \(case) {
    toString(c(head(case, 10L), if (length(case) > 10L) "..."))
  })
  reasons <- str_remove_all(names(cases), "`|\\.$")
  paste0("case ", cases, " (", reasons, ")", collapse = ", ")
}

refused_seq_message <- function(refused) {
  paste0(
    "There are no dispersed sequences for ",
    name_refused(refused$case, refused$reason),
    "."
  )
}

# A test is uninformative for a row if and only if it can't fail: everything with
# this sample size, these items, and these decimal places would pass. DEBIT never
# is, because an SD can always be too large.
is_uninformative <- function(df, sd_meaning, rounding) {
  # GRIM: the share of means that fail
  if ("exp_incon" %in% names(df)) {
    return(df$exp_incon %in% 0)
  }
  if (!all(c("items_averaged", "digits_sd") %in% names(df))) {
    return(rep(FALSE, nrow(df)))
  }
  key <- paste(df$n, df$items_averaged, df$digits_x, df$digits_sd)
  once <- df[!duplicated(key), ]
  out <- grimmer_uninformative(
    once$n,
    once$items_averaged,
    once$digits_x,
    once$digits_sd,
    sd_meaning,
    rounding
  )
  # A negative SD fails even there.
  out[match(key, unique(key))] & !df$consistency %in% FALSE
}

# Can no mean and no SD with these decimal places fail GRIMMER? Found by testing them.
# Whole steps in the mean change nothing, so one from 0 to 1 is enough. An SD of
# more than `last` steps in its last decimal place always passes if 0 does: its
# rounding range, narrowest if SDs are rounded up, then spans two consecutive sums
# of squares of the right parity (`unit` is the sum of squares at one step). Below
# n = 5, not all of these sums are possible, so this would prove nothing.
grimmer_uninformative <- function(
  n,
  items,
  digits_x,
  digits_sd,
  sd_meaning,
  rounding
) {
  # As a double, because (n - 1) * n exceeds the integer range from n = 46342 on.
  n <- as.numeric(n)
  per_var <- switch(
    sd_meaning,
    sd_sample = n - 1,
    sd_pop = n,
    sd_sample_or_pop = n,
    se = (n - 1) * n
  )
  unit <- per_var * items^2 / 100^digits_sd
  last <- pmin(ceiling(1 / unit) + 1, 15)
  passes <- function(i, x, sd) {
    out <- grimmer_map(
      tibble(
        x = x / 10^digits_x[i],
        sd = sd / 10^digits_sd[i],
        n = n[i],
        items_averaged = items[i]
      ),
      digits_x = digits_x[i],
      digits_sd = digits_sd[i],
      data_type = "integer",
      sd_meaning = sd_meaning,
      rounding = rounding
    )
    out$consistency %in% TRUE
  }
  # Below half of 10^digits_x, some means are impossible with any rounding method.
  # This also keeps the search small: means with 5 decimal places, where it would
  # take a minute, need n * items >= 50,000.
  rows <- which(n >= 5 & 2 * n * items >= 10^digits_x)
  # Most others are settled by an SD of 0 with one of the hardest means for it.
  if (length(rows) > 0L) {
    rows <- rows[passes(rows, ceiling(10^digits_x[rows] / 2 / items[rows]), 0)]
  }
  all_pass <- vapply(rows, FUN.VALUE = TRUE, \(i) {
    grid <- expand.grid(x = seq_len(10^digits_x[i]), sd = 0:last[i])
    all(passes(rep(i, nrow(grid)), grid$x, grid$sd))
  })
  seq_along(n) %in% rows[all_pass]
}

# Largest possible sample SD of n scores, each the mean of `items` whole numbers
# in [mn, mx], if the mean of the scores lies in [lo, hi]. This is below the
# Bhatia–Davis bound unless every score can sit at mn or mx: five whole numbers
# from 1 to 5 with mean 3 reach 2.00, not 2.24. Inf if it can't be worked out.
whole_number_sd_max <- function(lo, hi, mn, mx, n, items) {
  # In steps of 1 / items above mn, each score is a whole number from 0 to `w`,
  # and the scores add up to a whole number from `from` to `to`. `eps` absorbs
  # floating-point error, which grows with the numbers.
  w <- (mx - mn) * items
  eps <- 1e-6 + 1e-15 * (abs(mn) + abs(mx)) * items * n
  from <- ceiling((lo - mn) * items * n - eps)
  to <- floor((hi - mn) * items * n + eps)
  # For a given sum, the SD is largest with as many scores as possible at `w`,
  # one taking what is left, and all others at 0. Turning the scale around doesn't
  # change the SD. Without this, a mean close to a large maximum would give a small
  # difference between two huge, inexact numbers.
  sum_sq_dev <- function(total) {
    small <- pmin(total, n * w - total)
    dev <- small %/% w * w^2 + (small %% w)^2 - small^2 / n
    if_else(total >= from & total <= to, dev, 0)
  }
  # Between two multiples of `w`, this is lowest somewhere inside, so the best sum
  # is one of the ends or one of the multiples closest to the middle of the scale.
  mid <- pmin(pmax(n * w / 2, from), to)
  best <- pmax(
    sum_sq_dev(from),
    sum_sq_dev(to),
    sum_sq_dev(floor(mid / w) * w),
    sum_sq_dev(ceiling(mid / w) * w),
    0
  )
  is_known <- mn == round(mn) & mx == round(mx) & w >= 1 & from <= to
  if_else(is_known, sqrt(best / (n - 1)) / items, Inf)
}

# Can data from `mn` to `mx` have this mean and, for GRIMMER, this SD? Says "Passed"
# or why not. NA without a minimum and maximum; one alone only limits the mean.
# Reported values are rounded, so this only flags what nothing in their rounding
# ranges allows. `eps` absorbs floating-point error at the ends of these.
check_bounds <- function(df, mn, mx, rounding, sd_meaning) {
  eps <- sqrt(.Machine$double.eps)
  x <- roundwork::unround(df$x, rounding, digits = df$digits_x)
  lo <- pmax(x$lower, mn, na.rm = TRUE)
  hi <- pmin(x$upper, mx, na.rm = TRUE)
  out <- if_else(lo > hi + eps, "Mean out of bounds", "Passed")
  out[is.na(mn) & is.na(mx)] <- NA
  if (!"digits_sd" %in% names(df)) {
    return(out)
  }
  n <- as.numeric(df$n)
  # Bhatia–Davis upper bound on the variance for data in [mn, mx] with mean m:
  # (mx - m) * (m - mn), times n / (n - 1) for a sample. It is largest at the
  # middle of the scale, so take the possible mean closest to that.
  m <- pmin(pmax((mn + mx) / 2, lo), hi)
  sd_max <- pmin(
    sqrt(pmax((mx - m) * (m - mn), 0) * n / (n - 1)),
    whole_number_sd_max(lo, hi, mn, mx, n, df$items_averaged)
  )
  # That is a sample SD. If GRIMMER only passed the SD as a population SD, it must
  # be within bounds as one: it can't be a different kind of SD in each test.
  only_pop <- endsWith(df$reason, "(population SD)") %in% TRUE
  sd_max <- case_when(
    sd_meaning == "se" ~ sd_max / sqrt(n),
    sd_meaning == "sd_pop" | only_pop ~ sd_max * sqrt((n - 1) / n),
    .default = sd_max
  )
  sd_lower <- roundwork::unround(df$sd, rounding, digits = df$digits_sd)$lower
  too_high <- out %in% "Passed" & n >= 2 & (sd_lower > sd_max + eps) %in% TRUE
  out[too_high] <- "SD too high"
  out[too_high & only_pop] <- "SD too high as a population SD"
  out
}

# Which failed cases in `df`, from debit_map(), fit the textbook standard error of a
# proportion, sqrt(p * (1 - p) / n)? DEBIT itself only knows the slightly higher one
# of a sample SD. The proportion must be a count k divided by n.
fits_textbook_se <- function(df, rounding) {
  n <- as.numeric(df$n)
  x <- roundwork::unround(df$x, rounding, digits = df$digits_x)
  se <- roundwork::unround(df$sd, rounding, digits = df$digits_sd)
  # The counts from `from` to `to` give the reported proportion. `eps` absorbs
  # floating-point error at the ends, which may or may not belong to the range.
  eps <- 1e-6
  from <- if_else(
    x$incl_lower,
    ceiling(x$lower * n - eps),
    floor(x$lower * n + eps) + 1
  )
  to <- if_else(
    x$incl_upper,
    floor(x$upper * n + eps),
    ceiling(x$upper * n - eps) - 1
  )
  from <- pmax(from, 0)
  to <- pmin(to, n)
  fits <- function(k) {
    k <- pmin(pmax(k, from), to)
    value <- sqrt(k * (n - k) / n) / n
    eps <- 1e-12
    from <= to &
      value >= se$lower - if_else(se$incl_lower, eps, -eps) &
      value <= se$upper + if_else(se$incl_upper, eps, -eps)
  }
  # The standard error is highest at n / 2 and falls evenly on both sides. So if any
  # count fits, one of these does: the first on each side to reach the lower end of
  # the reported value's range, or a neighbor, or the closest one between `from` and
  # `to`. If none can reach it, n / 2 won't fit, either.
  first <- ceiling(
    n / 2 - sqrt(pmax(n^2 / 4 - pmax(se$lower, 0)^2 * n^3, 0))
  )
  any_fits <- lapply(-1:1, \(i) fits(first + i) | fits(n - first - i))
  Reduce(`|`, any_fits) %in% TRUE & df$consistency %in% FALSE
}

# DEBIT works on proportions: 45.5% is 0.455, with two more decimal places. The SD
# of a percentage may be reported on either scale, as 0.51 or 51.0. It is in
# percentage points if it is above 1 or has no decimals: read as proportions, "0"
# and "1" would cover almost every SD that yes/no data can have. Any other is a
# proportion unless it only fits in percentage points. `input` is test_input().
as_proportions <- function(input, rounding, sd_meaning) {
  digits_x <- input$digits_x + 2L
  digits_points <- input$digits_sd + 2L
  df <- input$df
  df$x <- round(df$x / 100, digits_x)
  points <- mutate(df, sd = round(sd / 100, digits_points))
  in_points <- input$digits_sd == 0L | df$sd > 1
  either <- which(!in_points)
  if (length(either) > 0L) {
    tested <- test_rows(
      list(
        df = points[either, c("x", "sd", "n")],
        digits_x = digits_x[either],
        digits_sd = digits_points[either]
      ),
      "DEBIT",
      percent = FALSE,
      sd_meaning,
      rounding
    )
    in_points[either] <- tested$out$consistency %in% TRUE
  }
  df$sd <- if_else(in_points, points$sd, df$sd)
  input$df <- df
  input$digits_x <- digits_x
  input$digits_sd <- if_else(in_points, digits_points, input$digits_sd)
  input$sd_in_points <- in_points
  input
}

# Back to percentages and SDs as reported, for display. `sd_in_points` is from
# as_proportions(), and NULL if that wasn't needed.
as_reported <- function(df, sd_in_points) {
  if (is.null(sd_in_points)) {
    return(df)
  }
  df$x <- df$x * 100
  df$digits_x <- df$digits_x - 2L
  df$sd <- df$sd * if_else(sd_in_points, 100, 1)
  df$digits_sd <- df$digits_sd - if_else(sd_in_points, 2L, 0L)
  df
}

# Why did a case pass or fail? In paragraphs. `tested` is from test_rows().
explain_case <- function(tested, row) {
  # scrutiny adds a column of this name.
  case <- tested$out[row, names(tested$out) != "explanation"]
  in_points <- tested$input$sd_in_points[row]
  if (!is.null(in_points)) {
    reported <- format_tested_values(as_reported(case, in_points))
    proportions <- format_tested_values(case)
    intro <- paste0(
      "DEBIT works with proportions, so ",
      reported$x,
      "% is ",
      proportions$x,
      " here. The SD of ",
      reported$sd,
      if (in_points) {
        paste0(" is ", proportions$sd, ".")
      } else {
        " is read as a proportion, too: it doesn't fit in percentage points."
      }
    )
  } else {
    intro <- NULL
  }
  formula <- "sqrt(p * (1 \u2013 p) / N)"
  # scrutiny would explain why such a case fails.
  if (isTRUE(tested$textbook[row])) {
    return(c(
      intro,
      paste0(
        "This is consistent with the textbook standard error of a proportion, ",
        formula,
        ". It doesn't fit the sample SD divided by the square root of N, but ",
        "either is accepted."
      )
    ))
  }
  # Without the first paragraph, which lists the arguments, and the last, which
  # repeats the verdict.
  explanation <- tryCatch(
    str_split_1(explain_map(case)$explanation, "\n\n") |>
      head(-1L) |>
      tail(-1L),
    error = \(e) "There is no explanation for this case."
  )
  c(
    intro,
    explanation,
    if (isFALSE(tested$textbook[row]) && case$consistency %in% FALSE) {
      paste0("The textbook standard error, ", formula, ", doesn't fit, either.")
    }
  )
}

# grim_plot_grid() draws one precision per raster and errors on a mix. DEBIT's plot
# has no raster.
validate_plot_precision <- function(df, name_test) {
  digits_seen <- sort(unique(df$digits_x))
  validate(need(
    name_test == "DEBIT" || length(digits_seen) == 1L,
    paste0(
      "The plot needs means reported at a single number of decimal ",
      "places; these have ",
      paste(digits_seen, collapse = ", "),
      ". The test results are unaffected."
    )
  ))
}

# Offending values for an error message, so they can be found in the preview.
quote_values <- function(values) {
  values <- unique(values)
  more <- if (length(values) > 5L) ", ..." else ""
  paste0("\"", head(values, 5L), "\"", collapse = ", ") |> paste0(more)
}

# A download that hits a validate() message would otherwise just fail in the
# browser, without saying why. `df` is forced here so that its error is caught.
# `settings` and the versions are recorded as columns: without them, a verdict
# can't be reproduced from the file. write_excel_csv() adds the byte order mark
# without which Excel on Windows garbles umlauts.
write_download <- function(df, file, settings = list()) {
  df <- tryCatch(df, error = function(e) {
    msg <- conditionMessage(e)
    showNotification(
      if (nzchar(msg)) msg else "Nothing to download yet.",
      type = "error"
    )
    stop(e)
  })
  df |>
    clean_names() |>
    mutate(
      !!!settings,
      scrutiny_app_version = .env$app_version,
      scrutiny_version = as.character(utils::packageVersion("scrutiny"))
    ) |>
    write_excel_csv(file, quote = "needed")
}

# Tables that grow with the upload are paged on the server, so the browser only
# holds one page: 10,000 rows took 1.7 s to show as a plain table, 0.2 s paged.
# Short ones look as before, without search box and pager. Numbers kept as text
# for their trailing zeros would sort as text, 10.92 before 4.10. As a factor,
# they sort by its levels.
long_table <- function(df, rownames = FALSE, selection = "none") {
  is_number_text <- function(col) {
    is.character(col) && !anyNA(number_text(col[!is.na(col)], "."))
  }
  sort_by_value <- function(col) {
    factor(col, levels = unique(col[order(as.numeric(number_text(col, ".")))]))
  }
  DT::datatable(
    mutate(df, across(where(is_number_text), sort_by_value)),
    rownames = rownames,
    selection = selection,
    options = list(
      pageLength = 25L,
      order = list(),
      scrollX = TRUE,
      dom = if (nrow(df) > 25L) "ftip" else "t"
    )
  )
}

# Create a centered, scrollable table div with custom styling
styled_table_div <- function(output_id) {
  div(
    style = "overflow-x: auto; min-width: 0;",
    tags$style(paste(
      # fmt: skip
      paste0(
        "#", output_id, " table { width: auto !important; margin: 0 auto; }"
      ),
      paste0("#", output_id, " th, #", output_id, " td { padding: 8px 30px; }")
    )),
    tableOutput(output_id)
  )
}


# Reading numbers ---------------------------------------------------------

# A string only counts as a number if there is no doubt which one it denotes. The
# other values and the column separator are no evidence. Either the string is
# clear by itself, like "4.10" or "1.234,5", or the user has to choose the decimal
# mark. Only the means and SDs in the app's own downloads are known to have
# points. A raised point, as in The Lancet ("5·23"), is always a decimal point.
# Anything else is text and stays as uploaded: "1,2,3", "5'11", "1 200", "45%".
raised_point <- "[\u00b7\u2219\u22c5]"

# Copied from an article or a website, a cell can have Unicode spaces around it and
# invisible characters in it. Those have no meaning in a number. A soft hyphen
# (U+00AD) may have one, because some PDFs use it as a minus sign, so it is left in.
strip_invisible <- function(values) {
  str_trim(str_remove_all(values, "[\u200b-\u200f\u2060\ufeff]"))
}

# A number as R writes it, for `mark` "." or ",". Returned as text, because a
# double loses trailing zeros. NA if the string is no number in that notation.
# Thousands separators only count in full groups of three. "001" is an ID, and so
# is anything with more than 15 digits, which a double can't hold. `[0-9]`,
# because `\\d` also matches the digits of other scripts.
number_text <- function(values, mark) {
  is_raised <- str_detect(values, raised_point) %in% TRUE
  if (mark == ",") {
    values[!is_raised] <- chartr(".,", ",.", values[!is_raised])
  }
  values <- values |>
    str_replace_all(raised_point, ".") |>
    plain_minus()
  grouped <- "^[-+]?[1-9][0-9]{0,2}(,[0-9]{3})+(\\.[0-9]+)?$"
  grouped <- str_detect(values, grouped) %in% TRUE
  values[grouped] <- str_remove_all(values[grouped], ",")
  plain <- paste0(
    "^[-+]?((0|[1-9][0-9]{0,14})(\\.[0-9]+)?|\\.[0-9]+)",
    "([eE][-+]?[0-9]{1,2})?$"
  )
  values[!str_detect(values, plain) %in% TRUE] <- NA
  values
}

# Typeset articles have a minus sign, a Unicode hyphen, or an en dash before a
# negative number.
plain_minus <- function(values) {
  str_replace(values, "^[\u2212\u2010\u2011\u2013]", "-")
}

# Would a string be a number if only the decimal mark were known? Not if it is one
# already, like "4.10", unless it can also be read differently, like "1.200". Nor
# if it has both marks: "1,234.5" and "1.234,5" can each be read in one way only.
is_unclear <- function(values) {
  point <- number_text(values, ".")
  comma <- number_text(values, ",")
  has_both <- str_detect(values, "\\.") & str_detect(values, ",")
  is_clear <- has_both |
    str_detect(values, raised_point) |
    (point == plain_minus(values) & (is.na(comma) | comma == point))
  (!is.na(point) | !is.na(comma)) & !is_clear %in% TRUE
}

# `mark` is the user's choice: ".", ",", or "ask". Unclear strings are NA until
# the user has chosen.
read_numbers <- function(values, mark) {
  if (mark != "ask") {
    return(number_text(values, mark))
  }
  numbers <- coalesce(number_text(values, "."), number_text(values, ","))
  replace(numbers, is_unclear(values), NA)
}

# The strings in a data frame that the user must decide about. `marks` is one for
# all columns or one for each.
find_unclear <- function(df, marks) {
  unclear <- Map(
    \(col, mark) if (mark == "ask") col[is_unclear(col)],
    df,
    marks
  )
  unlist(unclear, use.names = FALSE)
}

# Those that the user's choice decided: the other mark makes them another number.
find_decided <- function(df, mark) {
  if (mark == "ask") {
    return(character(0L))
  }
  text <- unlist(df, use.names = FALSE)
  text[(number_text(text, ".") != number_text(text, ",")) %in% TRUE]
}

# The app writes the means and SDs that it tested with a decimal point, and their
# decimal places next to them. A comma shows that other software has saved the
# file since, so that the point can't be relied on.
is_written_by_app <- function(df) {
  if (!"scrutiny_app_version" %in% names(df)) {
    return(rep(FALSE, ncol(df)))
  }
  has_comma <- vapply(df, \(col) any(str_detect(col, ","), na.rm = TRUE), TRUE)
  paste0("decimal_places_", names(df)) %in% names(df) & !has_comma
}

# Those that would be numbers with the other decimal mark, not the chosen one.
# `numbers` is from read_numbers(), by column.
find_misfits <- function(df, numbers, mark) {
  if (mark == "ask") {
    return(character(0L))
  }
  text <- unlist(
    Map(\(col, number) col[is.na(number)], df, numbers),
    use.names = FALSE
  )
  text[!is.na(number_text(text, if (mark == ".") "," else "."))]
}

name_mark <- function(mark) {
  if (mark == ".") "a decimal point" else "a decimal comma"
}

# What a string is with this decimal mark, for a message
spell_reading <- function(value, mark) {
  number <- as.numeric(number_text(value, mark))
  # Not 1e+05
  if (is.na(number)) {
    "not a number"
  } else {
    format(number, scientific = FALSE, digits = 15L)
  }
}

unclear_message <- function(values) {
  example <- values[1L]
  paste0(
    "It is unclear which numbers these are: ",
    quote_values(values),
    ". With a decimal point, \"",
    example,
    "\" is ",
    spell_reading(example, "."),
    ". With a decimal comma, it is ",
    spell_reading(example, ","),
    ". Choose the decimal mark on the \"Data upload\" page."
  )
}

# A wrong choice can make 3456 of 3.456, which passes any test.
decided_message <- function(values, mark) {
  paste0(
    "Read with ",
    name_mark(mark),
    ", as chosen: \"",
    values[1L],
    "\" is ",
    spell_reading(values[1L], mark),
    ". If this is wrong, change the decimal mark."
  )
}

misfit_message <- function(values, mark) {
  paste0(
    "Not numbers with ",
    name_mark(mark),
    ", so they are left as text: ",
    quote_values(values),
    "."
  )
}

# One spelling per number, so that 5.30 and 5.3 are duplicates. All else is
# compared as uploaded. `numbers` is from read_numbers().
spell_alike <- function(values, numbers) {
  numbers <- as.numeric(numbers)
  is_number <- !is.na(numbers)
  values[is_number] <- formatC(
    numbers[is_number],
    digits = 15L,
    width = 1L,
    format = "fg"
  )
  values
}


# Other -------------------------------------------------------------------

# Predicate to test if all elements of a vector are whole numbers. This function
# uses some code from the `?integer` documentation.
is_whole_number <- function(x, tolerance = .Machine$double.eps^0.5) {
  abs(x - round(x)) < tolerance
}

# Double columns holding only whole numbers display better as integers. Only
# doubles: a character column such as IDs "001" must keep its zeros, and `x` /
# `sd` are kept as uploaded because their decimal places carry the precision
# that GRIM and friends test against. Values beyond the integer range would
# silently become NA, so such columns are left alone too. So are values that are
# only close to whole: as integers, 28.999999999999996 became 28 and 1e-9 zero.
format_after_upload <- function(df) {
  is_integer_like_col <- function(col) {
    is.double(col) &&
      all(
        col == round(col) & abs(col) <= .Machine$integer.max,
        na.rm = TRUE
      )
  }

  cols_integer_like <- names(df)[
    vapply(df, is_integer_like_col, logical(1L), USE.NAMES = FALSE)
  ]

  mutate(
    df,
    across(
      .cols = all_of(setdiff(cols_integer_like, c("x", "sd"))),
      .fns = as.integer
    )
  )
}

# Added by the app next to the test results
columns_of_app <- c("uninformative", "bounds")

# Columns that scrutiny adds. The mappers error if the data already have them.
columns_of_test <- c(
  "consistency",
  "exp_incon",
  "reason",
  "digits_x",
  "digits_sd",
  "items_averaged",
  "data_type"
)

# Is this `consistency` column from an earlier test? The user's own may hold
# anything else, such as a reliability of 0.83.
is_earlier_verdict <- function(df) {
  "consistency" %in%
    names(df) &&
    ("scrutiny_app_version" %in%
      names(df) ||
      all(df$consistency %in% c("TRUE", "FALSE", NA)))
}

# What the app adds to a download of test results. If such a file is uploaded, these
# columns are about the earlier test, and would pile up next to the new ones.
columns_of_download <- c(
  "case",
  "decimal_places_mean",
  "decimal_places_percentage",
  "decimal_places_sd",
  "expected_inconsistency_rate_for_random_means",
  "expected_inconsistency_rate_for_random_percentages",
  "uninformative",
  "bounds",
  "test_rounding",
  "test_data_type",
  "test_decimal_mark",
  "test_items_averaged",
  "test_decimal_places_mean",
  "test_decimal_places_sd",
  "test_sd_meaning",
  "test_minimum",
  "test_maximum",
  "test_dispersion",
  "scrutiny_app_version",
  "scrutiny_version"
)

# No paper reports more decimal places than this. A value showing more, like
# 0.30000000000000004, is a floating-point artefact of the software that wrote
# the file, and testing it at that precision flags it falsely.
max_digits <- 9L

# Decimal places to declare to scrutiny, one per row: since 1.0.0 it takes them
# as an explicit argument rather than inferring them from trailing zeros in
# strings. Each value is tested at the precision it shows, unless the user knows
# how many decimal places were reported. Then, zeros missing from that number are
# restored, and those beyond it are padding: as a number, 1.710 has none. Other
# decimals beyond it still count.
digits_declared <- function(col, digits_reported) {
  if (!isTRUE(digits_reported > 0)) {
    return(pmax(0L, decimal_places(col), na.rm = TRUE))
  }
  pmax(
    as.integer(digits_reported),
    decimal_places(as.numeric(col)),
    na.rm = TRUE
  )
}

# Spreadsheets pad all values in a column to the same number of decimal places.
# Only one in ten should end in zero by chance, so if most do, the last place may
# never have been reported. Returns how many places the values show without that
# padding, or NULL if nothing suggests it.
digits_without_padding <- function(col) {
  digits <- decimal_places(col)
  ends_in_zero <- digits > 0L & str_detect(col, "0$")
  if (
    length(unique(digits)) != 1L ||
      sum(ends_in_zero) < 2L ||
      mean(ends_in_zero) <= 0.5
  ) {
    return(NULL)
  }
  max(decimal_places(as.numeric(col[ends_in_zero])))
}

# A double can't carry trailing zeros, so a mean tested as 4.10 would display
# and download as 4.1 -- a value that reads as consistent. Print the key values
# at the precision they were tested at.
format_tested_values <- function(df) {
  if ("digits_x" %in% names(df)) {
    df$x <- sprintf("%.*f", as.integer(df$digits_x), df$x)
  }
  if ("digits_sd" %in% names(df)) {
    df$sd <- sprintf("%.*f", as.integer(df$digits_sd), df$sd)
  }
  df
}

format_download_file_name <- function(
  name_input_file,
  name_technique,
  addendum = NULL
) {
  name_input_file |>
    str_remove("\\.[^.]+$") |>
    paste0("_", name_technique, addendum, ".csv")
}

# scrutiny refuses to bind the output of different mapper calls, because the
# rows would be read under the first call's settings. The sequence parts share
# their settings and differ only in precision, which travels per row in
# `digits_*`, so they are bound as plain tibbles.
bind_plain <- function(parts) {
  bind_rows(lapply(parts, \(part) {
    attr(part, "scrutiny") <- NULL
    class(part) <- c("tbl_df", "tbl", "data.frame")
    part
  }))
}
