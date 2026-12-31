# Run with: Rscript tests.R
#
# Guards the decimal-place handling. Losing a trailing zero is invisible by
# inspection -- it does not error, it just makes GRIM more permissive -- so it
# needs an assertion rather than a code review.

suppressMessages({
  library(dplyr)
  library(rlang)
  library(stringr)
  library(scrutiny)
  library(ggplot2)
})
source("scripts/functions.R")

# Show each warning where it occurs. At the end, R only counts them.
options(warn = 1)

check <- function(label, expr) {
  stopifnot(isTRUE(expr))
  cat("ok:", label, "\n")
}

# The headline case. A mean of 4.10 at n = 25 is GRIM-inconsistent at the two
# decimal places the paper printed, and consistent at one. If this flips, the
# app is clearing real inconsistencies.
grim1 <- function(x, n, digits) {
  grim_map(
    tibble(x = x, n = n),
    digits_x = digits,
    items_averaged = 1,
    data_type = "integer"
  )$consistency
}

check("4.10 at n=25 is inconsistent at 2 dp", !grim1(4.10, 25L, 2))
check("4.10 at n=25 looks consistent at 1 dp", grim1(4.10, 25L, 1))

# Precision survives the upload pipeline when the file still carries it.
raw <- tibble(x = c("4.10", "5.00"), n = c(25, 40))
fmt <- format_after_upload(raw)
check("`n` becomes integer", is.integer(fmt$n))
check("`x` is not collapsed to integer", !is.integer(fmt$x))
check(
  "declared digits read 2 from the strings",
  all(digits_declared(fmt$x, 0) == 2)
)
check(
  "a whole-number mean keeps its zeros",
  !grim_map(
    mutate(fmt, x = as.numeric(x)),
    digits_x = digits_declared(fmt$x, 0),
    items_averaged = 1,
    data_type = "integer"
  )$consistency[1]
)

# `input$digits_x` / `input$digits_sd` is the number of decimal places that the
# source reported, used when software has dropped zeros or added some.
check("user-declared digits win", all(digits_declared(c(4.1, 5.3), 2) == 2))
check(
  "declared digits restore zeros and drop padding, but keep other decimals",
  identical(
    digits_declared(c("4.123", "5.3", "1.710", "3.200"), 2),
    c(3L, 2L, 2L, 2L)
  )
)
check(
  "without declared digits, zeros count as uploaded",
  identical(digits_declared(c("1.710", "5.3"), 0), c(3L, 1L))
)
check("padding is suspected if most values end in zero", {
  identical(digits_without_padding(c("1.710", "3.200", "0.137")), 2L) &&
    identical(digits_without_padding(c("45.0", "52.0")), 0L) &&
    is.null(digits_without_padding(c("4.10", "5.23", "3.47"))) &&
    is.null(digits_without_padding(c("4.10", "5.3", "3.20"))) &&
    is.null(digits_without_padding("4.10"))
})
check(
  "a blank digits field means as uploaded",
  all(digits_declared(c(4.1), NA) == 1)
)
check(
  "all-NA column does not error",
  all(digits_declared(c(NA_real_, NA_real_), 0) == 0)
)

# Integer display conversion must never lose data.
wide <- format_after_upload(tibble(
  id = c(1e10, 2e10),
  code = c("001", "002"),
  n = c(3, 4)
))
check(
  "values beyond the integer range are kept",
  identical(wide$id, c(1e10, 2e10))
)
check(
  "character IDs keep their leading zeros",
  identical(wide$code, c("001", "002"))
)
check("`n` still becomes integer", is.integer(wide$n))

# A sample size with a floating-point artefact was cut to 28, tiny p-values to 0.
near <- format_after_upload(tibble(n = 28.999999999999996, p = 1e-9))
check(
  "values close to whole are not truncated",
  near$n > 28.9 && identical(near$p, 1e-9)
)

# Only strings that can't be misread are numbers before the user has chosen a
# decimal mark. All others are unclear if any choice makes them a number.
plain <- c("25", "4.10", "0.812", ".05", "-3.5", "1234.567", "2.5e-16", "0")
both <- c("1,234.5", "1.234,5", "1,234.567", "-1.234.567,89")
unclear <- c(
  "1,200",
  "1.200",
  "-1.200",
  "4,10",
  "0,812",
  "1,234,567"
)
text <- c(
  "1,2,3",
  "1,20,300",
  "5'11",
  "1'200",
  "1 200",
  "1\u00a0200",
  "\u0663",
  "45%",
  "<.001",
  "4.10*",
  "001",
  "5.",
  "0x1A",
  "Inf",
  "TRUE",
  "10:30",
  "2026-12-30",
  "1234567890123456",
  "n.r."
)
check("standard numbers are read as they are", {
  identical(read_numbers(plain, "ask"), plain) && !any(is_unclear(plain))
})
check("strings with both marks can only be read in one way", {
  !any(is_unclear(both)) &&
    identical(
      read_numbers(both, "ask"),
      c("1234.5", "1234.5", "1234.567", "-1234567.89")
    )
})
check("strings with two readings, or only commas, are left to the user", {
  all(is.na(read_numbers(unclear, "ask"))) && all(is_unclear(unclear))
})
check("anything else is text, whatever the mark", {
  !any(is_unclear(text)) &&
    all(is.na(c(
      read_numbers(text, "ask"),
      read_numbers(text, "."),
      read_numbers(text, ",")
    )))
})
check("missing values are neither", {
  is.na(read_numbers(NA_character_, "ask")) && !is_unclear(NA_character_)
})
check("a chosen mark reads only what is written that way", {
  identical(
    read_numbers(unclear, "."),
    c("1200", "1.200", "-1.200", NA, NA, "1234567")
  ) &&
    identical(
      read_numbers(unclear, ","),
      c("1.200", "1200", "-1200", "4.10", "0.812", NA)
    ) &&
    is.na(read_numbers("4.10", ","))
})
# Typeset numbers. A raised point can't be anything else: 1\u00b7200 is not 1200.
check("a raised point is a decimal point, whatever the mark", {
  raised <- c("5\u00b720", "1\u00b7200", "0\u221945", "1,234\u22c55")
  !any(is_unclear(raised)) &&
    all(vapply(c("ask", ".", ","), FUN.VALUE = TRUE, \(mark) {
      identical(
        read_numbers(raised, mark),
        c("5.20", "1.200", "0.45", "1234.5")
      )
    })) &&
    length(c(find_unclear(raised, "ask"), find_decided(raised, ","))) == 0L
})
check("a minus sign, Unicode hyphen, or en dash makes a number negative", {
  negative <- paste0(c("\u2212", "\u2010", "\u2011", "\u2013"), "5.20")
  !any(is_unclear(negative)) &&
    all(read_numbers(negative, "ask") == "-5.20") &&
    identical(read_numbers("\u22121\u00b7200", ","), "-1.200") &&
    is_unclear("\u22121,200") &&
    identical(read_numbers("\u22121,200", ","), "-1.200") &&
    all(is.na(read_numbers(c("5\u22127", "\u2212", "1\u00b72\u00b73"), "ask")))
})
check("strings that don't fit the chosen mark are found", {
  d <- tibble(a = c("4.10", "4,10", "a"), b = c("1,2,3", "7", NA))
  misfits <- \(mark) find_misfits(d, lapply(d, read_numbers, mark), mark)
  identical(misfits("."), "4,10") &&
    identical(misfits(","), "4.10") &&
    identical(find_unclear(d, "ask"), "4,10") &&
    length(c(misfits("ask"), find_unclear(d, "."))) == 0L
})
check("the question says what each choice means", {
  str_detect(unclear_message("100,000"), "is 100000\\. With .* it is 100\\.") &&
    str_detect(
      unclear_message("4,10"),
      "is not a number\\. With .* it is 4\\.1\\."
    )
})
check("invisible characters around numbers are stripped, but no others", {
  identical(
    strip_invisible(c(
      "\u00a05.20",
      "5.20\u200b",
      "\ufeff\u20095.20\u3000",
      "1\u00a0200",
      "\u00ad5.20",
      "\u00a0",
      NA
    )),
    c("5.20", "5.20", "5.20", "1\u00a0200", "\u00ad5.20", "", NA)
  )
})
# Compared with scrutiny's own spelling of numbers
check("a number is spelled the same way next to text and next to numbers", {
  written <- c("5.30", "100000", "1e5", "0.00001", "1234567.25", "0.10", "7")
  numeric <- duplicate_count(tibble(a = as.numeric(written)))
  spelled <- duplicate_count(tibble(
    a = spell_alike(written, read_numbers(written, "ask"))
  ))
  setequal(numeric$value, spelled$value) && nrow(spelled) == 6L
})

# At n = 5000, GRIMMER passes any ordinary SD, but one that is too small for its
# mean still fails. So it is informative there. It isn't for an SD without decimals.
large <- grimmer_map(
  tibble(
    x = c(4.21, 4.50, 45.2, 45.2),
    sd = c(1.23, 0.1, 12, 12),
    n = c(5000, 5000, 130, 129)
  ),
  digits_x = c(2, 2, 1, 1),
  digits_sd = c(2, 2, 0, 0),
  items_averaged = 1,
  data_type = "integer"
)
check("GRIMMER is uninformative only if nothing can fail it", {
  identical(large$consistency, c(TRUE, FALSE, TRUE, TRUE)) &&
    identical(
      is_uninformative(large, "sd_sample", "up_or_down"),
      c(FALSE, FALSE, TRUE, FALSE)
    )
})

# GRIMMER by hand, for n >= 5: some sum S of the n * items numbers gives the mean,
# and some sum of squares Q gives the SD. Each participant's sum and its square are
# both odd or both even, so S and Q are, too. Q is lowest for the most even split.
sd_meanings <- c("sd_sample", "sd_pop", "sd_sample_or_pop", "se")
divisors <- function(n, sd_meaning) {
  switch(
    sd_meaning,
    sd_sample = n - 1,
    sd_pop = n,
    sd_sample_or_pop = c(n - 1, n),
    se = (n - 1) * n
  )
}
grimmer_by_hand <- function(x, sd, n, items, digits_x, digits_sd, sd_meaning) {
  u <- 0.5 * c(-1, 1)
  s <- (x + u * 10^-digits_x) * n * items + c(-1, 1) * 1e-7
  s <- setdiff(floor(s[1L]):floor(s[2L]), floor(s[1L]))
  ends <- pmax(sd + u * 10^-digits_sd, 0)^2 * items^2
  for (per_var in divisors(n, sd_meaning)) {
    lowest <- (s %/% n)^2 * n + (s %% n) * (2 * (s %/% n) + 1)
    from <- pmax(ceiling(ends[1L] * per_var + s^2 / n - 1e-7), lowest)
    from <- from + (from - s) %% 2
    if (any(from <= ends[2L] * per_var + s^2 / n + 1e-7)) {
      return(TRUE)
    }
  }
  FALSE
}
# Every mean from 7 to 8, and every SD up to 20 steps. Beyond, the SD's range is
# wider still.
can_fail <- function(n, items, digits_x, digits_sd, sd_meaning) {
  for (sd in 0:20 / 10^digits_sd) {
    for (x in 7 + seq(0, 10^digits_x - 1) / 10^digits_x) {
      if (!grimmer_by_hand(x, sd, n, items, digits_x, digits_sd, sd_meaning)) {
        return(TRUE)
      }
    }
  }
  FALSE
}
conditions <- bind_rows(
  expand.grid(
    n = c(5, 12, 44, 45, 80, 99, 100, 101),
    items = 1:2,
    digits_x = 0:1,
    digits_sd = 0:1
  ),
  expand.grid(n = c(80, 95, 96, 99, 100), items = 1, digits_x = 2, digits_sd = 0)
)
for (sd_meaning in sd_meanings) {
  check(paste("by hand, uninformative means it can't fail:", sd_meaning), {
    by_hand <- !unlist(do.call(
      Map,
      c(unname(conditions), f = can_fail, sd_meaning = sd_meaning)
    ))
    app <- do.call(
      grimmer_uninformative,
      c(conditions, sd_meaning = sd_meaning, rounding = "up_or_down")
    )
    any(by_hand) && !all(by_hand) && identical(app, by_hand)
  })
}
# Bounds against every data set of n scores, each the mean of `items` whole numbers
# from `mn` to `mx`. An SD is possible if some data set with a mean in the rounding
# range has one in the SD's.
bounds_by_hand <- function(mn, mx, items, n, sd_meaning, digits_x) {
  scores <- (mn * items):(mx * items) / items
  picks <- combn(length(scores) + n - 1L, n) - 0:(n - 1L)
  data <- matrix(scores[picks], n)
  means <- colMeans(data)
  sum_sq_dev <- colSums((data - rep(means, each = n))^2)
  sds <- sqrt(sum_sq_dev / min(divisors(n, sd_meaning)))
  half <- 0.5 * 10^-digits_x
  cases <- expand.grid(
    x = round(seq(mn - 3 * half, mx + 3 * half, by = 2 * half), digits_x),
    sd = round(seq(0, max(sds) + 0.1, by = 0.01), 2)
  )
  highest <- vapply(cases$x, FUN.VALUE = 0, \(x) {
    max(-1, sds[abs(means - x) <= half + 1e-9])
  })
  # No whole numbers have such a mean, so it is not about the SD.
  cases <- cases[highest >= 0, ]
  highest <- highest[highest >= 0]
  k <- nrow(cases)
  app <- check_bounds(
    tibble(
      cases,
      n = n,
      items_averaged = items,
      digits_x = digits_x,
      digits_sd = 2,
      reason = "Passed all"
    ),
    rep(mn, k),
    rep(mx, k),
    "up_or_down",
    sd_meaning
  )
  too_high <- cases$sd - 0.005 > highest + 1e-9
  identical(app, if_else(too_high, "SD too high", "Passed"))
}
for (sd_meaning in sd_meanings) {
  check(paste("bounds agree with every small data set:", sd_meaning), {
    all(
      bounds_by_hand(1, 5, 1, 5, sd_meaning, 2),
      bounds_by_hand(1, 5, 1, 4, sd_meaning, 1),
      bounds_by_hand(1, 5, 1, 7, sd_meaning, 0),
      bounds_by_hand(-2, 1, 1, 7, sd_meaning, 1),
      bounds_by_hand(0, 1, 3, 6, sd_meaning, 2),
      bounds_by_hand(1, 4, 2, 4, sd_meaning, 1),
      bounds_by_hand(1, 7, 1, 2, sd_meaning, 0)
    )
  })
}
in_bounds <- function(x, sd, mn, mx, rounding = "up_or_down", ...) {
  tibble(x, sd, n = 5, items_averaged = 1, digits_x = 1, digits_sd = 2, ...) |>
    mutate(reason = "Passed all") |>
    check_bounds(mn, mx, rounding, "sd_sample")
}
check("a mean is out of bounds if rounding can't explain it", {
  identical(in_bounds(5.0, 0, 1, 4.95), "Passed") &&
    identical(in_bounds(5.0, 0, 1, 4.94), "Mean out of bounds") &&
    identical(in_bounds(5.0, 0, 1, 4.94, "ceiling"), "Passed") &&
    identical(in_bounds(5.0, 0, 1, 4.95, "floor"), "Mean out of bounds")
})
check("...or an SD, with the rounding method that was chosen", {
  # The highest SD is 2, and only the ceiling of a lower one can be 2.01.
  identical(in_bounds(3.0, 2.01, 1, 5), "SD too high") &&
    identical(in_bounds(3.0, 2.01, 1, 5, "ceiling"), "Passed") &&
    identical(in_bounds(3.0, 2.01, 1, 5, "trunc"), "SD too high")
})
check("one bound alone only limits the mean, and none nothing", {
  identical(in_bounds(3.0, 9, 1, NA), "Passed") &&
    identical(in_bounds(0.3, 0, 1, NA), "Mean out of bounds") &&
    identical(in_bounds(3.0, 9, NA, NA), NA_character_)
})
check("bounds that are no whole numbers still limit the SD", {
  identical(in_bounds(3.0, 2.24, 0.9, 5), "Passed") &&
    identical(in_bounds(3.0, 2.50, 0.9, 5), "SD too high")
})
large_range <- function(x, sd, n, mx, digits_x = 0) {
  tibble(x, sd, n, items_averaged = 1, digits_x, digits_sd = 2) |>
    mutate(reason = "Passed all") |>
    check_bounds(0, mx, "up_or_down", "sd_sample")
}
# 99 scores at the maximum of 10 million and one just below. The highest SD came
# out as 0.
check("floating-point error in large numbers doesn't flag a possible SD", {
  identical(large_range(9999999.99, 0.10, 100, 1e7, 2), "Passed") &&
    identical(large_range(34000000, 1.58, 1000, 3.4e7, 1), "Passed")
})
check("...and large ranges still limit it", {
  # The scores 200000, 50000, 0, 0, 0 have the highest one.
  identical(large_range(50000, 90000, 5, 2e5), "SD too high") &&
    identical(large_range(50000, 86602.54, 5, 2e5), "Passed")
})

# The textbook standard error against every count. The ends of the rounding ranges
# are far from these values, except for ties, which the last check is about.
textbook_by_hand <- function(n, digits, unit) {
  k <- 0:n
  reported <- \(values) round(values, digits)
  se <- sqrt(k * (n - k) / n) / n
  fitting <- distinct(tibble(x = reported(k / n), sd = reported(se)))
  cases <- as_tibble(expand.grid(
    x = unique(fitting$x),
    sd = reported(seq(0, max(se) + 3 * unit, by = unit))
  ))
  app <- fits_textbook_se(
    mutate(
      cases,
      n = n,
      digits_x = digits,
      digits_sd = digits,
      consistency = FALSE
    ),
    "up"
  )
  identical(
    app,
    paste(cases$x, cases$sd) %in% paste(fitting$x, fitting$sd)
  )
}
check("the textbook standard error fits if some count has it", {
  all(
    textbook_by_hand(7, 2, 0.01),
    textbook_by_hand(22, 3, 0.001),
    textbook_by_hand(41, 3, 0.001),
    textbook_by_hand(150, 4, 0.0001)
  )
})
check("...with the rounding method that was chosen", {
  # 2 of 4 have a standard error of exactly 0.25.
  fits <- function(sd, rounding) {
    tibble(x = 0.5, sd, n = 4, digits_x = 2, digits_sd = 1) |>
      mutate(consistency = FALSE) |>
      fits_textbook_se(rounding)
  }
  identical(fits(c(0.2, 0.3), "up_or_down"), c(TRUE, TRUE)) &&
    identical(fits(c(0.2, 0.3), "up"), c(FALSE, TRUE)) &&
    identical(fits(c(0.2, 0.3), "down"), c(TRUE, FALSE)) &&
    identical(fits(c(0.2, 0.3), "trunc"), c(TRUE, FALSE))
})

# Numbers kept as text must sort by value.
sorted <- long_table(tibble(
  x = c("10.92", "4.10", NA, "9.05"),
  id = letters[1:4]
))
check(
  "text numbers sort by value in tables",
  identical(levels(sorted$x$data$x), c("4.10", "9.05", "10.92")) &&
    is.character(sorted$x$data$id)
)
check(
  "...also with thousands separators",
  identical(
    levels(long_table(tibble(n = c("900", "1,200", "1,100")))$x$data$n),
    c("900", "1,100", "1,200")
  )
)

# Audit renaming is by name, so an extra upstream column keeps its own name
# instead of taking another column's label -- and nothing ends up unlabelled.
d <- tibble(
  x = c(5.30, 7.22, 4.10),
  sd = c(1.20, 0.75, 1.00),
  n = c(40L, 40L, 25L)
)
audits <- list(
  GRIM = audit(grim_map(
    d,
    digits_x = 2,
    items_averaged = 1,
    data_type = "integer"
  )),
  GRIMMER = audit(grimmer_map(
    d,
    digits_x = 2,
    digits_sd = 2,
    items_averaged = 1,
    data_type = "integer"
  )),
  DEBIT = audit(debit_map(
    tibble(x = c(0.35, 0.47), sd = c(0.48, 0.50), n = c(20L, 40L)),
    digits_x = 2,
    digits_sd = 2,
    data_type = "integer"
  ))
)
for (name_test in names(audits)) {
  renamed <- rename_after_audit(audits[[name_test]], percent = FALSE)
  check(
    paste(name_test, "audit has no blank or NA column names"),
    ncol(renamed) == ncol(audits[[name_test]]) &&
      !anyNA(names(renamed)) &&
      all(nzchar(names(renamed)))
  )
  check(
    paste(name_test, "audit columns are all relabelled"),
    all(grepl("^[A-Z]", names(renamed)))
  )
}

# Labels in the sequence tables are matched by name, so a column scrutiny adds
# keeps its raw (lowercase) name and shows up here.
labelled <- function(df) all(grepl("^[A-Z]", names(df)))
seqs <- list(
  GRIM = grim_map_seq(
    d,
    digits_x = 2,
    items_averaged = 1,
    data_type = "integer",
    dispersion = 1:2
  ),
  GRIMMER = grimmer_map_seq(
    d,
    digits_x = 2,
    digits_sd = 2,
    items_averaged = 1,
    data_type = "integer",
    dispersion = 1:2
  ),
  DEBIT = debit_map_seq(
    tibble(x = c(0.35, 0.47), sd = c(0.48, 0.50), n = c(20L, 40L)),
    digits_x = 2,
    digits_sd = 2,
    data_type = "integer",
    dispersion = 1:2
  )
)
for (name_test in names(seqs)) {
  check(
    paste(name_test, "sequence summary is all relabelled"),
    labelled(rename_after_audit_seq(audit(seqs[[name_test]])))
  )
  check(
    paste(name_test, "sequence results are all relabelled"),
    labelled(rename_after_testing_seq(seqs[[name_test]], FALSE))
  )
}

# Every rounding method the UI offers must map to something scrutiny accepts.
methods_ui <- c(
  "Up or down",
  "Up",
  "Down",
  "Ceiling or floor",
  "Ceiling",
  "Floor",
  "Truncate",
  "Anti-truncate"
)
for (m in methods_ui) {
  check(
    paste("rounding:", m),
    nrow(grim_map(
      d[, c("x", "n")],
      digits_x = 2,
      items_averaged = 1,
      data_type = "integer",
      rounding = select_rounding_method(m)
    )) ==
      3
  )
}

# --- Items handling, driven through the real reactive graph ----------------
# Items reach scrutiny as an `items_averaged` column. Too many items only ever
# make GRIM more permissive, so a mistake here clears real inconsistencies
# without erroring.

suppressMessages(library(shiny))

csv <- function(text, ext = ".csv") {
  path <- tempfile(fileext = ext)
  writeLines(text, path)
  path
}
upload <- function(path) {
  data.frame(
    name = basename(path),
    size = file.size(path),
    type = "text/csv",
    datapath = path
  )
}
# `n_items` is the items column; `items` is an unrelated leftover.
clash <- csv(c("x,n,n_items,items", "5.30,40,3,7", "4.10,25,3,7"))

base <- list(
  use_example_data_pigs5 = FALSE,
  x = "x",
  sd = "sd",
  n = "n",
  items_col = "",
  min_col = "",
  max_col = "",
  decimal_mark = "ask",
  digits_x = 0,
  digits_sd = 0,
  sd_meaning = "sd_sample",
  name_test = "GRIM",
  mean_percent = "Mean",
  items = 1,
  rounding = "Up or down",
  dispersion = 5,
  plot_size_text = 14
)

testServer(shinyAppFile("app.R"), {
  # The table says so. It was there twice.
  do.call(session$setInputs, base)
  check("before an upload, there is no note", is.null(output$decimal_mark_note))

  # Readable before any file is loaded: the old reactiveVal was only set as a
  # side effect of `user_data()`, so this read FALSE until data happened to
  # load.
  do.call(
    session$setInputs,
    modifyList(base, list(items_col = "n_items", items = 4))
  )
  check("items column is active before any upload", items_col_active())

  do.call(
    session$setInputs,
    modifyList(
      base,
      list(
        input_df = upload(clash),
        items_col = "n_items",
        items = 1,
        digits_x = 2
      )
    )
  )
  check(
    "the items column becomes `items_averaged`, and `n` stays as reported",
    identical(testable_data()$items_averaged, c(3L, 3L)) &&
      identical(testable_data()$n, c(40L, 25L))
  )
  check(
    "a leftover `items` column is just another column",
    identical(tested_df()$items, c(7L, 7L))
  )
  check(
    "4.10 at n = 25 with 3 items is inconsistent",
    !tested_df()$consistency[2]
  )

  # Turning the column off must revert immediately, with no stale flag.
  session$setInputs(items_col = "", items = 4)
  check(
    "clearing the column restores the scalar input",
    identical(testable_data()$items_averaged, c(4L, 4L))
  )
  session$setInputs(items_col = "n_items", items = NA)
  check(
    "a blank scalar field doesn't block an active items column",
    identical(testable_data()$items_averaged, c(3L, 3L))
  )
  own <- csv(c("x,n,items_averaged", "4.10,25,9"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(own))))
  check(
    "an uploaded `items_averaged` column doesn't override the sidebar",
    identical(testable_data()$items_averaged, 1L)
  )
  check(
    "...and the sidebar says so",
    grepl("is not used", output$items_column_hint$html)
  )
  session$setInputs(items_col = "items_averaged")
  check(
    "naming it as the items column uses it",
    identical(testable_data()$items_averaged, 9L) &&
      is.null(output$items_column_hint)
  )
  session$setInputs(items_col = "")
  gap <- csv(c("x,n,k", "5.30,40,3", "4.10,25,"))
  do.call(
    session$setInputs,
    modifyList(base, list(items_col = "k", input_df = upload(gap)))
  )
  check(
    "a missing item count excludes the row instead of reading as undecidable",
    nrow(testable_data()) == 1L && n_dropped() == 1L
  )

  # Trailing zeros survive the upload, and each row is tested at the
  # precision it was reported with: "4.10" is inconsistent at n = 25, "4.1"
  # is not. Before, readr had already turned both into 4.1.
  mixed <- csv(c("x,n,id", "4.1,25,001", "4.10,25,002", "5.00,40,003"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(mixed))))
  check("upload keeps the mean as text", is.character(user_data()$x))
  check("upload keeps trailing zeros", identical(user_data()$x[2], "4.10"))
  check("non-key columns are typed", is.integer(user_data()$n))
  check("IDs keep leading zeros", identical(user_data()$id[1], "001"))
  check(
    "digits are declared per row",
    identical(test_input()$digits_x, c(1L, 2L, 2L))
  )
  check(
    "4.1 cleared, 4.10 flagged, 5.00 (= 200/40) cleared",
    identical(tested_df()$consistency, c(TRUE, FALSE, TRUE))
  )
  check(
    "sequences disperse only the flagged row, numbered as in the results",
    identical(unique(tested_df_seq()$case), 2L)
  )
  check(
    "sequence summary works on the remapped cases",
    nrow(df_audit_seq()) == 1L
  )
  check("the user can raise the floor", {
    session$setInputs(digits_x = 2)
    identical(tested_df()$consistency, c(FALSE, FALSE, TRUE))
  })

  # European format: semicolons and comma decimal marks.
  euro <- csv(c("x;sd;n", "4,10;1,20;25", "5,30;0,50;40"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(euro), decimal_mark = ","))
  )
  check(
    "European decimal marks are normalised",
    identical(user_data()$x, c("4.10", "5.30"))
  )
  check(
    "European sample sizes are numbers",
    identical(user_data()$n, c(25L, 40L))
  )
  check("European 4,10 at n = 25 is inconsistent", !tested_df()$consistency[1])

  # Displayed and downloaded at the tested precision: as a double, "4.10"
  # prints as 4.1, which reads as consistent next to a FALSE verdict.
  do.call(session$setInputs, modifyList(base, list(input_df = upload(mixed))))
  check(
    "results table shows 4.10, not 4.1",
    identical(results_display()$Mean[2], "4.10")
  )
  check(
    "results table shows 5.00 in full",
    identical(results_display()$Mean[3], "5.00")
  )
  check(
    "download keeps the tested precision",
    identical(
      read.csv(output$download_consistency_test, colClasses = "character")$mean,
      c("4.1", "4.10", "5.00")
    )
  )
  # grim_plot_grid() errors on mixed precision; the app must say why instead.
  check(
    "plot on mixed precision is a message, not a crash",
    inherits(
      tryCatch(output$output_plot, error = identity),
      "shiny.silent.error"
    )
  )

  # A European file with only two columns has one ";" and no ",".
  euro2 <- csv(c("x;n", "4,10;25", "5,30;40"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(euro2), decimal_mark = ","))
  )
  check(
    "two-column European file is detected",
    identical(user_data()$x, c("4.10", "5.30"))
  )

  # Semicolons with dot decimals: "." must not be read as a grouping mark.
  semi <- csv(c("x;n;other", "4.10;25;4.10", "5.30;40;5.3"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(semi))))
  check(
    "semicolon file keeps dot decimals",
    !any(user_data()$other %in% c(410, 53))
  )
  # ...but a European sample size may group thousands with ".".
  euro_n <- csv(c("x;n", "4,10;1.200", "5,30;40"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(euro_n), decimal_mark = ","))
  )
  check(
    "European n keeps its thousands",
    identical(user_data()$n, c(1200L, 40L))
  )

  # Unclear numbers are never guessed: 1,000 was read as 1 in some files and as
  # 1000 in others. The user has to choose, whatever the rest of the file shows.
  read_as <- function(lines, mark, ..., ext = ".csv") {
    do.call(
      session$setInputs,
      modifyList(
        base,
        list(input_df = upload(csv(lines, ext)), decimal_mark = mark, ...)
      )
    )
    tryCatch(
      paste(testable_data()$x, testable_data()$n, collapse = " / "),
      error = conditionMessage
    )
  }
  asks <- function(lines, value, ...) {
    msg <- read_as(lines, "ask", ...)
    str_detect(msg, "unclear which numbers") &&
      str_detect(msg, fixed(paste0("\"", value, "\"")))
  }
  note <- function() output$decimal_mark_note$html
  whole <- c("x,n,refs", "45,\"1,000\",\"3,12\"", "46,\"2,000\",4")
  check("n = 1,000 is asked about", asks(whole, "1,000"))
  check("...next to the setting, above the values as uploaded", {
    str_detect(note(), "unclear which numbers") &&
      !inherits(tryCatch(output$uploaded_data, error = identity), "error") &&
      identical(user_data()$n, c("1,000", "2,000"))
  })
  check("a point makes it 1000", read_as(whole, ".") == "45 1000 / 46 2000")
  # It was read as 3.12, and so a duplicate of any real 3.12.
  check("...and leaves 3,12 as text, and says so", {
    identical(user_data()$refs, c("3,12", "4")) &&
      "3,12" %in% duplicate_count_df()$value &&
      str_detect(note(), "left as text: \"3,12\"")
  })
  check("a comma makes it 1", read_as(whole, ",") == "45 1 / 46 2")
  # 3456 passes any test, so a wrong choice must not go unnoticed.
  check("the note says how the chosen mark reads such numbers", {
    read_as(c("x,n", "3.456,50"), ",") == "3456 50" &&
      str_detect(note(), "decimal comma, as chosen: \"3.456\" is 3456\\.")
  })
  check("numbers with both marks raise no question", {
    read_as(c("x;n", "4.10;1,200.0", "4.20;1.300,0"), "ask") ==
      "4.10 1200 / 4.20 1300"
  })
  check("means of 1,200 and 4,10 are asked about", {
    asks(c("x;n", "1,200;25"), "1,200") && asks(c("x;n", "4,10;25"), "4,10")
  })
  check("a comma makes 1,200 a 1.200", {
    read_as(c("x;n", "1,200;25"), ",") == "1.200 25"
  })
  check("a point makes it 1200", {
    read_as(c("x;n", "1,200;25"), ".") == "1200 25"
  })
  check("neither other values nor the separator settle it", {
    asks(c("x,n", "4.10,1.000"), "1.000") &&
      asks(c("x;n", "4.10;1.000"), "1.000") &&
      asks(c("x,n", "4.10,\"1,000\""), "1,000") &&
      asks(c("x,n", "4.120,25"), "4.120") &&
      asks(c("x\tn", "4.120\t25"), "4.120", ext = ".tsv")
  })
  check("...but the user does", {
    read_as(c("x,n", "4.120,25", "4.1,\"1,000\""), ".") == "4.120 25 / 4.1 1000"
  })
  # It must not be tested as 3.12.
  check("a mean that doesn't fit the chosen mark is refused", {
    msg <- read_as(c("x,n", "\"3,12\",25", "4.10,40"), ".")
    str_detect(msg, "with a decimal point\\. Found: \"3,12\"$")
  })
  check("...also with a decimal comma", {
    msg <- read_as(c("x;n", "4.10;25", "5,30;40"), ",")
    str_detect(msg, "with a decimal comma\\. Found: \"4.10\"$")
  })
  check(
    "items are asked about, too",
    asks(c("x,n,k", "4.10,25,1.000"), "1.000", items_col = "k")
  )
  # They stopped the test of percentages, which ignore them.
  check("...but only if the test uses them", {
    lines <- c("x,sd,n,k", "0.41,0.49,25,\"1,000\"")
    pct <- read_as(lines, "ask", items_col = "k", mean_percent = "Percentage")
    debit <- read_as(lines, "ask", items_col = "k", name_test = "DEBIT")
    pct == "0.41 25" && debit == "0.41 25"
  })
  check("nor does GRIM ask about SDs", {
    lines <- c("x,sd,n", "45,\"1,200\",25")
    read_as(lines, "ask") == "45 25" &&
      asks(lines, "1,200", name_test = "DEBIT")
  })
  check(
    "columns that aren't tested don't stop a test",
    read_as(c("x,n,other", "45,25,\"1,200\""), "ask") == "45 25"
  )
  # Duplicate analysis compares all columns, so it asks about the others, too.
  dup_msg <- function(...) {
    read_as(...)
    tryCatch(
      paste(duplicate_count_df()$value, collapse = " "),
      error = conditionMessage
    )
  }
  other <- c("x,n,other", "45,25,\"1,200\"", "46,1200,7")
  check("...but duplicate analysis asks", {
    str_detect(dup_msg(other, "ask"), "unclear which numbers") &&
      identical(user_data()$other[1], "1,200")
  })
  check("a point makes 1,200 a duplicate of 1200", {
    dup_msg(other, ".")
    counts <- duplicate_count_df()
    identical(counts$value[counts$frequency > 1L], "1200")
  })
  check("a comma doesn't", str_detect(dup_msg(other, ","), "\\b1\\.2\\b"))
  # One word kept the whole column text, where 5.30 and 1,200 matched nothing.
  check("a word in a column doesn't hide its duplicates", {
    lines <- c("x,n,other", "5.30,1200,5.30", "4.10,40,\"1,200\"", "7,9,n.r.")
    asked <- str_detect(dup_msg(lines, "ask"), "unclear which numbers")
    dup_msg(lines, ".")
    counts <- duplicate_count_df()
    asked &&
      identical(sort(counts$value[counts$frequency == 2L]), c("1200", "5.3")) &&
      "n.r." %in% counts$value
  })
  check("a sentence with a number in it raises no question", {
    lines <- c("x,n,note", "45,25,\"1,200 people\"")
    str_detect(dup_msg(lines, "ask"), "1,200 people") && !nzchar(note())
  })
  # 5'11 was read as 511, and 1,2,3 as 123.
  check("heights and lists are no numbers", {
    lines <- c("x,n,height,items", "4.10,511,5'11,\"1,2,3\"", "5.30,123,6'2,4")
    {
      read_as(lines, "ask")
      all(duplicate_count_df()$frequency == 1L)
    } &&
      identical(user_data()$height, c("5'11", "6'2"))
  })
  check("dates, times, and IDs stay as uploaded", {
    read_as(c("x,n,day,time,id,ok", "4.10,25,2026-12-30,10:30,007,T"), "ask")
    identical(
      unlist(user_data()[3:6], use.names = FALSE),
      c("2026-12-30", "10:30", "007", "T")
    )
  })
  check("a word in the column doesn't make 1,200 a bad sample size", {
    msg <- read_as(c("x,n", "4.10,\"1,200\"", "5.30,n.r."), ".")
    str_detect(msg, "Found: \"n.r.\"$")
  })
  check("1,2,3 is not a sample size", {
    msg <- read_as(c("x,n", "4.10,\"1,2,3\""), "ask")
    str_detect(msg, "numbers only\\. Found: \"1,2,3\"$")
  })
  check("a word in an excluded row stops nothing", {
    read_as(c("x;n", "4,10;25", "n.r.;"), ",") == "4.10 25"
  })
  check("the upload page has nothing to say about clear numbers", {
    read_as(c("x,n", "4.10,25"), "ask")
    !nzchar(note())
  })

  # Items only apply where the sidebar shows them. A value left in the hidden
  # field must not inflate `n` for percentages.
  pct <- csv(c("x,n,k", "10.4,23,5"))
  do.call(
    session$setInputs,
    modifyList(
      base,
      list(input_df = upload(pct), mean_percent = "Percentage", items = 5)
    )
  )
  check(
    "hidden items field is ignored for percentages",
    effective_items() == 1L
  )
  check("10.4% at n = 23 stays inconsistent", !tested_df()$consistency)
  session$setInputs(items_col = "k")
  check(
    "the items column is not used for percentages",
    identical(testable_data()$items_averaged, 1L)
  )
  session$setInputs(name_test = "DEBIT", items = NA, items_col = "")
  check(
    "DEBIT is not blocked by the hidden items field",
    effective_items() == 1L
  )

  # Duplicate analysis sees the data as uploaded, without the items moved to
  # `items_averaged`.
  dup <- csv(c("x,n,k,other", "4.10,25,3,75", "5.30,40,2,80"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(dup), items_col = "k"))
  )
  check(
    "upload keeps n and the items column",
    identical(user_data()$n, c(25L, 40L)) && "k" %in% names(user_data())
  )
  check(
    "the test sees the items per row",
    identical(testable_data()$items_averaged, c(3L, 2L))
  )

  # --- UX ------------------------------------------------------------------
  silent <- function(expr) {
    inherits(tryCatch(expr, error = identity), "shiny.silent.error")
  }
  fail_msg <- function(expr) {
    tryCatch(
      {
        expr
        ""
      },
      error = conditionMessage
    )
  }

  # Mapping onto a name the data already uses is explained, not a vctrs error.
  coll <- csv(c("x,mean,n", "1,4.10,25"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(coll), x = "mean"))
  )
  check("column-name collision is a validation message", silent(user_data()))

  # A printed placeholder is a missing value: the row is dropped and counted.
  ph <- csv(c("x,n", "4.10,25", "-,40", "NR,40", "5.30,40"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(ph))))
  check(
    "placeholders are dropped, not fatal",
    nrow(testable_data()) == 2L && n_dropped() == 2L
  )
  check(
    "the summary carries the excluded rows",
    df_audit()$excluded_rows == 2L &&
      "Rows excluded (missing values)" %in%
        names(rename_after_audit(df_audit(), FALSE))
  )
  bad <- csv(c("x,n", "4.10,25", "abc,40"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(bad))))
  check(
    "a non-number is named in the message",
    grepl('"abc"', fail_msg(testable_data()))
  )

  # Mixed precision is pointed out until the user declares one.
  do.call(session$setInputs, modifyList(base, list(input_df = upload(mixed))))
  check(
    "mixed precision gets a note",
    grepl("between 1 and 2", output$precision_note$html)
  )
  session$setInputs(digits_x = 2)
  check(
    "the note goes once precision is declared",
    !nzchar(output$precision_note$html)
  )

  # Verdicts read as words on screen, logical in downloads.
  check(
    "results table labels verdicts",
    "Inconsistent" %in% results_display()$Consistency
  )

  # At n = 1000, every one-decimal mean is attainable: GRIM
  # passes 4.2 whatever the data, and must not display that as an ordinary pass.
  big <- csv(c("x,n", "4.2,1000", "4.10,25"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(big))))
  check(
    "a row that can't fail is labelled as uninformative",
    identical(results_display()$Consistency[1], "Consistent (uninformative)") &&
      is.null(results_display()$Uninformative)
  )
  check(
    "one that can is not",
    identical(results_display()$Consistency[2], "Inconsistent")
  )
  check("downloads say which rows are uninformative", {
    df <- read.csv(output$download_consistency_test)
    identical(df$consistency, c(TRUE, FALSE)) &&
      identical(df$uninformative, c(TRUE, FALSE))
  })

  # One of two rows is informative, and it fails: a rate of 1, not 0.5.
  check("uninformative rows don't count as passes in the summary", {
    df_audit()$testable_cases == 1L &&
      df_audit()$emp_incon == 1 &&
      df_audit()$exp_incon == 0.75 &&
      all.equal(df_audit()$ratio, 1 / 0.75)
  })

  all_big <- csv(c("x,n", "4.2,1000"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(all_big))))
  check(
    "without inconsistent rows, there are no sequences",
    fail_msg(tested_df_seq()) == "No inconsistent cases to disperse from."
  )
  check("...and the summary has no rate", is.na(df_audit()$emp_incon))

  # Sequences step at each row's own precision, not the finest in the data.
  steps <- csv(c("x,n", "4.10,25", "4.5,3"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(steps))))
  check(
    "both rows are flagged",
    identical(tested_df()$consistency, c(FALSE, FALSE))
  )
  seq_digits <- distinct(tested_df_seq(), case, digits_x)
  check(
    "each row is dispersed at its own precision",
    identical(seq_digits$digits_x, c(2L, 1L))
  )
  check(
    "sequence summary has one row per case, in order",
    identical(df_audit_seq()$x, c("4.10", "4.5"))
  )
  # On screen, a mean of 0.456 was rounded to 0.46.
  check("sequence summary shows the means as tested", {
    read_as(c("x,n", "0.456,30", "4.10,25"), "ask")
    str_detect(output$output_df_audit_seq, "0\\.456") &&
      identical(
        read.csv(
          output$download_consistency_test_audit_seq,
          colClasses = "character"
        )$mean,
        c("0.456", "4.10")
      )
  })
  do.call(session$setInputs, modifyList(base, list(input_df = upload(steps))))
  check(
    "sequence plot on mixed precision is a message",
    silent(output$output_plot_seq)
  )

  session$setInputs(dispersion = 150)
  check("dispersion above 100 is refused, not clamped", silent(tested_df_seq()))
  session$setInputs(dispersion = 2.5)
  check(
    "fractional dispersion is refused, not truncated",
    silent(tested_df_seq())
  )

  # The sequence plot only needs one precision where the plot draws one.
  plots <- function(expr) {
    tryCatch(
      {
        expr
        TRUE
      },
      error = function(e) {
        message("Plot failed: ", conditionMessage(e))
        FALSE
      }
    )
  }
  sd_mix <- csv(c("x,sd,n", "4.10,1.20,25", "4.13,1.2,26"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(sd_mix), name_test = "GRIMMER"))
  )
  check(
    "GRIMMER sequences mixing SD precision plot",
    plots(output$output_plot_seq)
  )
  debit_mix <- csv(c("x,sd,n", "0.53,0.20,40", "0.5,0.1,30"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(debit_mix), name_test = "DEBIT"))
  )
  check(
    "DEBIT sequences at mixed precision plot",
    plots(output$output_plot_seq)
  )

  # Restoring zeros in one column must not pad the other. Means are uniformly
  # at 2 dp; one SD lost a zero. With a shared floor, following the note for
  # the SDs tested row 2's mean at 3 dp and flagged it.
  sd_zeros <- csv(c("x,sd,n", "5.19,1.234,21", "3.43,1.23,28", "2.71,2.345,21"))
  do.call(
    session$setInputs,
    modifyList(
      base,
      list(
        input_df = upload(sd_zeros),
        name_test = "GRIMMER",
        decimal_mark = "."
      )
    )
  )
  check(
    "the SD note names the SD setting",
    grepl("places \\(SD\\)", output$precision_note$html) &&
      !grepl("places \\(mean\\)", output$precision_note$html)
  )
  session$setInputs(digits_sd = 3)
  check(
    "restoring SD zeros leaves the means alone",
    all(test_input()$digits_x == 2L)
  )
  check("row 2's mean stays consistent", isTRUE(tested_df()$consistency[2]))

  # Zeros added by a spreadsheet flagged correct means, without a word: 1.71 is
  # consistent at n = 51, but 1.710 is not.
  padded <- c("x;n", "1,710;51", "3,240;50", "0,137;51", "2,200;50")
  read_as(padded, ",")
  check(
    "padded zeros get a note that says what to set",
    isFALSE(tested_df()$consistency[1]) &&
      str_detect(output$precision_note$html, "end in zero at 3") &&
      str_detect(output$precision_note$html, "\\(mean\\).* to 2\\.")
  )
  session$setInputs(digits_x = 2)
  check(
    "...which drops them, but no other decimals",
    identical(test_input()$digits_x, c(2L, 2L, 3L, 2L)) &&
      isTRUE(tested_df()$consistency[1]) &&
      identical(results_display()$Mean, c("1.71", "3.24", "0.137", "2.20"))
  )
  # The note about mixed precision would have said to set it to 3 again.
  check(
    "...and names what doesn't fit the setting",
    str_detect(output$precision_note$html, "1 value\\(s\\) .* more decimal") &&
      !str_detect(output$precision_note$html, "to 3")
  )

  # Duplicate analysis compares `x` / `sd` with the other columns on equal
  # terms: "5.30" kept as text never matched 5.3 typed as a number.
  dup_zeros <- csv(c(
    "x,sd,n,other,other2",
    "5.30,1.20,25,5.30,1.20",
    "4.10,0.80,40,9.99,0.8"
  ))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(dup_zeros)))
  )
  pairs <- duplicate_count_colpair_df()
  shared <- function(a, b) pairs$count[pairs$x == a & pairs$y == b]
  check(
    "duplicates between x and another column are found",
    shared("x", "other") == 1L
  )
  check(
    "duplicates between sd and another column are found",
    shared("sd", "other2") == 2L
  )
  check(
    "the upload itself keeps the zeros",
    identical(user_data()$x[1], "5.30")
  )
  # The other column stayed text if the file was wrongly taken to be European.
  for (lines in list(
    semicolon = c("x;n;other", "4.10;25;4.10", "5.30;40;5.30"),
    comma = c("x,n,other,refs", "4.120,25,4.120,\"2,45\"", "3.455,40,3.455,7")
  )) {
    do.call(
      session$setInputs,
      modifyList(base, list(input_df = upload(csv(lines)), decimal_mark = "."))
    )
    pairs <- duplicate_count_colpair_df()
    check(
      paste("duplicates are found despite a misleading", lines[1]),
      shared("x", "other") == 2L
    )
  }

  # The delimiter comes from the header, not from readr's guess, which failed
  # on these, or from a bare ";" test, which read the TSV as European.
  one_col <- csv(c("a", "1", "2", "1"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(one_col))))
  check("a one-column file is read", identical(user_data()$a, c(1L, 2L, 1L)))
  check(
    "comparing columns in a one-column file is a message",
    silent(output$output_duplicate_count_colpair)
  )
  empty_col <- csv(c("a,b", "x,", "y,"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(empty_col)))
  )
  check(
    "a file with an empty column is read",
    identical(names(user_data()), c("a", "b"))
  )
  tsv <- csv(c("x\tn\tnote; p.3", "4.10\t25\ta", "5.30\t40\tb"), ".tsv")
  do.call(session$setInputs, modifyList(base, list(input_df = upload(tsv))))
  check(
    "a TSV with ';' in its header is not read as European",
    identical(names(user_data()), c("x", "n", "note; p.3")) &&
      identical(user_data()$x, c("4.10", "5.30"))
  )

  # A file downloaded from the app carries a `consistency` column, which made
  # every mapper error. It is recomputed instead.
  redo <- csv(c("x,sd,n,consistency", "0.53,0.50,25,TRUE"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(redo))))
  check(
    "re-uploaded results are tested afresh",
    identical(tested_df()$consistency, FALSE)
  )
  session$setInputs(name_test = "DEBIT")
  check(
    "...by DEBIT too",
    !silent(tested_df()) && is.logical(tested_df()$consistency)
  )

  # A float artefact was tested at 17 decimal places and flagged, though 0.3
  # is consistent at n = 10. It is refused instead, and named.
  float <- csv(c("x,n", "0.30000000000000004,10", "4.1,25"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(float))))
  check(
    "a float artefact is refused and named",
    grepl("0.30000000000000004", fail_msg(testable_data()), fixed = TRUE)
  )

  # The decimal-zeros fields are validated like the other numeric inputs.
  digits_in <- csv(c("x,sd,n", "4.1,1.2,25"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(digits_in), digits_x = 2.9))
  )
  check(
    "a fractional mean floor is refused, not truncated",
    silent(test_input())
  )
  session$setInputs(digits_x = 40)
  check("an absurd mean floor is refused", silent(test_input()))
  session$setInputs(digits_x = NA)
  check("a blank mean floor means none", identical(test_input()$digits_x, 1L))
  session$setInputs(name_test = "GRIMMER", digits_sd = -1)
  check("a negative SD floor is refused", silent(test_input()))
  session$setInputs(name_test = "GRIM")
  check("the hidden SD field doesn't block GRIM", !silent(test_input()))

  # A bad items value is blamed on the items column, not on the sample size.
  zero_items <- csv(c("x,n,k", "4.10,25,0", "5.30,40,2.5", "5.30,40,"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(zero_items), items_col = "k"))
  )
  items_msg <- fail_msg(testable_data())
  check(
    "the items column is named, with its bad values",
    grepl('items column ("k")', items_msg, fixed = TRUE) &&
      grepl('"0", "2.5"', items_msg, fixed = TRUE)
  )

  # Percentages are labelled as such in the sequence tables too.
  pct_seq <- csv(c("x,n", "10.4,23"))
  do.call(
    session$setInputs,
    modifyList(
      base,
      list(input_df = upload(pct_seq), mean_percent = "Percentage")
    )
  )
  check(
    "sequence summary says Percentage, not Mean",
    grepl("Hits for Percentage", output$output_df_audit_seq) &&
      !grepl("Mean", output$output_df_audit_seq)
  )
  check(
    "sequence results name the varied percentage",
    "Percentage" %in%
      results_seq_display()$Variable &&
      !"Mean" %in% results_seq_display()$Variable
  )

  # A header without rows is explained, not a raw error in the summaries.
  header_only <- csv("x,n")
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(header_only)))
  )
  check(
    "a header-only file is a message",
    silent(output$output_duplicate_count_summary) &&
      silent(output$output_duplicate_tally_summary)
  )

  # Long tables are paged; short ones look as before. Rows keep their order,
  # which the case numbers of the sequences refer to.
  long <- csv(c("x,n", paste0("4.", 10:49, ",25")))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(long))))
  paged <- function(df) long_table(df)$x$options
  check("a long table gets a pager", identical(paged(user_data())$dom, "ftip"))
  check("a short table does not", identical(paged(head(user_data()))$dom, "t"))
  check("rows are not re-sorted", identical(paged(user_data())$order, list()))
  check(
    "paged tables render",
    !inherits(tryCatch(output$uploaded_data, error = identity), "error") &&
      !inherits(tryCatch(output$output_df, error = identity), "error") &&
      !inherits(tryCatch(output$output_df_seq, error = identity), "error")
  )

  # Other columns may share a label with a tested one. It was a raw error.
  labels <- csv(c("x,n,N,mean,id,ID", "4.10,25,100,9,1,2", "5.30,40,100,8,1,2"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(labels))))
  check(
    "columns named like a label are kept apart",
    identical(results_display()$Mean, c("4.10", "5.30")) &&
      identical(results_display()$N, c(25L, 40L)) &&
      all(c("N.1", "Mean.1", "Id", "Id.1") %in% names(results_display()))
  )
  check("...in the download, too", {
    nrow(read.csv(output$download_consistency_test)) == 2L
  })

  # Excel on Windows doesn't always write UTF-8.
  latin1 <- tempfile(fileext = ".csv")
  writeLines(
    iconv(c("Gr\u00f6\u00dfe;x;n", "M\u00fcller;4,10;25"), "UTF-8", "latin1"),
    latin1,
    useBytes = TRUE
  )
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(latin1), decimal_mark = ","))
  )
  check(
    "a Latin-1 file is read",
    identical(names(user_data())[1], "Gr\u00f6\u00dfe") &&
      identical(user_data()[[1]], "M\u00fcller") &&
      nrow(duplicate_count_df()) == 3L
  )

  # Decimal commas in a tab-separated file: 4,10 was read as 410.
  tsv_euro <- csv(c("x\tn\tother", "4,10\t25\t4,10", "5,30\t40\t5,3"), ".tsv")
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(tsv_euro), decimal_mark = ","))
  )
  check(
    "a TSV with decimal commas is read as such",
    identical(user_data()$x, c("4.10", "5.30")) &&
      identical(user_data()$other, c(4.1, 5.3))
  )

  quoted <- csv(c("x;n;\"note, a, b\"", "4,10;25;q"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(quoted), decimal_mark = ","))
  )
  check(
    "commas in a quoted column name are not delimiters",
    identical(names(user_data()), c("x", "n", "note, a, b"))
  )

  # A key column can't double as the items column. It was a raw error.
  session$setInputs(items_col = "n")
  check("n as the items column is a message", silent(testable_data()))

  # 4.10 is consistent at n = 29, but not at the 28 it was cut to.
  artefact <- csv(c("x,n", "4.10,28.999999999999996"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(artefact)))
  )
  check(
    "a float artefact in n is rounded, not truncated",
    testable_data()$n == 29 && tested_df()$consistency
  )

  # It was a raw error, and later read as 25, although it has no decimal comma.
  n_text <- csv(c("x;sd;n;k", "4,10;1,20;25.0;4", "5,30;0,80;40;2.0"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(n_text), decimal_mark = ","))
  )
  check(
    "n as 25.0 next to decimal commas is refused",
    str_detect(fail_msg(testable_data()), "decimal comma\\. Found: \"25.0\"$")
  )
  n_point <- csv(c("x;n;k", "4.10;25.0;4.0", "5.30;40;2"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(n_point), items_col = "k"))
  )
  check(
    "next to decimal points, 25.0 and 4.0 are counts",
    identical(testable_data()$n, c(25L, 40L)) &&
      identical(testable_data()$items_averaged, c(4L, 2L))
  )
  words <- csv(c("x,n,k", "4.10,25,four", "5.30,40,2"))
  do.call(session$setInputs, list(input_df = upload(words)))
  check(
    "items in words are still refused",
    str_detect(fail_msg(testable_data()), "\"k\" column .* Found: \"four\"$")
  )

  # One column for two roles kept the previous results on screen, unexplained.
  # `silent()` can't tell: a cancelled output passes it, too.
  twice <- csv(c("mean,stdev,n", "4.10,1.20,25", "5.30,0.80,40"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(twice), x = "mean", sd = "stdev"))
  )
  check("two roles, two columns", identical(tested_df()$x, c(4.1, 5.3)))
  session$setInputs(x = "stdev")
  check(
    "one column for two roles is a message",
    str_detect(fail_msg(tested_df()), "\"stdev\" is chosen more than once")
  )
  session$setInputs(sd = "")
  check("...until the other role is cleared", tested_df()$x[1] == 1.2)
  session$setInputs(items_col = "stdev")
  check(
    "a renamed key column as the items column is explained, too",
    str_detect(fail_msg(testable_data()), "\"stdev\" column can't be the items")
  )

  # "(none)" was ignored if the file had a column by the key's own name.
  named_like_keys <- csv(c("x,sd,n", "4.10,1.20,25"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(named_like_keys), x = "", sd = ""))
  )
  check(
    "an `x` column isn't tested if none is chosen",
    str_detect(fail_msg(tested_df()), "needs a \"x\" column")
  )
  check(
    "...but stays in the data",
    identical(names(user_data()), c("x", "sd", "n"))
  )
  session$setInputs(x = "x")
  check("GRIM needs no SD column", isFALSE(tested_df()$consistency))
  session$setInputs(name_test = "GRIMMER")
  check(
    "GRIMMER does, and an `sd` column that isn't chosen won't do",
    str_detect(fail_msg(tested_df()), "needs a \"sd\" column")
  )

  # Beyond n = 95, two decimal places pass GRIM anyway. They counted as hits.
  near_100 <- csv(c("x,n", "4.17,97"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(near_100)))
  )
  shown <- filter(results_seq_display(), Variable == "N")$Consistency
  check(
    "GRIM is uninformative for some neighbors of n = 97",
    sum(shown == "Consistent (uninformative)") == 4L
  )
  check(
    "uninformative neighbors are no hits",
    df_audit_seq()$hits_n == sum(shown == "Consistent") &&
      df_audit_seq()$hits_total == 16L &&
      df_audit_seq()$diff_n_down == -2L
  )
  check(
    "downloaded sequences say which rows are uninformative",
    sum(read.csv(output$download_consistency_test_seq)$uninformative) == 4L
  )

  # The app's own settings must not replace an uploaded column.
  own_settings <- csv(c(
    "x,n,rounding,data_type,app_version",
    "4.10,25,half-up,likert,7"
  ))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(own_settings)))
  )
  check("uploaded columns named like a setting survive the download", {
    df <- read.csv(output$download_consistency_test)
    df$rounding == "half-up" &&
      df$test_rounding == "up_or_down" &&
      df$data_type == "likert" &&
      df$test_data_type == "integer" &&
      df$app_version == 7 &&
      df$scrutiny_app_version == app_version
  })

  # GRIM and DEBIT have no `reason`, and dropped an uploaded one.
  own_reason <- csv(c("x,sd,n,reason", "0.41,0.49,25,typo?"))
  reasons <- function(path, name_test) {
    do.call(
      session$setInputs,
      modifyList(base, list(input_df = upload(path), name_test = name_test))
    )
    df <- read.csv(output$download_consistency_test)
    unlist(df[startsWith(names(df), "reason")])
  }
  check("an uploaded reason column survives the download", {
    reasons(own_reason, "GRIM") == "typo?" &&
      reasons(own_reason, "DEBIT") == "typo?" &&
      identical(
        reasons(own_reason, "GRIMMER"),
        c(reason = "GRIM inconsistent", reason_1 = "typo?")
      )
  })
  old_reason <- csv(c(
    "x,sd,n,consistency,reason",
    "0.41,0.49,25,TRUE,Passed all"
  ))
  check(
    "...unless it explains an earlier verdict",
    is.null(reasons(old_reason, "GRIM"))
  )
  # Such columns were taken for results of an earlier test, whatever they held.
  check("the user's own columns named like results survive the download", {
    lines <- c("x,n,consistency,reason,digits_x", "4.10,25,0.83,typo?,7")
    read_as(lines, "ask")
    df <- read.csv(output$download_consistency_test)
    isFALSE(df$consistency) &&
      df$consistency_1 == 0.83 &&
      df$reason == "typo?" &&
      df$decimal_places_mean == 2 &&
      df$decimal_places_mean_1 == 7
  })

  # Case numbers are rows of the upload, also after rows were excluded.
  gaps <- csv(c("label,x,n", "a,,25", "b,5.30,40", "c,,10", "d,4.10,25"))
  do.call(session$setInputs, modifyList(base, list(input_df = upload(gaps))))
  check(
    "results are numbered as in the upload",
    identical(results_display()$Case, c(2L, 4L))
  )
  check(
    "sequences and their summary use the same numbers",
    identical(unique(tested_df_seq()$case), 4L) &&
      identical(df_audit_seq()$case, 4L)
  )

  # Downloads record what is needed to reproduce them, and can be re-uploaded.
  session$setInputs(rounding = "Down")
  files <- c(
    output$download_consistency_test,
    output$download_consistency_test_summary,
    output$download_consistency_test_seq,
    output$download_consistency_test_audit_seq
  )
  check(
    "every test download records its settings and versions",
    all(vapply(files, FUN.VALUE = TRUE, \(file) {
      df <- read.csv(file)
      all(
        df$test_rounding == "down",
        df$test_data_type == "integer",
        df$scrutiny_app_version == app_version,
        df$scrutiny_version == as.character(packageVersion("scrutiny"))
      )
    }))
  )
  session$setInputs(
    input_df = upload(output$download_consistency_test),
    x = "mean",
    rounding = "Up"
  )
  check(
    "a download can be uploaded and tested again",
    all(read.csv(output$download_consistency_test)$test_rounding == "up")
  )

  # Without the mark, Excel on Windows garbles umlauts. With it, the first column
  # must keep its name, also if it is quoted and has a delimiter in it.
  check("downloads have a byte order mark, which does no harm in an upload", {
    lines <- c("\ufeff\"Größe, cm\";x;n", "Übung – 1;4.10;25")
    read_as(lines, "ask")
    names_read <- names(user_data())
    file <- output$download_consistency_test
    session$setInputs(input_df = upload(file), x = "mean")
    identical(names_read, c("Größe, cm", "x", "n")) &&
      identical(readBin(file, "raw", 3), as.raw(c(0xef, 0xbb, 0xbf))) &&
      identical(names(raw_data())[1], "case") &&
      identical(tested_df()$grosse_cm, "Übung – 1")
  })

  # Its `type` was ignored, so that correct means of continuous data were flagged.
  from_inspect <- c(
    "label,type,mean,sd,n,test,consistent,inconsistency",
    "a,Any mean,4.13,1.20,25,Bounds,TRUE,",
    "b,Any mean,4.13,1.20,,Bounds,NA,",
    "c,Percentage,45.5,,22,GRIM,TRUE,",
    "d,Percentage,45.4,,22,GRIM,FALSE,Percentage fails GRIM",
    "e,Whole-number mean,4.12,1.20,25,GRIM+GRIMMER,TRUE,"
  )
  check("a file from the INSPECT-SR app gets a note on types that don't fit", {
    read_as(from_inspect, "ask", x = "mean")
    as_means <- output$inspect_types_note$html
    session$setInputs(mean_percent = "Percentage")
    as_percentages <- output$inspect_types_note$html
    str_detect(as_means, "1 row\\(s\\) have the type \"Any mean\"") &&
      str_detect(as_means, "2 row\\(s\\) have the type \"Percentage\"") &&
      !str_detect(as_means, "Whole-number mean") &&
      str_detect(as_percentages, "1 row\\(s\\) .*\"Whole-number mean\"") &&
      !str_detect(as_percentages, "type \"Percentage\"")
  })
  check("...but the user's own `type` column doesn't", {
    read_as(c("x,n,type", "4.10,25,Percentage"), "ask")
    is.null(output$inspect_types_note)
  })

  # The app asked how to read three decimal places that it had written itself.
  for (name_test in c("GRIM", "GRIMMER")) {
    read_as(c("x,sd,n", "3.456,1.234,50"), ".", name_test = name_test)
    own_download <- output$download_consistency_test
    session$setInputs(
      input_df = upload(own_download),
      x = "mean",
      decimal_mark = "ask"
    )
    check(
      paste("means in a", name_test, "download are read without asking"),
      identical(tested_df()$x, 3.456) && test_input()$digits_x == 3L
    )
  }
  check("...as are SDs, if they were tested", tested_df()$sd == 1.234)
  # A spreadsheet that writes decimal commas may have saved the file since.
  resaved <- readLines(own_download) |>
    str_replace_all(c("," = ";", "(\\d)\\.(\\d{3};)" = "\\1,\\2"))
  session$setInputs(input_df = upload(csv(resaved)))
  check(
    "...but not if other software has rewritten them",
    str_detect(fail_msg(tested_df()), "unclear which numbers .*\"3,456\"")
  )

  # Two hits or twenty: the summary didn't say how far the search went.
  read_as(
    c("x,sd,n,k", "4.1,1.2,25,1"),
    ".",
    name_test = "GRIMMER",
    digits_x = 2,
    items_col = "k",
    dispersion = 3
  )
  check("downloads record all settings that affect them", {
    by_case <- read.csv(output$download_consistency_test_summary)
    seqs <- read.csv(output$download_consistency_test_audit_seq)
    by_case$test_decimal_mark == "point" &&
      by_case$test_items_averaged == "k" &&
      by_case$test_decimal_places_mean == 2 &&
      by_case$test_decimal_places_sd == 0 &&
      is.null(by_case$test_dispersion) &&
      seqs$test_dispersion == 3
  })
  check("...also those of duplicate analysis", {
    files <- c(
      output$download_duplicate_count,
      output$download_duplicate_count_audit,
      output$download_duplicate_count_colpair,
      output$download_duplicate_count_colpair_audit,
      output$download_duplicate_tally,
      output$download_duplicate_tally_audit
    )
    all(vapply(files, FUN.VALUE = TRUE, \(file) {
      all(read.csv(file)$test_decimal_mark == "point")
    }))
  })

  # Without the count, one of two cases made a rate of 1.
  read_as(c("x,sd,n", "0.41,0.49,25", "0.5,0.5,1"), "ask", name_test = "DEBIT")
  check(
    "DEBIT's summary says how many cases its rate covers",
    df_audit()$all_cases == 2L &&
      df_audit()$testable_cases == 1L &&
      df_audit()$emp_incon == 1
  )

  # Columns from the first download piled up next to the new ones.
  first <- c("case,x,sd,n", "a,4.10,1.20,25", "b,5.30,0.80,40")
  for (name_test in c("GRIM", "GRIMMER")) {
    do.call(
      session$setInputs,
      modifyList(
        base,
        list(input_df = upload(csv(first)), name_test = name_test)
      )
    )
    once <- read.csv(output$download_consistency_test)
    session$setInputs(
      input_df = upload(output$download_consistency_test),
      x = "mean"
    )
    twice_tested <- read.csv(output$download_consistency_test)
    check(
      paste("testing a", name_test, "download again adds no columns"),
      setequal(names(once), names(twice_tested)) &&
        identical(twice_tested$case_1, c("a", "b")) &&
        identical(once[names(twice_tested)], twice_tested)
    )
  }

  # GRIMMER can't fail an SD without decimals at n = 5000, but one with two.
  big_sd <- csv(c("x,sd,n", "45.2,12,5000", "4.21,1.23,5000", "4.10,1.20,25"))
  do.call(
    session$setInputs,
    modifyList(base, list(input_df = upload(big_sd), name_test = "GRIMMER"))
  )
  check(
    "an uninformative GRIMMER row is labelled, not counted, and downloaded",
    identical(
      results_display()$Consistency,
      c("Consistent (uninformative)", "Consistent", "Inconsistent")
    ) &&
      df_audit()$testable_cases == 2L &&
      df_audit()$emp_incon == 0.5 &&
      identical(
        read.csv(output$download_consistency_test)$uninformative,
        c(TRUE, FALSE, FALSE)
      )
  )

  # A percentage of 145.5 passed GRIM.
  for (name_test in c("GRIM", "DEBIT")) {
    check(paste(name_test, "refuses percentages outside 0 to 100"), {
      lines <- c("x,sd,n", "145.5,51.0,22", "-4.5,51.0,22", "45.5,51.0,22")
      read_as(lines, "ask", name_test = name_test, mean_percent = "Percentage")
      str_detect(
        fail_msg(tested_df()),
        "between 0 and 100\\. Found: \"145.5\", \"-4.5\"$"
      )
    })
  }
  # An SD of 150 got the advice to choose "Percentage", which was chosen.
  check("DEBIT refuses SDs of percentages outside 0 to 100", {
    lines <- c("x,sd,n", "45.5,150,22", "45.5,-5.0,22", "45.5,51.0,22")
    read_as(lines, "ask", name_test = "DEBIT", mean_percent = "Percentage")
    str_detect(
      fail_msg(tested_df()),
      "SDs of percentages must be between 0 and 100\\. Found: \"150\", \"-5.0\"$"
    )
  })
  check("...but not 0, 100, or any mean", {
    lines <- c("x,sd,n", "0,0,22", "100,0,22")
    read_as(lines, "ask", mean_percent = "Percentage")
    ends <- tested_df()$consistency
    read_as(c("x,n", "145.5,22", "-4.5,22"), "ask")
    all(ends, tested_df()$consistency)
  })

  # 10 of 22 people have sample SD 0.51 and population SD 0.498. The standard error
  # is 0.11. Five whole numbers with mean 3.0 can have SD 1.90 only if it is a
  # population SD or a standard error.
  passes_as <- function(lines, name_test, ...) {
    vapply(sd_meanings, USE.NAMES = FALSE, FUN.VALUE = TRUE, \(sd_meaning) {
      read_as(lines, "ask", name_test = name_test, sd_meaning = sd_meaning, ...)
      tested_df()$consistency
    })
  }
  check("the kind of SD decides, in DEBIT", {
    identical(
      passes_as(c("x,sd,n", "0.455,0.498,22"), "DEBIT"),
      c(FALSE, TRUE, TRUE, FALSE)
    )
  })
  check("...and in GRIMMER", {
    identical(
      passes_as(c("x,sd,n", "2.0,0.58,3"), "GRIMMER"),
      c(FALSE, FALSE, FALSE, TRUE)
    ) &&
      identical(
        passes_as(c("x,sd,n", "3.0,1.90,5"), "GRIMMER"),
        c(FALSE, TRUE, TRUE, TRUE)
      )
  })
  check("...in dispersed sequences and their plot, too", {
    # As a sample SD, 1.87 would be the hit in GRIMMER, and DEBIT had none.
    hits <- function(line, name_test) {
      read_as(
        c("x,sd,n", line),
        "ask",
        name_test = name_test,
        sd_meaning = "sd_pop"
      )
      stopifnot(plots(output$output_plot_seq))
      filter(tested_df_seq(), consistency, var == "sd")$sd
    }
    isTRUE(all.equal(hits("0.455,0.45,22", "DEBIT"), 0.5)) &&
      isTRUE(all.equal(hits("3.0,1.85,5", "GRIMMER"), 1.9))
  })
  check("...and in what is uninformative", {
    n_informative <- function(sd_meaning) {
      read_as(
        c("x,sd,n", "4.2,1.3,100"),
        "ask",
        name_test = "GRIMMER",
        sd_meaning = sd_meaning
      )
      df_audit()$testable_cases
    }
    n_informative("sd_sample") == 1L &&
      n_informative("se") == 0L &&
      results_display()$Consistency == "Consistent (uninformative)" &&
      read.csv(output$download_consistency_test)$uninformative
  })
  check("downloads record the kind of SD, if it was tested", {
    files <- c(
      output$download_consistency_test,
      output$download_consistency_test_summary
    )
    recorded <- vapply(files, \(file) read.csv(file)$test_sd_meaning, "")
    session$setInputs(name_test = "GRIM")
    all(recorded == "se") &&
      is.null(read.csv(output$download_consistency_test)$test_sd_meaning)
  })

  # DEBIT refused percentages. Their SDs may be on either scale.
  debit_pct <- c(
    "x,sd,n",
    "45.5,51.0,22",
    "45.5,0.51,22",
    "45.5,51,22",
    "45.5,1,22",
    "45.5,12.0,22",
    "45.5,0.12,22"
  )
  read_as(debit_pct, "ask", name_test = "DEBIT", mean_percent = "Percentage")
  check("DEBIT tests percentages, with SDs on either scale", {
    identical(tested_df()$consistency, c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  })
  check("...and shows them as reported", {
    df <- results_display()
    file <- read.csv(
      output$download_consistency_test,
      colClasses = "character"
    )
    sds <- c("51.0", "0.51", "51", "1", "12.0", "0.12")
    all(df$Percentage == "45.5", file$percentage == "45.5") &&
      identical(df$SD, sds) &&
      identical(file$sd, sds) &&
      all(df$`Decimal places (percentage)` == 1L) &&
      identical(df$`Decimal places (SD)`, c(1L, 2L, 0L, 0L, 1L, 2L)) &&
      !str_detect(output$precision_note$html, "decimal places? .*percent")
  })
  check("...also in dispersed sequences, in steps of the reported decimals", {
    varied <- function(case, var) {
      df <- filter(results_seq_display(), Case == case, Variable == var)
      df[[var]]
    }
    identical(varied(5L, "Percentage")[1:2], c("45.0", "45.1")) &&
      identical(varied(5L, "SD")[5:6], c("11.9", "12.1")) &&
      identical(varied(6L, "SD")[5:6], c("0.11", "0.13")) &&
      identical(varied(4L, "SD")[1:2], c("0", "2")) &&
      identical(df_audit_seq()$x, rep("45.5", 3L)) &&
      identical(df_audit_seq()$sd, c("1", "12.0", "0.12"))
  })
  check("...the summary, on one scale", {
    df <- rename_after_audit(df_audit(), percent())
    isTRUE(all.equal(df$`Mean of percentages`, 45.5)) &&
      isTRUE(all.equal(
        df$`Mean of SDs (percentage points)`,
        mean(c(51, 51, 51, 1, 12, 12))
      ))
  })
  check("...and the plots", {
    plots(output$output_plot) && plots(output$output_plot_seq)
  })
  check("means are still not taken for percentages", {
    session$setInputs(mean_percent = "Mean")
    str_detect(fail_msg(tested_df()), "only works .* choose \"Percentage\"")
  })

  # Typeset numbers blocked the whole table. A lone dash is still a missing value.
  typeset <- c(
    "x,n,other",
    "\u22125.20,30,-5.2",
    "5\u00b720,30,\u20115.2",
    "1\u00b7200,30,7",
    "\u2212,30,8",
    "\u2013,30,9"
  )
  for (mark in c("ask", ".")) {
    check(paste("typeset numbers are tested, decimal mark:", mark), {
      read_as(typeset, mark) == "-5.20 30 / 5.20 30 / 1.200 30" &&
        identical(test_input()$digits_x, c(2L, 2L, 3L)) &&
        n_dropped() == 2L
    })
  }
  check("a raised point isn't a thousands separator in a comma file", {
    read_as(c("x;n", "1\u00b7200;30"), ",") == "1.200 30" && !nzchar(note())
  })
  check("duplicates are found despite typesetting", {
    read_as(typeset, "ask")
    counts <- duplicate_count_df()
    found <- match(c("-5.2", "5.2", "1.2"), counts$value)
    identical(counts$frequency[found], c(3L, 1L, 1L))
  })

  # Five ratings from 1 to 5 with mean 3 have an SD of at most 2.
  limits <- c(
    "x,sd,n,lo,hi,k",
    "3.0,2.00,5,1,5,1",
    "3.0,2.24,5,1,5,1",
    "5.4,0.55,5,1,5,1",
    "3.0,2.24,5,1,,1",
    "3.0,2.24,5,,,1"
  )
  bounded <- function(lines, ...) {
    read_as(lines, "ask", min_col = "lo", max_col = "hi", ...)
  }
  bounded(limits, name_test = "GRIMMER")
  verdicts <- c("Passed", "SD too high", "Mean out of bounds", "Passed", NA)
  check("means and SDs are checked against the bounds of their row", {
    identical(results_display()$Bounds, verdicts) &&
      identical(read.csv(output$download_consistency_test)$bounds, verdicts)
  })
  check("...which leaves the other verdicts and the row count alone", {
    all(tested_df()$consistency) &&
      df_audit()$incon_cases == 0L &&
      n_dropped() == 0L
  })
  check("...and is counted in the summary", {
    df <- rename_after_audit(df_audit(), FALSE)
    df$`Cases checked against bounds` == 4L && df$`Cases out of bounds` == 2L
  })
  check("downloads name the columns with the bounds", {
    df <- read.csv(output$download_consistency_test)
    identical(unique(df$test_minimum), "lo") &&
      identical(unique(df$test_maximum), "hi")
  })
  check("GRIM only checks the mean", {
    session$setInputs(name_test = "GRIM")
    identical(
      results_display()$Bounds,
      c("Passed", "Passed", "Mean out of bounds", "Passed", NA)
    )
  })
  check("DEBIT and percentages ignore the bounds, even unusable ones", {
    lines <- c("x,sd,n,lo,hi", "0.455,0.51,22,9,a")
    bounded(lines, name_test = "DEBIT")
    debit <- names(results_display())
    bounded(lines, mean_percent = "Percentage")
    !"Bounds" %in% c(debit, names(results_display()))
  })
  # An SD of 1.90 passes GRIMMER only as a population SD, where the limit is 1.79.
  check("an SD must pass GRIMMER and the bounds as the same kind of SD", {
    lines <- c("x,sd,n,lo,hi", "3.0,1.90,5,1,5")
    kinds <- vapply(sd_meanings[1:3], FUN.VALUE = "", \(sd_meaning) {
      bounded(lines, name_test = "GRIMMER", sd_meaning = sd_meaning)
      paste(tested_df()$consistency, results_display()$Bounds)
    })
    identical(
      unname(kinds),
      c(
        "FALSE Passed",
        "TRUE SD too high",
        "TRUE SD too high as a population SD"
      )
    )
  })
  check("items count for the highest SD", {
    lines <- c("x,sd,n,lo,hi,k", "3.0,2.24,5,1,5,2")
    bounded(lines, name_test = "GRIMMER", items_col = "k")
    results_display()$Bounds == "SD too high"
  })
  check("unusable bounds are explained", {
    bounds_msg <- function(lo, hi, min_col = "lo") {
      lines <- c("x,n,lo,hi", paste("3.0,5", lo, hi, sep = ","))
      read_as(lines, "ask", min_col = min_col, max_col = "hi")
      fail_msg(tested_df())
    }
    all(
      str_detect(bounds_msg("a", "5"), "\"lo\" column .* Found: \"a\"$"),
      str_detect(bounds_msg("1.000", "5"), "unclear which .*\"1.000\""),
      str_detect(bounds_msg("5", "1"), "minimum can't .* Found: \"5 to 1\"$"),
      str_detect(bounds_msg("1", "5", "n"), "\"n\" column can't be the min"),
      str_detect(bounds_msg("1", "5", "hi"), "\"hi\" column can't be the min")
    )
  })

  # Integers overflow at 2.1 billion. The SD of 0 made it a raw error.
  check("a very large mean times n doesn't stop GRIMMER", {
    read_as(
      c("x,sd,n", "100000.00,0.00,50000", "5.20,2.53,30"),
      "ask",
      name_test = "GRIMMER"
    )
    identical(tested_df()$consistency, c(TRUE, FALSE)) &&
      identical(results_display()$N, c(50000L, 30L))
  })

  # What the app adds to a download doesn't pile up if it is tested again.
  check("testing a download with all of these again adds no columns", {
    bounded(limits, name_test = "GRIMMER", sd_meaning = "sd_pop")
    once <- read.csv(output$download_consistency_test)
    session$setInputs(
      input_df = upload(output$download_consistency_test),
      x = "mean"
    )
    twice_tested <- read.csv(output$download_consistency_test)
    setequal(names(once), names(twice_tested)) &&
      identical(once[names(twice_tested)], twice_tested)
  })
  check("a column of the user's own called bounds survives", {
    read_as(c("x,sd,n,bounds", "5.20,2.54,30,1-7"), "ask", name_test = "GRIMMER")
    read.csv(output$download_consistency_test)$bounds == "1-7"
  })

  # A non-breaking space was reported as if 5.20 weren't a number.
  check("numbers with invisible characters around them are tested", {
    lines <- c(
      "x,n,other",
      "\u00a05.20,30\u200b,\u20095.2",
      "4.10\u202f,\ufeff25,7",
      "\u00a0,30,8",
      "NR\u00a0,30,9"
    )
    read_as(lines, "ask") == "5.20 30 / 4.10 25" &&
      identical(test_input()$digits_x, c(2L, 2L)) &&
      n_dropped() == 2L &&
      max(duplicate_count_df()$frequency) == 3L
  })
  check("...but not with a soft hyphen, which may be a minus sign", {
    msg <- read_as(c("x,n", "\u00ad5.20,30"), "ask")
    str_detect(msg, "numbers only\\. Found: \"\u00ad5.20\"$")
  })

  # scrutiny refuses to test some large numbers. One of them stopped all tests.
  dropped_note <- function() {
    str_squish(str_remove_all(output$dropped_rows_note$html, "<[^>]*>"))
  }
  check("GRIMMER leaves out a row that it can't test, and only that one", {
    lines <- c(
      "x,sd,n",
      ",1.20,30",
      "5.20,2.54,30",
      "45.23,12.34,200000000",
      "4.10,1.20,25"
    )
    read_as(lines, "ask", name_test = "GRIMMER")
    identical(results_display()$Case, c(2L, 4L)) &&
      identical(
        results_display()$Consistency,
        c("Consistent", "Inconsistent")
      ) &&
      identical(unique(tested_df_seq()$case), 4L)
  })
  check("...and says which one and why, apart from missing values", {
    str_detect(dropped_note(), "1 of 4 row\\(s\\) .* value was missing\\. ") &&
      str_detect(
        dropped_note(),
        "1 of 4 .* GRIMMER can't test them: case 3 \\(n is too large for GRIMMER\\)"
      ) &&
      str_detect(dropped_note(), "remaining 2 row\\(s\\) only\\.$")
  })
  check("...and counts it in the summary, also apart from them", {
    df <- rename_after_audit(df_audit(), FALSE)
    df$`Rows excluded (missing values)` == 1L &&
      df$`Rows excluded (could not be tested)` == 1L &&
      df$`All cases` == 2L &&
      nrow(read.csv(output$download_consistency_test)) == 2L
  })
  check("...unless there is none", {
    read_as(c("x,sd,n", "4.10,1.20,25"), "ask", name_test = "GRIMMER")
    !"refused_rows" %in% names(df_audit()) && is.null(output$dropped_rows_note)
  })
  # The bounds must stay with their rows.
  check("...and doesn't shift the bounds", {
    lines <- c("x,n,lo,hi", "4.10,3e13,1,2", "4.10,25,1,2", "4.10,25,1,5")
    read_as(lines, "ask", min_col = "lo", max_col = "hi")
    identical(results_display()$Bounds, c("Mean out of bounds", "Passed"))
  })
  for (name_test in c("GRIM", "DEBIT")) {
    check(paste(name_test, "leaves out percentages that it can't test"), {
      lines <- c(
        "x,sd,n",
        "45.5,0.51,22",
        "45.454545455,0.498,22000",
        "10.4,0.12,23"
      )
      read_as(lines, "ask", name_test = name_test, mean_percent = "Percentage")
      identical(tested_df()$consistency, c(TRUE, FALSE)) &&
        identical(results_display()$Case, c(1L, 3L)) &&
        str_detect(dropped_note(), "case 2 \\(x times the sample size is too")
    })
  }
  check("if no row can be tested, a message says why", {
    read_as(c("x,sd,n", "45.23,12.34,2e8"), "ask", name_test = "GRIMMER")
    silent(output$output_df) &&
      str_detect(fail_msg(tested_df()), "any of the rows: case 1 \\(n is too")
  })
  # An SD of 0.48 is too low for this mean, but the test of 0.50 is refused.
  check("cases without dispersed sequences are named", {
    lines <- c("x,sd,n", "4.10,1.20,25", "4.50,0.48,2e8")
    read_as(lines, "ask", name_test = "GRIMMER")
    seq_note <- output$refused_seq_note$html
    both_fail <- !any(tested_df()$consistency)
    cases <- unique(tested_df_seq()$case)
    read_as(lines[-2], "ask", name_test = "GRIMMER")
    both_fail &&
      identical(cases, 1L) &&
      str_detect(seq_note, "sequences for case 2 \\(n is too large") &&
      str_detect(fail_msg(tested_df_seq()), "sequences for case 1 \\(n is too")
  })
  # It was labelled "Consistent (uninformative)".
  check("a negative SD is inconsistent, even where others can't fail", {
    read_as(c("x,sd,n", "5,-1,1000", "5,1,1000"), "ask", name_test = "GRIMMER")
    identical(
      results_display()$Consistency,
      c("Inconsistent", "Consistent (uninformative)")
    )
  })

  # 10 of 22 people. The standard error is 10.87 from the sample SD and 10.62 from
  # the textbook formula.
  textbook <- c("x,sd,n", "45.5,10.9,22", "45.5,10.6,22", "45.5,10.4,22")
  as_se <- function(lines, mean_percent, ...) {
    read_as(
      lines,
      "ask",
      name_test = "DEBIT",
      mean_percent = mean_percent,
      sd_meaning = "se",
      ...
    )
    tested_df()$consistency
  }
  check("DEBIT accepts the textbook standard error, too", {
    proportions <- c(
      "x,sd,n",
      "0.455,0.109,22",
      "0.455,0.106,22",
      "0.455,0.104,22"
    )
    identical(as_se(proportions, "Mean"), c(TRUE, TRUE, FALSE)) &&
      identical(as_se(textbook, "Percentage"), c(TRUE, TRUE, FALSE))
  })
  check("...also in the summary and in dispersed sequences", {
    hits <- filter(results_seq_display(), Consistency == "Consistent")
    df_audit()$incon_cases == 1L &&
      isTRUE(all.equal(df_audit()$emp_incon, 1 / 3)) &&
      identical(hits$SD[hits$Variable == "SD"], c("10.6", "10.9")) &&
      df_audit_seq()$hits_sd == 2L &&
      df_audit_seq()$diff_sd_up == 2L
  })
  # 1 of 100. As a proportion, 0.995 could not be right.
  check("...and to find out the scale of a standard error", {
    as_se(c("x,sd,n", "1.0,0.995,100"), "Percentage") &&
      identical(mapper_input()$sd_in_points, TRUE) &&
      identical(results_display()$SD, "0.995")
  })
  check("...with the rounding method that was chosen", {
    # The ceiling of 45.4545 is 45.46.
    lines <- c("x,sd,n", "45.45,10.62,22", "45.46,10.62,22")
    identical(as_se(lines, "Percentage"), c(TRUE, FALSE)) &&
      identical(
        as_se(lines, "Percentage", rounding = "Ceiling"),
        c(FALSE, TRUE)
      )
  })
  check("...but not for SDs", {
    read_as(textbook, "ask", name_test = "DEBIT", mean_percent = "Percentage")
    !any(tested_df()$consistency)
  })

  # 10 of 22 have population SD 49.8. No kind of SD can be 12.0.
  pop_sds <- c("x,sd,n", "45.5,51.0,22", "45.5,49.8,22", "45.5,12.0,22")
  pop_note <- function(...) {
    read_as(pop_sds, "ask", mean_percent = "Percentage", ...)
    str_squish(output$population_sd_note$html %||% "")
  }
  check("a note counts the failed SDs that fit as population SDs", {
    str_detect(
      pop_note(name_test = "DEBIT"),
      "1 of 2 inconsistent .* set \"SD reported as\""
    ) &&
      identical(tested_df()$consistency, c(TRUE, FALSE, FALSE))
  })
  check("...but only for sample SDs, and only if there are any", {
    pop_sds <- c(pop_sds[1], pop_sds[4])
    read_as(pop_sds, "ask", name_test = "DEBIT", mean_percent = "Percentage")
    is.null(output$population_sd_note) &&
      !nzchar(pop_note(name_test = "DEBIT", sd_meaning = "se"))
  })
  check("...never for GRIMMER", {
    read_as(c("x,sd,n", "3.0,1.90,5"), "ask", name_test = "GRIMMER")
    !tested_df()$consistency && is.null(output$population_sd_note)
  })

  # What a click on a row shows. NULL is what the browser reports for a new table.
  explained <- function(row) {
    session$setInputs(output_df_rows_selected = NULL)
    session$setInputs(output_df_rows_selected = row)
    str_squish(str_remove_all(output$explanation$html, "<[^>]*>"))
  }
  hint <- "Select a row to see why it is consistent or inconsistent."
  lines <- c("x,sd,n", ",1.20,30", "5.20,2.54,30", "4.10,1.20,25")
  check("a selected row is explained, by its case number", {
    read_as(lines, "ask")
    is_hint <- explained(NULL) == hint
    failed <- explained(2)
    passed <- explained(1)
    is_hint &&
      str_detect(
        failed,
        "^Case 3: Inconsistent.* no integer .* not to 4.10\\.$"
      ) &&
      str_detect(passed, "^Case 2: Consistent.* rounds to 5.20\\.$")
  })
  check("...and only this table lets the user select rows", {
    mode <- \(table) str_extract(table, "\"mode\":\"(\\w+)\"", group = 1L)
    mode(output$output_df) == "single" && mode(output$uploaded_data) == "none"
  })
  check("...but isn't explained any more after new results", {
    explained(2)
    session$setInputs(rounding = "Up")
    new_setting <- output$explanation$html
    explained(2)
    read_as(c("x,sd,n", "1.10,1,10", "2.34,1,10", "2.4,1,5"), "ask")
    new_file <- output$explanation$html
    all(c(new_setting, new_file) == hint)
  })
  check("...and not in place of an error message", {
    read_as("x,sd,n", "ask")
    is.null(output$explanation)
  })
  check("GRIMMER is explained", {
    read_as(c("x,sd,n", "5.20,2.53,30"), "ask", name_test = "GRIMMER")
    str_detect(explained(1), "^Case 1: Inconsistent .*sum of squares")
  })
  check("DEBIT is, too, and how percentages became proportions", {
    lines <- c("x,sd,n,explanation", "45.5,12.0,22,a", "45.5,0.12,22,b")
    read_as(lines, "ask", name_test = "DEBIT", mean_percent = "Percentage")
    points <- explained(1)
    str_detect(
      points,
      "45.5% is 0.455 here\\. The SD of 12.0 is 0.120\\. DEBIT is"
    ) &&
      str_detect(points, "above that range\\.$") &&
      str_detect(explained(2), "The SD of 0.12 is read as a proportion, too:")
  })
  check("an explanation doesn't contradict the textbook standard error", {
    as_se(textbook, "Percentage")
    explanations <- vapply(1:3, explained, "")
    identical(
      str_detect(explanations, "consistent with the textbook"),
      c(FALSE, TRUE, FALSE)
    ) &&
      !str_detect(explanations[2], "that range") &&
      identical(
        str_detect(explanations, "textbook .* doesn't fit, either\\.$"),
        c(FALSE, FALSE, TRUE)
      )
  })

  # The example data gets its two decimal places back.
  do.call(
    session$setInputs,
    modifyList(base, list(use_example_data_pigs5 = TRUE, name_test = "GRIMMER"))
  )
  check(
    "example data is declared at 2 decimal places",
    all(test_input()$digits_x == 2L, test_input()$digits_sd == 2L)
  )
  check("GRIMMER on the example data runs", is.logical(tested_df()$consistency))
  session$setInputs(name_test = "GRIM")
  check(
    "an SD that GRIM doesn't test is shown as uploaded",
    identical(tested_df()$sd[1], "5.30")
  )
})

# --- Column dropdowns ------------------------------------------------------
# testServer() drops what the server sends to the sidebar, so the checks above
# would pass even if the dropdowns stayed empty. This session keeps it, and
# answer() sends the new values back like a browser.

browser_session <- MockShinySession$new()
sent <- new.env()
unlockBinding("sendInputMessage", browser_session)
browser_session$sendInputMessage <- function(inputId, message) {
  sent[[inputId]] <- message
}

testServer(shinyAppFile("app.R"), session = browser_session, {
  choices <- function() {
    c(x = input$x, sd = input$sd, n = input$n, items_col = input$items_col)
  }
  answer <- function() {
    values <- lapply(as.list(sent), `[[`, "value")
    # Sent as text, but the browser returns numbers.
    is_num <- names(values) %in% c("digits_x", "digits_sd", "items")
    values[is_num] <- lapply(values[is_num], as.numeric)
    rm(list = names(values), envir = sent)
    do.call(session$setInputs, values)
  }
  none <- list(
    x = "",
    sd = "",
    n = "",
    items_col = "",
    min_col = "",
    max_col = ""
  )
  do.call(session$setInputs, modifyList(base, none))

  custom <- csv(c("mean,stdev,n,k", "4.10,1.20,25,1", "5.30,0.80,40,1"))
  session$setInputs(input_df = upload(custom))
  offered <- sent$x$options
  answer()
  check(
    "an upload fills the dropdowns and preselects `n`",
    identical(choices(), c(x = "", sd = "", n = "n", items_col = "")) &&
      all(str_detect(offered, c("\\(none\\)", "mean", "stdev", "n", "k")))
  )

  # A look at the example data reset them.
  session$setInputs(x = "mean", sd = "stdev", items_col = "k")
  chosen <- choices()
  session$setInputs(use_example_data_pigs5 = TRUE)
  answer()
  check(
    "the example data ignores the choices",
    nrow(tested_df()) == nrow(pigs5) && !items_col_active()
  )
  session$setInputs(use_example_data_pigs5 = FALSE)
  answer()
  check(
    "the choices outlast the example data",
    identical(choices(), chosen) && identical(tested_df()$x, c(4.1, 5.3))
  )

  # The next file may lack the chosen columns, or have them again.
  session$setInputs(
    use_example_data_pigs5 = TRUE,
    decimal_mark = ",",
    mean_percent = "Percentage",
    digits_x = 3,
    digits_sd = 2,
    sd_meaning = "se",
    items = 4,
    min_col = "lo",
    max_col = "stdev"
  )
  next_file <- csv(c("x,sd,n,k,lo", "4.50,1.20,25,1,1"))
  session$setInputs(input_df = upload(next_file))
  answer()
  check(
    "a new upload replaces the example data and preselects its own columns",
    isFALSE(input$use_example_data_pigs5) &&
      identical(choices(), c(x = "x", sd = "sd", n = "n", items_col = "k")) &&
      identical(tested_df()$x, 4.5)
  )
  check("...and forgets the decimal mark", input$decimal_mark == "ask")
  # A correct mean of 5.20 at n = 25 was flagged as a percentage.
  check("...and that the means were percentages", input$mean_percent == "Mean")
  # Three restored zeros would flag a correct 4.1, and four items clear errors.
  check(
    "...as well as restored zeros and items per score",
    input$digits_x == 0 && input$digits_sd == 0 && input$items == 1
  )
  check("...and what the SDs were", input$sd_meaning == "sd_sample")
  check(
    "columns with bounds are offered, too, and kept if the new file has them",
    input$min_col == "lo" && input$max_col == ""
  )
})

cat("\nAll checks passed.\n")
