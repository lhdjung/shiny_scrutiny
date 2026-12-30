library(shiny)
library(bslib)
library(rlang)
library(ggplot2)
library(dplyr)
library(readr)
library(stringr)
library(janitor)
library(scrutiny)
# For debit_plot(). scrutiny only suggests it, so it is neither installed nor
# deployed along with scrutiny unless it is named here.
library(ggrepel)

# Checked by feature, not version: development builds of 1.0.0 still lacked
# `data_type`, which every test now requires.
if (!"data_type" %in% names(formals(scrutiny::grim))) {
  stop(
    "This app needs scrutiny 1.0.0 or later. Install it with ",
    "install.packages(\"scrutiny\")."
  )
}


# Load helper functions:
source("scripts/functions.R")

# # Deploy like this:
# rsconnect::deployApp(
#   appName = "scrutiny",
#   account = "errors",
#   appFiles = c("app.R", "scripts/functions.R", "www")
# )

# Define UI ---------------------------------------------------------------

ui <- page_navbar(
  title = paste0("Error detection (beta ", app_version, ")"),
  id = "nav",
  header = tags$style(".card-header { text-align: center; }"),

  # Sidebar ---------------------------------------------------------------

  sidebar = sidebar(
    # Sidebar: data upload ------------------------------------------------

    conditionalPanel(
      "input.nav === 'Data upload'",
      fileInput(
        "input_df",
        "Upload your data:",
        # Now fixed to accept CSV and TSV files
        accept = c("text/csv", ".csv", ".tsv")
      ),
      checkboxInput(
        "use_example_data_pigs5",
        label = "Use example data",
        value = FALSE
      ),
      # Identifying `x` and `n` columns. The choices are filled in on upload.
      # The example data needs none.
      conditionalPanel(
        "!input.use_example_data_pigs5",
        select_column("x", "Mean / percentage column:"),
        select_column("sd", "Standard deviation column:"),
        select_column("n", "Sample size column:"),
        select_column("items_col", "Items column:") |>
          tooltip(
            "If the data has a column with the number of items averaged into \
            each mean, choose it here. It is used per row when testing \
            means with GRIM or GRIMMER, instead of \"Items averaged per \
            score\"."
          ),
        selectInput(
          "decimal_mark",
          "Decimal mark:",
          choices = c("Detect", "Point", "Comma")
        ) |>
          tooltip(
            "Only matters for numbers like \"1,200\" or \"1.200\", which can \
            be read as 1.2 or as 1200. If the data don't show which one is \
            right, \"Detect\" asks you to choose."
          )
      )
    ),

    # Sidebar: consistency testing ----------------------------------------

    conditionalPanel(
      "input.nav === 'Consistency testing'",
      selectInput(
        "name_test",
        "Consistency test:",
        choices = c("GRIM", "GRIMMER", "DEBIT")
      ) |>
        tooltip("See \"About\" for more information."),
      # Mean / percentage selection:
      conditionalPanel(
        "input.name_test === 'GRIM'",
        selectInput(
          "mean_percent",
          label = "Mean or percentage?",
          choices = c("Mean", "Percentage")
        ) |>
          tooltip(
            "For GRIM, if the \"x\" column in your data contains percentages, \
            they will be deflated (that is, divided by 100) before testing."
          )
      ),
      # Number of items:
      conditionalPanel(
        "(input.name_test === 'GRIM' && input.mean_percent === 'Mean') || input.name_test === 'GRIMMER'",
        numericInput(
          "items",
          label = "Items averaged per score",
          value = 1,
          min = 1,
          step = 1
        ) |>
          tooltip(
            "How many items were averaged into each respondent's score, \
            such as 4 for a mean over four questions. This is not the \
            number of scale points. Use 1 for a single item."
          ),
        uiOutput("items_conflict_warning"),
        uiOutput("items_column_hint")
      ),
      # One per column: a floor raised for lost zeros in one column would pad
      # correctly reported values in the other, flagging them falsely.
      numericInput(
        "digits_x",
        label = "Restore decimal zeros (mean):",
        value = 0L,
        min = 0,
        max = max_digits
      ) |>
        tooltip(
          "Decimal numbers may have lost trailing zeros, but these are \
          important when testing for consistency. Each mean is tested at \
          the number of decimal places it shows or the number chosen here, \
          whichever is greater."
        ),
      conditionalPanel(
        "input.name_test !== 'GRIM'",
        numericInput(
          "digits_sd",
          label = "Restore decimal zeros (SD):",
          value = 0L,
          min = 0,
          max = max_digits
        ) |>
          tooltip(
            "As above, for the standard deviations: each is tested at the \
            number of decimal places it shows or the number chosen here, \
            whichever is greater."
          )
      ),
      selectInput(
        "rounding",
        label = "Rounding method:",
        choices = c(
          "Up or down",
          "Up",
          "Down",
          "Ceiling or floor",
          "Ceiling",
          "Floor",
          "Truncate",
          "Anti-truncate"
        )
      ) |>
        tooltip(
          "The consistency of summary data is determined on the basis of \
          reconstructing numbers rounded in the chosen way (or in either \
          of two ways, as with the permissive default \"Up or down\")."
        ),
      numericInput(
        "dispersion",
        label = "Dispersion:",
        value = 5,
        min = 1,
        max = 100,
        step = 1
      ) |>
        tooltip(
          "How far should the dispersed sequences be spread out?
          You can define the number of steps. For example, the default
          \"5\" goes five steps up and down from the reported values."
        ),
      numericInput(
        "plot_size_text",
        label = "Plot text size:",
        value = 14,
        min = 1
      ),
      downloadButton("download_consistency_test", "Download results by case"),
      downloadButton(
        "download_consistency_test_summary",
        "Download summary of results by case"
      ),
      downloadButton(
        "download_consistency_test_seq",
        "Download dispersed sequences"
      ),
      downloadButton(
        "download_consistency_test_audit_seq",
        "Download summary (dispersed sequences)"
      )
    ),

    # Sidebar: duplicate analysis ----------------------------------------

    conditionalPanel(
      "input.nav === 'Duplicate analysis'",
      downloadButton("download_duplicate_count", "Download frequency table"),
      downloadButton(
        "download_duplicate_count_audit",
        "Download summary (frequency table)"
      ),
      downloadButton(
        "download_duplicate_count_colpair",
        "Download duplicates across columns"
      ),
      downloadButton(
        "download_duplicate_count_colpair_audit",
        "Download summary (duplicates across columns)"
      ),
      downloadButton(
        "download_duplicate_tally",
        "Download value tally at original location"
      ),
      downloadButton(
        "download_duplicate_tally_audit",
        "Download summary (value tally at original location)"
      )
    ),
    conditionalPanel("input.nav === 'About'")
  ),

  # Nav panel -----------------------------------------------------------

  # Nav panel: data upload ----------------------------------------------

  nav_panel(
    "Data upload",
    div(
      style = "max-width: 75%; margin: 0 auto;",
      card(
        card_header("Information"),
        uiOutput("text_info_upload")
      ),
      card(
        card_header_help(
          "Data preview",
          "Your data, with the columns chosen on the left renamed to x, sd, \
          and n. The row numbers are the case numbers in the test results."
        ),
        uiOutput("decimal_mark_note"),
        DT::DTOutput("uploaded_data")
      )
    )
  ),

  # Nav panel: consistency testing -----------------------------------------

  nav_panel(
    "Consistency testing",
    p(text_whole_numbers),
    uiOutput("dropped_rows_note"),
    uiOutput("precision_note"),

    # Basic analyses -- two long cards side by side:
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header_help(
          "Results by case",
          "Your data, tested for consistency. Case numbers are the row \
          numbers of the data preview. \"Not testable\" means that the sample \
          is too large for its decimal places: the test would pass \
          practically any value."
        ),
        DT::DTOutput("output_df"),
        max_height = "500px",
        full_screen = TRUE
      ),
      card(
        card_header_help(
          "Visualization",
          "Blue: consistent or not testable, red: inconsistent. For GRIM \
          and GRIMMER, the \
          grey background flags all combinations of mean and sample size \
          that fail GRIM, whether present in the data or not. A GRIMMER \
          inconsistency can also lie outside of it."
        ),
        plotOutput("output_plot"),
        max_height = "500px",
        full_screen = TRUE
      )
    ),
    # Basic analyses -- one wide card below:
    card(
      card_header_help(
        "Summary of results by case",
        "Simple summaries of testing your data. The rates only cover testable \
        cases: those with too large a sample would pass anyway."
      ),
      styled_table_div("output_df_audit"),
      full_screen = TRUE
    ),
    # Further analyses -- two long cards side by side:
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header_help(
          "Results of dispersed sequences",
          "Checking the numeric neighborhood of inconsistent value sets \
          for consistent ones. Variables to the left of \"consistency\" \
          are marginally varied up and down, holding the other one(s) \
          constant each time."
        ),
        DT::DTOutput("output_df_seq"),
        max_height = "500px",
        full_screen = TRUE
      ),
      card(
        card_header_help(
          "Visualization of dispersed sequences",
          "Blue: consistent or not testable, red: inconsistent. The cross \
          pattern emerges because values are varied up and down along both axes.
          For GRIM and GRIMMER, the grey background flags all combinations \
          of mean and sample size that fail GRIM, whether present in the \
          data or not."
        ),
        plotOutput("output_plot_seq"),
        max_height = "500px",
        full_screen = TRUE
      )
    ),
    # Further analyses -- one wide card below:
    card(
      card_header_help(
        "Summary of dispersed sequences",
        "A \"hit\" is a consistent value set found by varying the \
        inconsistent numbers above. Those that are not testable don't count, \
        because they would pass anyway. \"Hits for\" a variable \
        are those found by varying that variable. \"Least step difference\" \
        is the minimum number of steps between the reported values \
        of a variable and the nearby consistent ones. \
        They are split up by the direction of variation: upward and downward.
        \"NA\" means that no hits were found that way, or that it is \
        unknown because some results were undecidable."
      ),
      styled_table_div("output_df_audit_seq"),
      full_screen = TRUE
    )
  ),

  # Nav panel: duplicate analysis --------------------------------------

  nav_panel(
    "Duplicate analysis",
    card(
      card_header_help(
        "Frequency table",
        "Ranked by the frequency. Locations are
        the names of the columns in your data where a given value appears."
      ),
      DT::DTOutput("output_duplicate_count"),
      full_screen = TRUE
    ),
    card(
      card_header_help(
        "Summary (frequency table)",
        "Summary statistics of the two numeric columns
        from the frequency table."
      ),
      styled_table_div("output_duplicate_count_summary"),
      full_screen = TRUE
    ),
    card(
      card_header_help(
        "Duplicates across columns",
        "This checks each pair of columns in your data for duplicates:
        values that appear in both columns. Shown on the right are
        the proportion of values in the original column 1 that are also
        found in column 2, and vice versa. These two \"Proportion\" columns
        are equal unless some values are missing. The same is true
        of the \"Total number\" columns in the center;
        they also exclude missing values."
      ),
      styled_table_div("output_duplicate_count_colpair"),
      full_screen = TRUE
    ),
    card(
      card_header_help(
        "Summary (duplicates across columns)",
        "Summary statistics of all columns from the cross-column table
        (except for those that list the original columns from your data)."
      ),
      styled_table_div("output_duplicate_count_colpair_summary"),
      full_screen = TRUE
    ),
    card(
      card_header_help(
        "Value tally at original location",
        "Next to each column from your data, an \"_n\" column shows
        how often its values appear in the data overall.
        Note that the frequency of each value appears a number
        of times equal to the frequency itself."
      ),
      DT::DTOutput("output_duplicate_tally"),
      full_screen = TRUE
    ),
    card(
      card_header_help(
        "Summary (value tally at original location)",
        "Summary statistics of the \"_n\" columns.
        Because the frequencies appear as often as their own value says,
        these statistics should be interpreted with caution."
      ),
      styled_table_div("output_duplicate_tally_summary"),
      full_screen = TRUE
    )
  ),

  # Nav panel: other elements ---------------------------------------------

  nav_panel(
    "About",
    uiOutput("text_about")
  ),
  nav_spacer(),
  nav_item(a(
    href = "https://error.reviews/",
    img(
      src = "uni_bern_funding.drawio.svg",
      height = "40px",
      alt = "ERROR: a bug bounty program for science, funded by the University of Bern"
    )
  )),
  fillable = FALSE,
  theme = bs_theme(version = 5)
)


# Define server logic -----------------------------------------------------

server <- function(input, output, session) {
  # The columns in use; "" is none. The example data has fixed ones, so that the
  # choices for an upload outlast a look at the example.
  chosen_cols <- reactive({
    if (input$use_example_data_pigs5) {
      list(x = "x", sd = "sd", n = "n", items_col = "")
    } else {
      list(x = input$x, sd = input$sd, n = input$n, items_col = input$items_col)
    }
  })

  # An items column supersedes the scalar "Items averaged per score" input.
  items_col_active <- reactive(isTruthy(chosen_cols()$items_col))

  # Server: data upload ---------------------------------------------------

  output$text_info_upload <- renderUI({
    htmltools::tagList(
      p(
        "Please upload a file in a tabular format such as CSV
        (or check \"Use example data\" on the left)."
      ),
      p(
        "For GRIM and other consistency tests, it should have
        columns with specific types of summary data:
        All tests require mean and sample size columns.
        GRIMMER and DEBIT additionally require a standard deviation
        column. You may need to specify the columns (see sidebar left).
        They will be shown renamed below. Duplicate analysis
        doesn't require any specific columns."
      ),
      p(text_whole_numbers),
      p(
        "Select \u24d8 next to a panel's title for information about it."
      )
    )
  })

  # The upload, before any column is renamed or typed:
  uploaded <- reactive({
    validate(need(input$input_df, "Upload data first."))
    lines <- readLines(input$input_df$datapath, warn = FALSE)
    validate(need(length(lines) > 0L, "ERROR: The file is empty."))
    # Excel on Windows may save a CSV in its own encoding, where an umlaut is
    # not valid UTF-8 and made every later step fail.
    encoding <- if (all(validUTF8(lines))) "UTF-8" else "windows-1252"
    # Take the delimiter from the header: the most frequent of the three,
    # "," if none occurs. readr's own guess fails on a one-column file or an
    # empty column, and a bare ";" test misread a TSV whose header had one.
    # Delimiters inside a quoted column name don't count.
    header <- iconv(lines[1L], encoding, "UTF-8", sub = "?") |>
      str_remove_all("\"[^\"]*\"")
    delims <- c(",", ";", "\t")
    delim <- delims[which.max(str_count(header, fixed(delims)))]
    # Read everything as text: a number parsed as a double loses its
    # trailing zeros, and with them the precision the tests need. The
    # non-key columns are converted below, once the key columns are known.
    out <- read_delim(
      input$input_df$datapath,
      delim = delim,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = encoding),
      # Placeholders that papers print for a missing value. Read as missing,
      # the row is dropped and counted; as text, it blocked the whole test.
      na = c("", "NA", "N/A", "n/a", "NR", "-", "\u2013", "\u2014"),
      trim_ws = TRUE,
      show_col_types = FALSE
    )
    # Otherwise, the duplicate summaries fail on an empty table.
    validate(need(nrow(out) > 0L, "ERROR: The file has no data rows."))
    list(df = out, delim = delim)
  })

  # The upload or, optionally, the example `pigs5` data:
  raw_data <- reactive({
    if (!input$use_example_data_pigs5) {
      return(uploaded())
    }
    # scrutiny 1.0.0 stores `pigs5` as numbers; its values were reported to two
    # decimal places.
    out <- mutate(
      pigs5,
      across(c(x, sd), \(col) formatC(col, format = "f", digits = 2))
    )
    list(df = out)
  })

  # Offer the columns of the upload in the sidebar, preselecting "x" etc. Only a
  # new upload may do so: on `raw_data()`, the example data reset the choices.
  observe({
    # An unreadable file is reported where the data are shown.
    cols <- tryCatch(names(uploaded()$df), error = \(e) NULL)
    if (is.null(cols)) {
      return()
    }
    for (key in c("x", "sd", "n", "items_col")) {
      preferred <- c(if (key != "items_col") key, isolate(input[[key]]))
      updateSelectInput(
        session,
        key,
        choices = c("(none)" = "", cols),
        selected = c(intersect(preferred, cols), "")[1L]
      )
    }
  })

  # The data with the chosen columns renamed, but every value as uploaded:
  named_data <- reactive({
    out <- raw_data()$df

    # Without this, the second key would look like a leftover choice below, and
    # the results of the previous one would stay on screen.
    chosen <- unlist(chosen_cols()[c("x", "sd", "n")])
    chosen_twice <- unique(chosen[nzchar(chosen) & duplicated(chosen)])
    validate(need(
      length(chosen_twice) == 0L,
      paste0(
        "ERROR: Column ",
        quote_values(chosen_twice),
        " is chosen more than once. Mean, standard deviation, and sample size ",
        "need a column each."
      )
    ))

    # Rename the key columns if their names are not "x" and "n" etc.:
    for (key in c("x", "sd", "n")) {
      name_given <- chosen_cols()[[key]]
      if (!nzchar(name_given) || name_given == key) {
        next
      }
      # Left over from the last upload, until the browser has the new choices.
      req(name_given %in% names(out), cancelOutput = TRUE)
      validate(need(
        !key %in% names(out),
        paste0(
          "ERROR: Column \"",
          name_given,
          "\" can't be used as \"",
          key,
          "\" because the data already has a column named \"",
          key,
          "\". Rename that one in your file first."
        )
      ))
      out <- rename(out, !!key := !!name_given)
    }

    out
  })

  # The columns that the consistency tests read, by their new names:
  cols_tested <- reactive({
    chosen <- unlist(chosen_cols()[c("x", "sd", "n")])
    intersect(
      c(names(chosen)[nzchar(chosen)], chosen_cols()$items_col),
      names(named_data())
    )
  })

  # How to read numbers like "1,200", which can be 1200 or 1.2. A wrong guess can
  # flip a verdict or hide a duplicate, so the app makes none: unless the user
  # chose the mark, it has to show in the tested columns or in the column itself.
  # `marks` has the mark by column, or NA. `tested` and `other` are the numbers
  # the user must decide about: the tests only need the former, but duplicate
  # analysis compares all columns. `settled` are those that the data decided.
  decimal_marks <- reactive({
    # The example data has no such numbers.
    if (input$use_example_data_pigs5) {
      return(NULL)
    }
    df <- named_data()
    delim <- uploaded()$delim
    marks <- set_names(rep(NA_character_, ncol(df)), names(df))
    if (input$decimal_mark != "Detect") {
      marks[] <- c(Point = ".", Comma = ",")[[input$decimal_mark]]
      return(list(marks = marks))
    }
    tested <- cols_tested()
    unclear <- list()
    settled <- list()
    for (col in names(df)) {
      values <- df[[col]][is_ambiguous(df[[col]])]
      # Text stays as uploaded, so its numbers don't matter.
      is_number <- col %in% tested || is_number_text(plain_numbers(df[[col]], "."))
      if (length(values) == 0L || !is_number) {
        next
      }
      mark <- detect_decimal_mark(df[union(tested, col)], delim)
      marks[[col]] <- mark
      if (is.na(mark)) {
        unclear[[col]] <- values
        next
      }
      # Even if the mark is known, a count like 1.000 may be either 1 or 1000.
      if (col %in% setdiff(tested, c("x", "sd"))) {
        unclear[[col]] <- values[is_ambiguous(values, mark)]
      }
      # A point can't group thousands where commas separate the columns.
      if (delim == ",") {
        values <- values[is_ambiguous(values, ",")]
      }
      settled[[mark]] <- c(settled[[mark]], values)
    }
    is_tested <- names(unclear) %in% tested
    list(
      marks = marks,
      tested = unlist(unclear[is_tested], use.names = FALSE),
      other = unlist(unclear[!is_tested], use.names = FALSE),
      settled = settled
    )
  })

  # Give each column its type. `x` and `sd` stay text, for their trailing zeros.
  user_data <- reactive({
    out <- named_data()
    if (!input$use_example_data_pigs5) {
      if (length(decimal_marks()$tested) > 0L) {
        validate(paste("ERROR:", ambiguous_message(decimal_marks()$tested)))
      }
      plain <- out
      plain[] <- Map(plain_numbers, out, decimal_marks()$marks)
      cols_precise <- intersect(c("x", "sd"), names(out))
      # Also if a word among them keeps the whole column text: the numbers next to
      # it are fine.
      cols_plain <- union(cols_precise, cols_tested())
      out[cols_plain] <- plain[cols_plain]
      cols_other <- setdiff(names(out), cols_precise)
      if (length(cols_other) > 0L) {
        typed <- suppressMessages(type_convert(
          plain[cols_other],
          locale = locale_plain
        ))
        # Text, such as notes, stays as uploaded.
        typed <- select(typed, !where(is.character))
        out[names(typed)] <- typed
      }
    }

    format_after_upload(out)
  })

  # A new upload means the user wants to see it, not the example data, which
  # would otherwise keep silently taking precedence. Settings that describe the
  # last file say nothing about this one: zeros restored for the old means would
  # flag correct new ones, and too many items clear real inconsistencies.
  observeEvent(input$input_df, {
    updateCheckboxInput(session, "use_example_data_pigs5", value = FALSE)
    updateSelectInput(session, "decimal_mark", selected = "Detect")
    updateNumericInput(session, "digits_x", value = 0)
    updateNumericInput(session, "digits_sd", value = 0)
    updateNumericInput(session, "items", value = 1)
    was_set <- c(
      "Decimal mark" = !identical(input$decimal_mark, "Detect"),
      "Restore decimal zeros (mean)" = isTRUE(input$digits_x != 0),
      "Restore decimal zeros (SD)" = isTRUE(input$digits_sd != 0),
      "Items averaged per score" = isTRUE(input$items != 1)
    )
    if (any(was_set)) {
      showNotification(
        paste0(
          "Reset for the new file: ",
          paste0("\"", names(which(was_set)), "\"", collapse = ", "),
          ". Set again if needed."
        ),
        type = "warning",
        duration = 15
      )
    }
  })

  name_input_file <- reactive({
    if (input$use_example_data_pigs5) {
      "example"
    } else {
      input$input_df$name %||% "data"
    }
  })

  percent <- reactive({
    if (input$name_test == "GRIM") {
      input$mean_percent == "Percentage"
    } else {
      NULL
    }
  })

  # Items apply only where the sidebar shows them. A value left in the hidden
  # field would otherwise coarsen the granularity of percentages, clearing real
  # inconsistencies.
  uses_items <- reactive({
    input$name_test == "GRIMMER" ||
      (input$name_test == "GRIM" && input$mean_percent == "Mean")
  })

  # Percentages take no items: scrutiny needs `items_averaged = 1` for them.
  effective_items <- reactive({
    if (!uses_items()) {
      return(1L)
    }
    validate(need(
      isTruthy(input$items) &&
        input$items >= 1 &&
        is_whole_number(input$items),
      "ERROR: \"Items averaged per score\" must be a positive whole number."
    ))
    as.integer(input$items)
  })

  plot_size_text <- reactive({
    if (isTruthy(input$plot_size_text)) input$plot_size_text else 14
  })

  output$items_conflict_warning <- renderUI({
    if (items_col_active() && isTruthy(input$items) && input$items > 1) {
      tags$p(
        class = "text-warning-emphasis small",
        "\u26a0 \u201cItems averaged per score\u201d is ignored because an items column is active."
      )
    }
  })

  # scrutiny's own name for the items column, but only the sidebar decides.
  output$items_column_hint <- renderUI({
    if (
      "items_averaged" %in%
        names(user_data()) &&
        !identical(chosen_cols()$items_col, "items_averaged")
    ) {
      tags$p(
        class = "text-warning-emphasis small",
        "\u26a0 The data\u2019s \u201citems_averaged\u201d column is not used. \
        To use it, choose it as the items column."
      )
    }
  })

  # Display uploaded data. While the app asks for the decimal mark, show the
  # values as uploaded, so that the user can tell.
  output$uploaded_data <- DT::renderDT({
    is_unclear <- length(decimal_marks()$tested) > 0L
    long_table(if (is_unclear) named_data() else user_data(), rownames = TRUE)
  })

  # Which numbers need a decimal mark, and how were the others read?
  output$decimal_mark_note <- renderUI({
    marks <- decimal_marks()
    unclear <- c(marks$tested, marks$other)
    htmltools::tagList(
      if (length(unclear) > 0L) {
        tags$p(
          class = "text-warning-emphasis",
          paste("\u26a0", ambiguous_message(unclear))
        )
      },
      lapply(names(marks$settled), \(mark) {
        values <- setdiff(marks$settled[[mark]], unclear)
        if (length(values) > 0L) tags$p(settled_message(values, mark))
      })
    )
  })

  # Server: consistency testing -------------------------------------------

  rounding_method <- reactive({
    select_rounding_method(input$rounding)
  })

  # Filter user data to rows with complete required columns for the selected
  # test. GRIM needs x and n; GRIMMER and DEBIT also need sd.
  testable_data <- reactive({
    required_cols <- if (input$name_test == "GRIM") {
      c("x", "n")
    } else {
      c("x", "sd", "n")
    }
    df <- user_data()
    # A column that happens to be named "x" doesn't count if "(none)" is chosen.
    is_chosen <- nzchar(unlist(chosen_cols()[required_cols]))
    cols_missing <- required_cols[!is_chosen | !required_cols %in% names(df)]
    validate(need(
      length(cols_missing) == 0L,
      paste0(
        "ERROR: This test needs a \"",
        paste(cols_missing, collapse = "\" and a \""),
        "\" column. Choose it on the \"Data upload\" page."
      )
    ))

    # The items go to scrutiny as an `items_averaged` column, from the items
    # column or the sidebar. Set here, not at upload: duplicate analysis must
    # see the data as uploaded. DEBIT takes no items.
    items <- NULL
    if (input$name_test != "DEBIT") {
      items_col_name <- chosen_cols()$items_col
      if (!uses_items() || !items_col_active()) {
        items <- effective_items()
      } else {
        # First, because a key column was renamed and would not be found.
        validate(need(
          !items_col_name %in% unlist(chosen_cols()[c("x", "sd", "n")]),
          paste0(
            "ERROR: The \"",
            items_col_name,
            "\" column can't be the items column as well."
          )
        ))
        validate(need(
          items_col_name %in% names(df),
          paste0(
            "ERROR: Items column \"",
            items_col_name,
            "\" not found in the data."
          )
        ))
        items <- df[[items_col_name]]
        validate(need(
          is.numeric(items),
          paste0(
            "ERROR: The items column (\"",
            items_col_name,
            "\") must be a numeric column, not strings."
          )
        ))
        bad_items <- items[!is_whole_number(items) | items < 1]
        bad_items <- bad_items[!is.na(bad_items)]
        validate(need(
          length(bad_items) == 0L,
          paste0(
            "ERROR: The items column (\"",
            items_col_name,
            "\") must contain positive whole numbers only. Found: ",
            quote_values(bad_items)
          )
        ))
        df[[items_col_name]] <- NULL
      }
    }
    # These can't be recomputed: they are the user's own. Set aside, because
    # scrutiny adds columns of the same names, until rename_after_testing(). But
    # next to a `consistency` column, `reason` explains an earlier verdict.
    is_own <- names(df) == "data_type" |
      (names(df) == "reason" & !"consistency" %in% names(df))
    names(df)[is_own] <- paste0(".", names(df)[is_own])
    # Columns that scrutiny adds itself make the mappers error, as in the
    # app's own downloads. The test recomputes them anyway.
    df <- select(
      df,
      -any_of(c(
        "consistency",
        "exp_incon",
        "reason",
        "digits_x",
        "digits_sd",
        "items_averaged"
      ))
    )
    if (!is.null(items)) {
      df$items_averaged <- as.integer(round(items))
    }
    # A missing item count would otherwise come back as "Undecidable".
    case <- which(complete.cases(df[, intersect(
      c(required_cols, "items_averaged"),
      names(df)
    )]))
    df <- df[case, ]
    validate(need(
      nrow(df) > 0,
      "ERROR: No rows have all of the required columns."
    ))
    n_num <- suppressWarnings(as.numeric(df$n))
    bad_n <- df$n[is.na(n_num) | !is_whole_number(n_num) | n_num <= 0]
    validate(need(
      length(bad_n) == 0L,
      paste(
        "ERROR: The sample size column must contain positive whole numbers",
        "only. Found:",
        quote_values(bad_n)
      )
    ))
    # Accepted as whole, so make it whole: it may have a floating-point artefact.
    if (!is.integer(df$n)) {
      df$n <- round(n_num)
    }
    for (key in setdiff(required_cols, "n")) {
      bad <- df[[key]][is.na(suppressWarnings(as.numeric(df[[key]])))]
      validate(need(
        length(bad) == 0L,
        paste0(
          "ERROR: The \"",
          key,
          "\" column must contain numbers only. Found: ",
          quote_values(bad)
        )
      ))
      too_fine <- df[[key]][decimal_places(df[[key]]) > max_digits]
      validate(need(
        length(too_fine) == 0L,
        paste0(
          "ERROR: Values in the \"",
          key,
          "\" column show more than ",
          max_digits,
          " decimal places, which no paper reports. They are likely ",
          "rounding artefacts of the software that wrote the file, as in ",
          "0.30000000000000004 for 0.3. Round them in the file to the ",
          "precision the source reported. Found: ",
          quote_values(too_fine)
        )
      ))
    }
    # Row numbers in the upload, to find a case again after rows were excluded.
    attr(df, "case") <- case
    df
  })

  # What the mappers receive: key columns as numbers, with the precision they
  # were reported at travelling separately, one value per row, in `digits_x` /
  # `digits_sd`. Taken from the same rows so that the two line up.
  test_input <- reactive({
    df <- testable_data()
    case <- attr(df, "case")
    attr(df, "case") <- NULL
    # A blank field means no floor. Otherwise, 2.9 was truncated to 2 and 40
    # tested every value at 40 decimal places. `numericInput` bounds don't
    # stop typed values.
    for (key in if (input$name_test == "GRIM") "x" else c("x", "sd")) {
      value <- input[[paste0("digits_", key)]]
      validate(need(
        !isTruthy(value) ||
          (value >= 0 && value <= max_digits && is_whole_number(value)),
        sprintf(
          "ERROR: \"Restore decimal zeros (%s)\" must be a whole number from 0 to %d.",
          if (key == "x") "mean" else "SD",
          max_digits
        )
      ))
    }
    list(
      # An `sd` that GRIM doesn't test stays as uploaded, zeros and all.
      df = mutate(
        df,
        across(
          any_of(if (input$name_test == "GRIM") "x" else c("x", "sd")),
          as.numeric
        )
      ),
      digits_x = digits_declared(df$x, input$digits_x),
      digits_sd = if (input$name_test == "GRIM") {
        NULL
      } else {
        digits_declared(df$sd, input$digits_sd)
      },
      case = case
    )
  })

  # How many rows the tests never saw. Silence here would understate the
  # denominator of every rate the app reports.
  n_dropped <- reactive(nrow(user_data()) - nrow(testable_data()))

  output$dropped_rows_note <- renderUI({
    n_dropped <- n_dropped()
    if (n_dropped < 1) {
      return(NULL)
    }
    tags$p(
      class = "text-warning-emphasis",
      sprintf(
        "\u26a0 %d of %d row(s) were excluded from testing because a required
        value was missing. Reported counts and rates below cover the remaining
        %d row(s) only.",
        n_dropped,
        nrow(user_data()),
        nrow(testable_data())
      )
    )
  })

  # Lost trailing zeros can't be detected, only suspected: a column whose
  # values show different numbers of decimal places. Excel drops such zeros,
  # and a lost zero only ever clears inconsistencies.
  output$precision_note <- renderUI({
    ti <- test_input()
    notes <- lapply(c("x", "sd"), function(key) {
      digits <- ti[[paste0("digits_", key)]]
      if (length(unique(digits)) < 2L) {
        return(NULL)
      }
      tags$p(
        class = "text-warning-emphasis",
        sprintf(
          "\u26a0 Values in the \"%s\" column show between %d and %d decimal
          places, and each is tested at its own precision. Check the source:
          if it reported them all with %d, trailing zeros were lost (e.g., by
          Excel), so set \"Restore decimal zeros (%s)\" in the sidebar to %d.
          If it really mixed precisions, leave the setting alone: padding
          values reported with fewer decimals creates false inconsistencies.",
          chosen_cols()[[key]],
          min(digits),
          max(digits),
          max(digits),
          if (key == "x") "mean" else "SD",
          max(digits)
        )
      )
    })
    htmltools::tagList(notes)
  })

  # `numericInput` yields NA while the field is empty, and its bounds don't
  # stop typed values.
  dispersion_steps <- reactive({
    validate(need(
      isTruthy(input$dispersion) &&
        input$dispersion >= 1 &&
        input$dispersion <= 100 &&
        is_whole_number(input$dispersion),
      "ERROR: Dispersion must be a whole number from 1 to 100."
    ))
    as.integer(input$dispersion)
  })

  # Basic analyses:
  tested_df <- reactive({
    # Forced here, not left as lazy arguments: evaluated inside scrutiny, a
    # validate() message is rethrown as a raw error instead of rendering.
    method <- rounding_method()
    ti <- test_input()
    df <- ti$df
    is_percent <- percent()

    if (input$name_test == "DEBIT") {
      msg_error <- "ERROR: DEBIT only works with means and SDs of binary data."
      validate(
        need(all(between(df$x, 0, 1)), msg_error),
        need(all(between(df$sd, 0, 1)), msg_error)
      )
    }

    # Test for consistency using a mapping function
    out <- switch(
      input$name_test,
      "GRIM" = grim_map(
        df,
        digits_x = ti$digits_x,
        data_type = "integer",
        x_meaning = if (is_percent) "percentage" else "mean",
        rounding = method
      ),
      "GRIMMER" = grimmer_map(
        df,
        digits_x = ti$digits_x,
        digits_sd = ti$digits_sd,
        data_type = "integer",
        rounding = method
      ),
      "DEBIT" = debit_map(
        df,
        digits_x = ti$digits_x,
        digits_sd = ti$digits_sd,
        data_type = "integer",
        rounding = method
      )
    )
  })

  # What the results table shows: values at their tested precision, verdicts
  # in words.
  results_display <- reactive({
    df <- tested_df()
    df |>
      mark_untestable() |>
      format_tested_values() |>
      rename_after_testing(percent(), case = test_input()$case) |>
      label_consistency(untestable = is_untestable(df))
  })

  output$output_df <- DT::renderDT(long_table(results_display()))

  # The excluded rows travel with the summary, so that a downloaded rate
  # doesn't lose its denominator.
  df_audit <- reactive({
    df <- tested_df()
    out <- mutate(audit(df), excluded_rows = n_dropped())
    # scrutiny's rates cover all cases. Those that can't fail are no passes, so
    # they would understate how much of what was tested is inconsistent.
    testable <- !is_untestable(df) & !is.na(df$consistency)
    rate <- \(x) if (any(testable)) mean(x[testable]) else NA_real_
    out$emp_incon <- rate(!df$consistency)
    # GRIM's summary has the count already.
    if (input$name_test == "GRIM") {
      out$exp_incon <- rate(df$exp_incon)
    } else if (input$name_test == "GRIMMER") {
      out <- mutate(out, testable_cases = sum(testable), .after = all_cases)
    }
    out
  })

  output$output_df_audit <- renderTable({
    df_audit() |>
      rename_after_audit(percent())
  })

  output$output_plot <- renderPlot({
    df <- tested_df()
    validate_plot_precision(df, input$name_test)
    plot_test_results(df, input$name_test, plot_size_text())
  })

  # Results of dispersed sequences:

  # The sequence mappers take a single `digits_x` / `digits_sd` per call, so
  # the rows flagged above are dispersed in groups of equal precision: each in
  # steps of the decimal places it was reported with.
  tested_seq_parts <- reactive({
    method <- rounding_method()
    ti <- test_input()
    is_percent <- percent()
    steps <- seq_len(dispersion_steps())
    msg_none <- "No inconsistent cases to disperse from."
    inconsistent <- which(!tested_df()$consistency)
    validate(need(length(inconsistent) > 0L, msg_none))

    groups <- split(
      inconsistent,
      paste(ti$digits_x[inconsistent], ti$digits_sd[inconsistent])
    )
    parts <- lapply(unname(groups), function(rows) {
      df <- ti$df[rows, ]
      dp_x <- ti$digits_x[rows[1L]]
      dp_sd <- ti$digits_sd[rows[1L]] # NULL for GRIM
      out <- suppressWarnings(switch(
        input$name_test,
        "GRIM" = grim_map_seq(
          df,
          digits_x = dp_x,
          dispersion = steps,
          data_type = "integer",
          x_meaning = if (is_percent) "percentage" else "mean",
          rounding = method
        ),
        "GRIMMER" = grimmer_map_seq(
          df,
          digits_x = dp_x,
          digits_sd = dp_sd,
          dispersion = steps,
          data_type = "integer",
          rounding = method
        ),
        "DEBIT" = debit_map_seq(
          df,
          digits_x = dp_x,
          digits_sd = dp_sd,
          dispersion = steps,
          data_type = "integer",
          rounding = method
        )
      ))
      # `case` counts rows of what the mapper saw. It is left alone in
      # `out`, since `audit()` refuses edited output; `case` points it
      # back at the rows of the upload.
      list(out = out, case = ti$case[rows[out$case]])
    })
    parts <- Filter(\(part) nrow(part$out) > 0L, parts)
    validate(need(length(parts) > 0L, msg_none))
    list(out = lapply(parts, `[[`, "out"), case = lapply(parts, `[[`, "case"))
  })

  # The bound table is for display and download only; the summary and plot
  # work on the parts.
  tested_df_seq <- reactive({
    parts <- tested_seq_parts()
    out <- bind_plain(parts$out)
    out$case <- unlist(parts$case)
    arrange(out, case)
  })

  df_audit_seq <- reactive({
    parts <- tested_seq_parts()
    cases <- unlist(lapply(parts$case, unique))
    # An untestable value set passes whatever the values, so it is no hit. Not
    # NA, from which audit() would conclude that the number of hits is unknown.
    audits <- lapply(parts$out, function(part) {
      part$consistency[is_untestable(part)] <- FALSE
      audit(part)
    })
    bind_rows(audits) |>
      mutate(case = cases, .before = 1L) |>
      arrange(case)
  })

  results_seq_display <- reactive({
    df <- tested_df_seq()
    df |>
      mark_untestable() |>
      format_tested_values() |>
      rename_after_testing_seq(percent()) |>
      label_consistency(untestable = is_untestable(df))
  })

  output$output_df_seq <- DT::renderDT(long_table(results_seq_display()))

  output$output_df_audit_seq <- renderTable({
    df_audit_seq() |>
      mutate(across(
        .cols = starts_with("hits") | starts_with("diff"),
        .fns = as.integer
      )) |>
      rename_after_audit_seq(percent()) |>
      label_consistency()
  })

  output$output_plot_seq <- renderPlot({
    parts <- tested_seq_parts()$out
    # Groups that differ only in the SD's precision share one raster. The
    # plot reads the class and the recorded settings, which all parts share.
    # This copies scrutiny's internal attributes; the sequence plot checks in
    # tests.R fail if their layout changes.
    df <- bind_plain(parts)
    attributes(df)[c("class", "scrutiny")] <- attributes(parts[[1L]])[c(
      "class",
      "scrutiny"
    )]
    validate_plot_precision(df, input$name_test)
    plot_test_results(df, input$name_test, plot_size_text())
  })
  # Server: duplicate analysis -------------------------------------------

  # `x` and `sd` are kept as text for their trailing zeros, but every other
  # column was typed on upload, which drops them. Compared as strings, "5.30"
  # in `x` would then never match 5.3 elsewhere. Type them the same way here.
  # (Decimal commas in `x` / `sd` are already normalised to points.)
  duplicate_data <- reactive({
    df <- user_data()
    if (length(decimal_marks()$other) > 0L) {
      validate(paste("ERROR:", ambiguous_message(decimal_marks()$other)))
    }
    cols <- intersect(c("x", "sd"), names(df))
    df[cols] <- suppressMessages(type_convert(df[cols], locale = locale_plain))
    df
  })

  # Conduct the duplicate analyses:
  duplicate_count_df <- reactive({
    duplicate_data() |>
      duplicate_count()
  })
  duplicate_count_colpair_df <- reactive({
    df <- duplicate_data()
    validate(need(
      ncol(df) >= 2L,
      "Comparing columns needs at least two of them."
    ))
    duplicate_count_colpair(df)
  })
  duplicate_tally_df <- reactive({
    duplicate_data() |>
      duplicate_tally()
  })

  # Display the duplicate analyses:
  output$output_duplicate_count <- DT::renderDT(
    long_table(rename_duplicate_count_df(duplicate_count_df()))
  )
  output$output_duplicate_count_colpair <- renderTable({
    duplicate_count_colpair_df() |>
      rename_duplicate_count_colpair_df()
  })
  output$output_duplicate_tally <- DT::renderDT(
    long_table(duplicate_tally_df())
  )

  # Summarize the duplicate analyses:
  output$output_duplicate_count_summary <- renderTable({
    duplicate_count_df() |>
      audit() |>
      rename_duplicate_summary("count")
  })
  output$output_duplicate_count_colpair_summary <- renderTable({
    duplicate_count_colpair_df() |>
      audit() |>
      rename_duplicate_summary("count_colpair")
  })
  output$output_duplicate_tally_summary <- renderTable({
    duplicate_tally_df() |>
      audit() |>
      rename_duplicate_summary("tally")
  })

  # Server: download handlers -----------------------------------------------

  # Server: download handlers: consistency testing --------------------------

  # Every other setting shows in the results themselves.
  test_settings <- reactive({
    # Not just `rounding` etc., which would overwrite an uploaded column of that
    # name.
    list(test_rounding = rounding_method(), test_data_type = "integer")
  })

  # The name of a downloaded file will be "<input file name (without
  # extension)>_<selected consistency test>.csv". For example, after
  # GRIM-testing "pigs1.csv", the downloaded file will be called
  # "pigs1_GRIM.csv". When preparing the file itself, `rename_after_testing()`
  # is called again because it can't be part of the definition of `tested_df()`
  # itself without breaking compatibility with `audit()` etc.

  # Results by case:
  output$download_consistency_test <- downloadHandler(
    filename = function() {
      format_download_file_name(name_input_file(), input$name_test)
    },
    content = function(file) {
      write_download(
        tested_df() |>
          mark_untestable() |>
          format_tested_values() |>
          rename_after_testing(percent(), case = test_input()$case),
        file,
        test_settings()
      )
    }
  )
  # Summary of results by case:
  output$download_consistency_test_summary <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = input$name_test,
        addendum = "_summary"
      )
    },
    content = function(file) {
      write_download(
        df_audit() |>
          rename_after_audit(percent()),
        file,
        test_settings()
      )
    }
  )

  # Results of dispersed sequences:
  output$download_consistency_test_seq <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = input$name_test,
        addendum = "_sequences"
      )
    },
    content = function(file) {
      write_download(
        tested_df_seq() |>
          mark_untestable() |>
          format_tested_values() |>
          rename_after_testing_seq(percent()),
        file,
        test_settings()
      )
    }
  )
  # Summary (dispersed sequences):
  output$download_consistency_test_audit_seq <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = input$name_test,
        addendum = "_sequences_summary"
      )
    },
    content = function(file) {
      write_download(
        df_audit_seq() |>
          rename_after_audit_seq(percent()),
        file,
        test_settings()
      )
    }
  )

  # Server: download handlers: duplicate analysis --------------------------

  # Frequency table:
  output$download_duplicate_count <- downloadHandler(
    filename = function() {
      format_download_file_name(name_input_file(), "duplicate_count")
    },
    content = function(file) {
      write_download(
        duplicate_count_df() |>
          rename_duplicate_count_df(),
        file
      )
    }
  )
  # Summary (frequency table):
  output$download_duplicate_count_audit <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = "duplicate_count",
        addendum = "_summary"
      )
    },
    content = function(file) {
      write_download(
        duplicate_count_df() |>
          audit() |>
          rename_duplicate_summary("count"),
        file
      )
    }
  )

  # Duplicates across columns:
  output$download_duplicate_count_colpair <- downloadHandler(
    filename = function() {
      format_download_file_name(name_input_file(), "duplicate_count_colpair")
    },
    content = function(file) {
      write_download(
        duplicate_count_colpair_df() |>
          rename_duplicate_count_colpair_df(),
        file
      )
    }
  )
  # Summary (duplicates across columns):
  output$download_duplicate_count_colpair_audit <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = "duplicate_count_colpair",
        addendum = "_summary"
      )
    },
    content = function(file) {
      write_download(
        duplicate_count_colpair_df() |>
          audit() |>
          rename_duplicate_summary("count_colpair"),
        file
      )
    }
  )

  # Value tally at original location:
  output$download_duplicate_tally <- downloadHandler(
    filename = function() {
      format_download_file_name(name_input_file(), "duplicate_tally")
    },
    content = function(file) {
      write_download(
        duplicate_tally_df(),
        file
      )
    }
  )
  # Summary (value tally at original location):
  output$download_duplicate_tally_audit <- downloadHandler(
    filename = function() {
      format_download_file_name(
        name_input_file(),
        name_technique = "duplicate_tally",
        addendum = "_summary"
      )
    },
    content = function(file) {
      write_download(
        duplicate_tally_df() |>
          audit() |>
          rename_duplicate_summary("tally"),
        file
      )
    }
  )

  # Server: Misc text -----------------------------------------------------

  output$text_about <- renderUI({
    htmltools::tagList(
      "This webapp was made by",
      a("Lukas Jung", href = "https://github.com/lhdjung"),
      "in R, using",
      a("shiny", href = "https://shiny.posit.co/"),
      "with",
      a(
        "bslib",
        href = "https://rstudio.github.io/bslib/index.html",
        .noWS = "after"
      ),
      ".",
      br(),
      br(), # Newlines
      "It applies tools from the",
      a("scrutiny", href = "https://lhdjung.github.io/scrutiny/"),
      "package for error detection in science. See",
      a(
        "Brown and Heathers (2017)",
        href = "https://journals.sagepub.com/doi/abs/10.1177/1948550616673876"
      ),
      "on GRIM,",
      a(
        "Allard (2018)",
        href = "https://aurelienallard.netlify.app/post/anaytic-grimmer-possibility-standard-deviations/"
      ),
      "on GRIMMER, and",
      a("Heathers and Brown (2019)", href = "https://osf.io/5vb3u"),
      "on DEBIT.",
      br(),
      br(), # Newlines
      "Hosting provided by",
      a(
        "ERROR: a bug bounty program for science",
        href = "https://error.reviews",
        .noWS = "after"
      ),
      ", which is funded by the University of Bern \"Humans in Digital Transformation\" fund.",
      br(),
      br(), # Newlines
      "Source code is",
      a(
        "on Github",
        href = "https://github.com/lhdjung/shiny_scrutiny",
        .noWS = "after"
      ),
      ". For feedback, open an issue there or write an email to: jung-lukas@gmx.net"
    )
  })
}


# Run the app -------------------------------------------------------------

shinyApp(ui = ui, server = server)
