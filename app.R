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
        select_column("min_col", "Minimum column:") |>
          tooltip(
            "If the data has columns with the lowest and highest possible \
            value, such as 1 and 7 for ratings from 1 to 7, choose them here \
            and below. GRIM and GRIMMER then also check whether means and SDs \
            are possible within these bounds. This is not done for \
            percentages."
          ),
        select_column("max_col", "Maximum column:"),
        selectInput(
          "decimal_mark",
          "Decimal mark:",
          choices = c(
            "Ask if unclear" = "ask",
            "Point, as in 1,234.5" = ".",
            "Comma, as in 1.234,5" = ","
          )
        ) |>
          tooltip(
            "The app never guesses which number is meant. \"1.200\" may be 1.2 \
            or 1200, and \"4,10\" may be 4.1 or a list. If your data have \
            such values, choose how to read them. Values that don't fit your \
            choice are left as text."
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
        "input.name_test !== 'GRIMMER'",
        selectInput(
          "mean_percent",
          label = "Mean or percentage?",
          choices = c("Mean", "Percentage")
        ) |>
          tooltip(
            "If the \"x\" column in your data contains percentages, \
            they will be deflated (that is, divided by 100) before testing. \
            For DEBIT, their SDs may be in percentage points (51.0) or \
            proportions (0.51). An SD without decimals is taken to be in \
            percentage points."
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
      # One per column: a number raised for lost zeros in one column would pad
      # correctly reported values in the other, flagging them falsely.
      numericInput(
        "digits_x",
        label = "Reported decimal places (mean):",
        value = 0L,
        min = 0,
        max = max_digits
      ) |>
        tooltip(
          "Software may drop trailing zeros or add them, but they are \
          important when testing for consistency. If you know how many \
          decimal places the source reported, enter it here: with 2, both \
          4.1 and 4.100 are tested as 4.10. Other decimals are kept, as in \
          4.125. With 0, each mean is tested as uploaded."
        ),
      conditionalPanel(
        "input.name_test !== 'GRIM'",
        numericInput(
          "digits_sd",
          label = "Reported decimal places (SD):",
          value = 0L,
          min = 0,
          max = max_digits
        ) |>
          tooltip(
            "As above, for the standard deviations. With 0, each is tested \
            as uploaded."
          ),
        selectInput(
          "sd_meaning",
          "SD reported as:",
          choices = c(
            "Sample SD" = "sd_sample",
            "Population SD" = "sd_pop",
            "Sample or population" = "sd_sample_or_pop",
            "Standard error" = "se"
          )
        ) |>
          tooltip(
            "Sample SDs divide by N \u2013 1, population SDs by N. Keep \"Sample \
            SD\", the most common kind, unless you have reason to doubt it: \
            \"Sample or population\" misses more wrong SDs. A standard error \
            is taken to be the sample SD divided by the square root of N. For \
            percentages and proportions, DEBIT also accepts the textbook \
            formula, sqrt(p * (1 \u2013 p) / N), which is slightly lower."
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
    uiOutput("inspect_types_note"),
    uiOutput("precision_note"),
    uiOutput("population_sd_note"),

    # Basic analyses -- two long cards side by side:
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header_help(
          "Results by case",
          "Your data, tested for consistency. Case numbers are the row \
          numbers of the data preview. \"Uninformative\" means that the test \
          can't fail: any values with these decimal places would pass at this \
          sample size. For example, GRIM is uninformative for means with \
          two decimal places if N is 100 or more. \"Bounds\" appears if you chose a minimum or \
          maximum column. It does not affect \"Consistency\"."
        ),
        DT::DTOutput("output_df"),
        # In the footer, because the table scrolls.
        card_footer(uiOutput("explanation")),
        max_height = "500px",
        full_screen = TRUE
      ),
      card(
        card_header_help(
          "Visualization",
          "Blue: consistent, red: inconsistent. For GRIM \
          and GRIMMER, the \
          grey background flags all combinations of mean and sample size \
          that fail GRIM, whether present in the data or not. A GRIMMER \
          inconsistency can also lie outside of it. DEBIT shows percentages \
          as proportions."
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
        "Simple summaries of testing your data. The rates only cover \
        informative cases, i.e., those that could have failed the test."
      ),
      styled_table_div("output_df_audit"),
      full_screen = TRUE
    ),
    uiOutput("refused_seq_note"),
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
          "Blue: consistent, red: inconsistent. The cross \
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
        inconsistent numbers above. It doesn't count if the test is \
        uninformative there, because it can't fail. \"Hits for\" a variable \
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
      list(x = "x", sd = "sd", n = "n")
    } else {
      list(
        x = input$x,
        sd = input$sd,
        n = input$n,
        items_col = input$items_col,
        min_col = input$min_col,
        max_col = input$max_col
      )
    }
  })

  # The name of an optional column, or NULL if none is chosen
  optional_col <- function(key) {
    if (isTruthy(chosen_cols()[[key]])) chosen_cols()[[key]]
  }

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
      trim_ws = TRUE,
      show_col_types = FALSE
    )
    # Placeholders that papers print for a missing value. Read as missing,
    # the row is dropped and counted; as text, it blocked the whole test.
    placeholders <- c(
      "", "NA", "N/A", "n/a", "NR", # fmt: skip
      "-", "\u2013", "\u2014", "\u2212", "\u2010", "\u2011"
    )
    out[] <- lapply(out, \(col) {
      col <- strip_invisible(col)
      replace(col, col %in% placeholders, NA)
    })
    # Otherwise, the duplicate summaries fail on an empty table.
    validate(need(nrow(out) > 0L, "ERROR: The file has no data rows."))
    out
  })

  # The upload or, optionally, the example `pigs5` data:
  raw_data <- reactive({
    if (!input$use_example_data_pigs5) {
      return(uploaded())
    }
    # scrutiny 1.0.0 stores `pigs5` as numbers; its values were reported to two
    # decimal places. As text, like an upload.
    mutate(
      pigs5,
      across(c(x, sd), \(col) formatC(col, format = "f", digits = 2)),
      n = as.character(n)
    )
  })

  # Offer the columns of the upload in the sidebar, preselecting "x" etc. Only a
  # new upload may do so: on `raw_data()`, the example data reset the choices.
  observe({
    # An unreadable file is reported where the data are shown.
    cols <- tryCatch(names(uploaded()), error = \(e) NULL)
    if (is.null(cols)) {
      return()
    }
    for (key in c("x", "sd", "n", "items_col", "min_col", "max_col")) {
      preferred <- c(if (!endsWith(key, "_col")) key, isolate(input[[key]]))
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
    out <- raw_data()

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

  # How the user says numbers are written. The example data has points.
  decimal_mark <- reactive({
    if (input$use_example_data_pigs5) "." else input$decimal_mark
  })

  # The same by column. The app needn't ask about numbers it wrote itself.
  decimal_marks <- reactive({
    df <- named_data()
    marks <- set_names(rep(decimal_mark(), ncol(df)), names(df))
    # By their names in the file, which has the columns in the same order
    marks[marks == "ask" & is_written_by_app(raw_data())] <- "."
    marks
  })

  # The number in each cell, still as text for its trailing zeros. NA if it holds
  # none, or if that is unclear.
  numbers <- reactive(Map(read_numbers, named_data(), decimal_marks()))

  # What the user must decide about before all columns can be compared
  unclear <- reactive(find_unclear(named_data(), decimal_marks()))

  # Columns become numeric if they only hold numbers. Otherwise, they stay as
  # uploaded. `x` and `sd` always stay text, for their trailing zeros.
  user_data <- reactive({
    out <- named_data()
    for (col in names(out)) {
      number <- numbers()[[col]]
      is_number <- !is.na(number)
      if (col %in% c("x", "sd")) {
        out[[col]][is_number] <- number[is_number]
      } else if (all(is_number | is.na(out[[col]]))) {
        out[[col]] <- as.numeric(number)
      }
    }
    format_after_upload(out)
  })

  # A new upload means the user wants to see it, not the example data, which
  # would otherwise keep silently taking precedence. Settings that describe the
  # last file say nothing about this one: the old number of decimal places would
  # flag correct new means, as would taking them for percentages, and too many
  # items clear real inconsistencies.
  observeEvent(input$input_df, {
    updateCheckboxInput(session, "use_example_data_pigs5", value = FALSE)
    updateSelectInput(session, "decimal_mark", selected = "ask")
    updateSelectInput(session, "mean_percent", selected = "Mean")
    updateNumericInput(session, "digits_x", value = 0)
    updateNumericInput(session, "digits_sd", value = 0)
    updateSelectInput(session, "sd_meaning", selected = "sd_sample")
    updateNumericInput(session, "items", value = 1)
    was_set <- c(
      "Decimal mark" = !identical(input$decimal_mark, "ask"),
      "Mean or percentage?" = !identical(input$mean_percent, "Mean"),
      "Reported decimal places (mean)" = isTRUE(input$digits_x != 0),
      "Reported decimal places (SD)" = isTRUE(input$digits_sd != 0),
      "SD reported as" = !identical(input$sd_meaning, "sd_sample"),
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
    input$name_test != "GRIMMER" && input$mean_percent == "Percentage"
  })

  # Items apply only where the sidebar shows them. A value left in the hidden
  # field would otherwise coarsen the granularity of percentages, clearing real
  # inconsistencies.
  uses_items <- reactive({
    input$name_test == "GRIMMER" ||
      (input$name_test == "GRIM" && input$mean_percent == "Mean")
  })

  # So do the bounds. Percentages are from 0 to 100 anyway, and DEBIT is about data
  # that are only 0 and 1.
  uses_bounds <- reactive({
    uses_items() &&
      length(c(optional_col("min_col"), optional_col("max_col"))) > 0L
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

  # Display uploaded data:
  output$uploaded_data <- DT::renderDT(long_table(user_data(), rownames = TRUE))

  # Which values need a decimal mark, how did the chosen one read them, and which
  # don't fit it?
  output$decimal_mark_note <- renderUI({
    # If there is nothing to show, the table below says why.
    df <- tryCatch(named_data(), error = \(e) NULL)
    if (is.null(df)) {
      return()
    }
    decided <- find_decided(df, decimal_mark())
    misfits <- find_misfits(df, numbers(), decimal_mark())
    messages <- c(
      if (length(unclear()) > 0L) unclear_message(unclear()),
      if (length(decided) > 0L) decided_message(decided, decimal_mark()),
      if (length(misfits) > 0L) misfit_message(misfits, decimal_mark())
    )
    htmltools::tagList(lapply(messages, \(message) {
      tags$p(class = "text-warning-emphasis", paste("\u26a0", message))
    }))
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

    # Only optional columns that this test uses may stop it.
    optional <- c(items = "items_col", minimum = "min_col", maximum = "max_col")
    optional <- if (uses_items()) unlist(lapply(optional, optional_col))
    for (role in names(optional)) {
      col <- optional[[role]]
      others <- c(
        unlist(chosen_cols()[c("x", "sd", "n")]),
        optional[names(optional) != role]
      )
      # First, because a key column was renamed and would not be found.
      validate(need(
        !col %in% others,
        paste0(
          "ERROR: The \"",
          col,
          "\" column can't be the ",
          role,
          " column as well."
        )
      ))
      validate(need(
        col %in% names(df),
        paste0(
          "ERROR: ",
          str_to_sentence(role),
          " column \"",
          col,
          "\" not found in the data."
        )
      ))
    }
    items_col_name <- if ("items" %in% names(optional)) optional[["items"]]
    bounds_cols <- unname(optional[names(optional) != "items"])

    # Exclude incomplete rows. A missing item count would otherwise come back as
    # "Undecidable". Without a minimum or maximum, there is just no such check.
    cols_tested <- c(required_cols, items_col_name, bounds_cols)
    as_uploaded <- named_data()[cols_tested]
    case <- which(complete.cases(
      as_uploaded[c(required_cols, items_col_name)]
    ))
    validate(need(
      length(case) > 0L,
      "ERROR: No rows have all of the required columns."
    ))
    df <- df[case, ]
    as_uploaded <- as_uploaded[case, ]
    tested <- lapply(numbers()[cols_tested], `[`, case)

    # Nothing is tested until every value is a number beyond doubt.
    unclear <- find_unclear(as_uploaded, decimal_marks()[cols_tested])
    if (length(unclear) > 0L) {
      validate(paste("ERROR:", unclear_message(unclear)))
    }
    for (col in cols_tested) {
      bad <- as_uploaded[[col]][
        is.na(tested[[col]]) & !is.na(as_uploaded[[col]])
      ]
      validate(need(
        length(bad) == 0L,
        paste0(
          "ERROR: The \"",
          col,
          "\" column must contain numbers only",
          if (decimal_mark() != "ask") {
            paste0(", written with ", name_mark(decimal_mark()))
          },
          ". Found: ",
          quote_values(bad)
        )
      ))
    }
    # The SD of a percentage can't be above 100 percentage points, either.
    for (key in if (percent()) setdiff(required_cols, "n")) {
      number <- as.numeric(tested[[key]])
      bad <- as_uploaded[[key]][number < 0 | number > 100]
      validate(need(
        length(bad) == 0L,
        paste(
          if (key == "x") "ERROR: Percentages" else "ERROR: SDs of percentages",
          "must be between 0 and 100. Found:",
          quote_values(bad)
        )
      ))
    }
    if (length(bounds_cols) == 2L) {
      limits <- lapply(tested[bounds_cols], as.numeric)
      crossed <- which(limits[[1L]] > limits[[2L]])
      validate(need(
        length(crossed) == 0L,
        paste(
          "ERROR: The minimum can't be higher than the maximum. Found:",
          quote_values(paste(
            as_uploaded[[bounds_cols[1L]]][crossed],
            "to",
            as_uploaded[[bounds_cols[2L]]][crossed]
          ))
        )
      ))
    }
    find_not_counts <- function(col) {
      number <- as.numeric(tested[[col]])
      as_uploaded[[col]][!is_whole_number(number) | number < 1]
    }

    # The items go to scrutiny as an `items_averaged` column, from the items
    # column or the sidebar. Set here, not at upload: duplicate analysis must
    # see the data as uploaded. DEBIT takes no items.
    items <- if (input$name_test != "DEBIT" && is.null(items_col_name)) {
      effective_items()
    }
    if (!is.null(items_col_name)) {
      bad_items <- find_not_counts(items_col_name)
      validate(need(
        length(bad_items) == 0L,
        paste0(
          "ERROR: The items column (\"",
          items_col_name,
          "\") must contain positive whole numbers only. Found: ",
          quote_values(bad_items)
        )
      ))
      items <- as.numeric(tested[[items_col_name]])
      df[[items_col_name]] <- NULL
    }

    # Results of an earlier test are recomputed. `data_type` can't be.
    if (is_earlier_verdict(df)) {
      df <- select(df, -any_of(setdiff(columns_of_test, "data_type")))
    }
    if ("scrutiny_app_version" %in% names(df)) {
      df <- select(df, -any_of(columns_of_download))
    }
    # All others are the user's own. Set aside, because scrutiny adds columns of
    # the same names, until rename_after_testing().
    is_own <- names(df) %in% c(columns_of_test, columns_of_app)
    names(df)[is_own] <- paste0(".", names(df)[is_own])
    if (!is.null(items)) {
      df$items_averaged <- as.integer(round(items))
    }
    bad_n <- find_not_counts("n")
    validate(need(
      length(bad_n) == 0L,
      paste(
        "ERROR: The sample size column must contain positive whole numbers",
        "only. Found:",
        quote_values(bad_n)
      )
    ))
    # Accepted as whole, so make it whole: it may have a floating-point artefact.
    df$n <- round(as.numeric(tested$n))
    df <- format_after_upload(df)
    for (key in setdiff(required_cols, "n")) {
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
    # A blank field means as uploaded. Otherwise, 2.9 was truncated to 2 and 40
    # tested every value at 40 decimal places. `numericInput` bounds don't
    # stop typed values.
    for (key in if (input$name_test == "GRIM") "x" else c("x", "sd")) {
      value <- input[[paste0("digits_", key)]]
      validate(need(
        !isTruthy(value) ||
          (value >= 0 && value <= max_digits && is_whole_number(value)),
        sprintf(
          "ERROR: \"Reported decimal places (%s)\" must be a whole number from 0 to %d.",
          if (key == "x") "mean" else "SD",
          max_digits
        )
      ))
    }
    bound <- function(key) {
      if (uses_bounds() && !is.null(optional_col(key))) {
        as.numeric(numbers()[[optional_col(key)]][case])
      } else {
        rep(NA_real_, length(case))
      }
    }
    list(
      # An `sd` that GRIM doesn't test stays as uploaded, zeros and all. `n` is a
      # double because scrutiny multiplies it by the mean, which stopped GRIMMER
      # beyond the integer range if the SD was 0.
      df = mutate(
        df,
        across(
          any_of(c("x", "n", if (input$name_test != "GRIM") "sd")),
          as.numeric
        )
      ),
      digits_x = digits_declared(df$x, input$digits_x),
      digits_sd = if (input$name_test == "GRIM") {
        NULL
      } else {
        digits_declared(df$sd, input$digits_sd)
      },
      min = bound("min_col"),
      max = bound("max_col"),
      case = case
    )
  })

  # The same without the rows that scrutiny refuses to test, and with percentages
  # as the proportions that DEBIT needs. GRIM converts them itself.
  mapper_input <- reactive(tested()$input)

  # How many rows the tests never saw. Silence here would understate the
  # denominator of every rate the app reports.
  n_dropped <- reactive(nrow(user_data()) - nrow(testable_data()))

  output$dropped_rows_note <- renderUI({
    n_all <- nrow(user_data())
    refused <- tested()$refused
    reasons <- c(
      if (n_dropped() > 0L) {
        sprintf(
          "%d of %d row(s) were excluded from testing because a required
          value was missing.",
          n_dropped(),
          n_all
        )
      },
      if (nrow(refused) > 0L) {
        sprintf(
          "%d of %d row(s) were excluded because %s can't test them: %s.",
          nrow(refused),
          n_all,
          input$name_test,
          name_refused(refused$case, refused$reason)
        )
      }
    )
    if (length(reasons) == 0L) {
      return(NULL)
    }
    tags$p(
      class = "text-warning-emphasis",
      paste("\u26a0", paste(reasons, collapse = " ")),
      sprintf(
        "Reported counts and rates below cover the remaining %d row(s) only.",
        nrow(tested_df())
      )
    )
  })

  # Downloads from the INSPECT-SR Consistency Tester have the kind of data in
  # `type`, row by row, but the tests here treat all rows alike. The other columns
  # tell it from a `type` of the user's own.
  output$inspect_types_note <- renderUI({
    # If there is nothing to test, the tables below say why.
    df <- tryCatch(mapper_input()$df, error = \(e) NULL)
    if (!all(c("type", "test", "consistent", "inconsistency") %in% names(df))) {
      return()
    }
    n_any <- sum(df$type %in% "Any mean")
    other <- if (percent()) "Whole-number mean" else "Percentage"
    n_other <- sum(df$type %in% other)
    notes <- c(
      if (n_any > 0L) {
        sprintf(
          "%d row(s) have the type \"Any mean\" from the INSPECT-SR Consistency
          Tester. Remove them from your file unless you know that their raw data
          are whole numbers. Otherwise, they may be flagged even if they are
          correct.",
          n_any
        )
      },
      if (n_other > 0L) {
        sprintf(
          "%d row(s) have the type \"%s\" from the INSPECT-SR Consistency Tester
          but are tested as %s, so their results may be wrong. Upload them in a
          separate file and choose %s.",
          n_other,
          other,
          if (percent()) "percentages" else "means",
          if (percent()) {
            "\"Mean\" under \"Mean or percentage?\""
          } else {
            "\"Percentage\" under \"Mean or percentage?\", with GRIM or DEBIT"
          }
        )
      }
    )
    htmltools::tagList(lapply(notes, \(note) {
      tags$p(class = "text-warning-emphasis", paste("\u26a0", note))
    }))
  })

  # Lost trailing zeros can't be detected, only suspected: a column whose
  # values show different numbers of decimal places. Excel drops such zeros,
  # and a lost zero only ever clears inconsistencies. It also adds zeros if a
  # column is formatted that way, and those flag correct values.
  output$precision_note <- renderUI({
    ti <- test_input()
    notes <- lapply(c("x", "sd"), function(key) {
      digits <- ti[[paste0("digits_", key)]]
      if (length(digits) == 0L) {
        return(NULL)
      }
      col <- chosen_cols()[[key]]
      setting <- sprintf(
        "\"Reported decimal places (%s)\"",
        if (key == "x") "mean" else "SD"
      )
      declared <- input[[paste0("digits_", key)]]
      without_padding <- digits_without_padding(testable_data()[[key]])

      note <- if (isTRUE(declared > 0)) {
        if (any(digits > declared)) {
          sprintf(
            "%d value(s) in the \"%s\" column have more decimal places than
            the %d set as %s. They are tested at their own precision. Check
            the source.",
            sum(digits > declared),
            col,
            as.integer(declared),
            setting
          )
        }
      } else if (length(unique(digits)) > 1L) {
        sprintf(
          "Values in the \"%s\" column show between %d and %d decimal
          places, and each is tested at its own precision. Check the source:
          if it reported them all with %d, trailing zeros were lost (e.g., by
          Excel), so set %s in the sidebar to %d.
          If it really mixed precisions, leave the setting alone: padding
          values reported with fewer decimals creates false inconsistencies.",
          col,
          min(digits),
          max(digits),
          max(digits),
          setting,
          max(digits)
        )
      } else if (!is.null(without_padding)) {
        sprintf(
          "Most values in the \"%s\" column end in zero at %d decimal
          place(s). Check the source: if it reported fewer, the zeros were
          added (e.g., by Excel) and create false inconsistencies, so %s.
          If it really reported %d, leave the setting alone: fewer would clear
          real inconsistencies.",
          col,
          digits[1L],
          if (without_padding > 0L) {
            sprintf("set %s in the sidebar to %d", setting, without_padding)
          } else {
            "remove them in your file"
          },
          digits[1L]
        )
      }
      if (!is.null(note)) {
        tags$p(class = "text-warning-emphasis", paste("\u26a0", note))
      }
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
  tested <- reactive({
    # Forced here, not left as lazy arguments: evaluated inside scrutiny, a
    # validate() message is rethrown as a raw error instead of rendering.
    name_test <- input$name_test
    method <- rounding_method()
    sd_meaning <- input$sd_meaning
    ti <- test_input()
    is_percent <- percent()

    if (name_test == "DEBIT" && !is_percent) {
      msg_error <- paste(
        "ERROR: DEBIT only works with means and SDs of binary data. If these are",
        "percentages, choose \"Percentage\" in the sidebar."
      )
      validate(
        need(all(between(ti$df$x, 0, 1)), msg_error),
        need(all(between(ti$df$sd, 0, 1)), msg_error)
      )
    }

    accepted <- test_accepted(seq_along(ti$case), \(rows) {
      test_rows(input_rows(ti, rows), name_test, is_percent, sd_meaning, method)
    })
    refused <- mutate(accepted$refused, case = ti$case[row])
    validate(need(
      !is.null(accepted$result),
      paste0(
        "ERROR: ",
        name_test,
        " can't test any of the rows: ",
        name_refused(refused$case, refused$reason),
        "."
      )
    ))
    c(accepted$result, list(refused = refused))
  })

  tested_df <- reactive(tested()$out)

  # One per case, or NULL if there is nothing to check
  bounds <- reactive({
    if (uses_bounds()) {
      ti <- mapper_input()
      check_bounds(
        tested_df(),
        ti$min,
        ti$max,
        rounding_method(),
        input$sd_meaning
      )
    }
  })

  # One per case
  uninformative <- reactive(tested()$uninformative)

  # The setting for SDs applies to all rows, so a wrong one makes correct SDs look
  # wrong. Only for DEBIT: in GRIMMER, wrong SDs often fit as population SDs, too.
  output$population_sd_note <- renderUI({
    if (input$name_test != "DEBIT" || input$sd_meaning != "sd_sample") {
      return(NULL)
    }
    # If there is nothing to show, the table below says why.
    tested <- tryCatch(tested(), error = \(e) NULL)
    case <- tested$input$case[tested$out$consistency %in% FALSE]
    if (length(case) == 0L) {
      return(NULL)
    }
    # From before as_proportions(), where the kind of SD can matter, too
    rows <- match(case, test_input()$case)
    as_population <- test_rows(
      input_rows(test_input(), rows),
      "DEBIT",
      percent(),
      "sd_pop",
      rounding_method()
    )
    n_fitting <- sum(as_population$out$consistency, na.rm = TRUE)
    if (n_fitting == 0L) {
      return(NULL)
    }
    tags$p(
      class = "text-warning-emphasis",
      sprintf(
        "\u26a0 %d of %d inconsistent case(s) would be consistent if the SDs were
        population SDs. Check the source: if it reported these, set \"SD reported
        as\" in the sidebar to \"Population SD\", which applies to all rows.",
        n_fitting,
        length(case)
      )
    )
  })

  # What is shown and downloaded: values as reported, at their tested precision.
  results_by_case <- reactive({
    df <- tested_df()
    df$uninformative <- uninformative()
    df$bounds <- bounds()
    df |>
      relocate(
        any_of(columns_of_app),
        .after = any_of(c("consistency", "reason"))
      ) |>
      as_reported(mapper_input()$sd_in_points) |>
      format_after_upload() |>
      format_tested_values() |>
      rename_after_testing(percent(), case = mapper_input()$case)
  })

  # On screen, with verdicts in words.
  results_display <- reactive(label_consistency(results_by_case()))

  output$output_df <- DT::renderDT(
    long_table(results_display(), selection = "single")
  )

  # The selected row, and the results it was selected in. After a new test, the
  # browser still reports the old selection until it has drawn the new table.
  selection <- reactiveVal()
  observeEvent(input$output_df_rows_selected, ignoreNULL = FALSE, {
    row <- input$output_df_rows_selected
    selection(if (!is.null(row)) list(row = row, tested = tested()))
  })

  # Only for one case at a time, because scrutiny takes a while to explain thousands.
  output$explanation <- renderUI({
    # If there is nothing to show, the table above says why.
    tested <- tryCatch(tested(), error = \(e) NULL)
    if (is.null(tested)) {
      return(NULL)
    }
    row <- selection()$row
    if (is.null(row) || !identical(selection()$tested, tested)) {
      return("Select a row to see why it is consistent or inconsistent.")
    }
    shown <- results_display()[row, ]
    div(
      style = "max-height: 200px; overflow-y: auto;",
      tags$p(tags$strong(paste0("Case ", shown$Case, ": ", shown$Consistency))),
      lapply(explain_case(tested, row), tags$p)
    )
  })

  # The excluded rows travel with the summary, so that a downloaded rate
  # doesn't lose its denominator.
  df_audit <- reactive({
    df <- tested_df()
    out <- mutate(audit(df), excluded_rows = n_dropped())
    if (nrow(tested()$refused) > 0L) {
      out$refused_rows <- nrow(tested()$refused)
    }
    # scrutiny's rates cover all cases. Those that can't fail say nothing, so
    # they would understate how much of what was tested is inconsistent.
    informative <- !uninformative() & !is.na(df$consistency)
    rate <- \(x) if (any(informative)) mean(x[informative]) else NA_real_
    out$emp_incon <- rate(!df$consistency)
    # GRIM's summary has the count already.
    if (input$name_test == "GRIM") {
      out$exp_incon <- rate(df$exp_incon)
    } else {
      out <- mutate(out, testable_cases = sum(informative), .after = all_cases)
    }
    # These were tested as proportions.
    if (input$name_test == "DEBIT" && percent()) {
      out <- mutate(out, across(c(mean_x, mean_sd), \(mean) mean * 100))
    }
    if (uses_bounds()) {
      out <- mutate(
        out,
        bounds_cases = sum(!is.na(bounds())),
        out_of_bounds = sum(bounds() != "Passed", na.rm = TRUE),
        .before = excluded_rows
      )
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
    sd_meaning <- input$sd_meaning
    ti <- mapper_input()
    is_percent <- percent()
    steps <- seq_len(dispersion_steps())
    msg_none <- "No inconsistent cases to disperse from."
    inconsistent <- which(!tested_df()$consistency)
    validate(need(length(inconsistent) > 0L, msg_none))

    groups <- split(
      inconsistent,
      paste(
        ti$digits_x[inconsistent],
        ti$digits_sd[inconsistent],
        ti$sd_in_points[inconsistent]
      )
    )
    disperse <- function(rows) {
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
          sd_meaning = sd_meaning,
          rounding = method
        ),
        "DEBIT" = debit_map_seq(
          df,
          digits_x = dp_x,
          digits_sd = dp_sd,
          dispersion = steps,
          data_type = "integer",
          sd_meaning = sd_meaning,
          rounding = method
        )
      ))
      if (input$name_test == "DEBIT" && sd_meaning == "se") {
        out$consistency <- out$consistency | fits_textbook_se(out, method)
      }
      # `case` counts rows of what the mapper saw. It is left alone in
      # `out`, since `audit()` refuses edited output; `case` points it
      # back at the rows of the upload.
      list(
        out = out,
        uninformative = is_uninformative(out, sd_meaning, method),
        case = ti$case[rows[out$case]],
        sd_in_points = ti$sd_in_points[rows[1L]]
      )
    }
    # Values near the reported ones can be too large even if those are not.
    accepted <- lapply(unname(groups), test_accepted, test = disperse)
    refused <- bind_rows(lapply(accepted, `[[`, "refused")) |>
      mutate(case = ti$case[row]) |>
      arrange(case)
    parts <- lapply(accepted, `[[`, "result")
    parts <- Filter(\(part) NROW(part$out) > 0L, parts)
    validate(need(
      length(parts) > 0L,
      if (nrow(refused) > 0L) refused_seq_message(refused) else msg_none
    ))
    list(
      refused = refused,
      out = lapply(parts, `[[`, "out"),
      uninformative = lapply(parts, `[[`, "uninformative"),
      case = lapply(parts, `[[`, "case"),
      sd_in_points = lapply(parts, `[[`, "sd_in_points")
    )
  })

  output$refused_seq_note <- renderUI({
    # If there is nothing to show, the table below says why.
    refused <- tryCatch(tested_seq_parts()$refused, error = \(e) NULL)
    if (NROW(refused) > 0L) {
      tags$p(
        class = "text-warning-emphasis",
        paste("\u26a0", refused_seq_message(refused))
      )
    }
  })

  # The bound table is for display and download only; the summary and plot
  # work on the parts.
  tested_df_seq <- reactive({
    parts <- tested_seq_parts()
    out <- bind_plain(Map(as_reported, parts$out, parts$sd_in_points))
    out$case <- unlist(parts$case)
    out$uninformative <- unlist(parts$uninformative)
    out |>
      relocate(uninformative, .after = consistency) |>
      arrange(case)
  })

  df_audit_seq <- reactive({
    parts <- tested_seq_parts()
    cases <- unlist(lapply(parts$case, unique))
    # Where the test can't fail, a consistent value set is no hit. Not NA, from
    # which audit() would conclude that the number of hits is unknown.
    audits <- Map(function(part, uninformative, in_points) {
      part$consistency[uninformative] <- FALSE
      out <- audit(part)
      # As tested: 4.1 would read as consistent, and 0.456 was shown as 0.46.
      digits <- intersect(c("digits_x", "digits_sd"), names(part))
      out[digits] <- part[rep(1L, nrow(out)), digits]
      out <- format_tested_values(as_reported(out, in_points))
      select(out, -all_of(digits))
    }, parts$out, parts$uninformative, parts$sd_in_points)
    bind_rows(audits) |>
      mutate(case = cases, .before = 1L) |>
      arrange(case)
  })

  results_seq_display <- reactive({
    tested_df_seq() |>
      format_tested_values() |>
      rename_after_testing_seq(percent()) |>
      label_consistency()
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

  # Every cell is compared as a number if it is one, and as uploaded otherwise. By
  # cell, not by column: next to a single "n.r.", 5.30 would no longer match 5.3.
  duplicate_data <- reactive({
    df <- named_data()
    if (length(unclear()) > 0L) {
      validate(paste("ERROR:", unclear_message(unclear())))
    }
    df[] <- Map(spell_alike, df, numbers())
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

  # Without these, the results can't be reproduced from the file. Not just
  # `rounding` etc., which would overwrite an uploaded column of that name.
  mark_setting <- reactive({
    list(
      test_decimal_mark = switch(
        decimal_mark(),
        "." = "point",
        "," = "comma",
        "none chosen"
      )
    )
  })
  test_settings <- reactive({
    places <- \(value) if (isTruthy(value)) value else 0
    c(
      list(test_rounding = rounding_method(), test_data_type = "integer"),
      mark_setting(),
      list(
        # The number, or the name of the column that has it
        test_items_averaged = if (uses_items() && items_col_active()) {
          chosen_cols()$items_col
        } else {
          effective_items()
        },
        test_decimal_places_mean = places(input$digits_x)
      ),
      if (input$name_test != "GRIM") {
        list(
          test_decimal_places_sd = places(input$digits_sd),
          test_sd_meaning = input$sd_meaning
        )
      },
      if (uses_bounds()) {
        list(
          test_minimum = optional_col("min_col") %||% "none",
          test_maximum = optional_col("max_col") %||% "none"
        )
      }
    )
  })
  test_settings_seq <- reactive({
    c(test_settings(), list(test_dispersion = dispersion_steps()))
  })

  # The name of a downloaded file will be "<input file name (without
  # extension)>_<selected consistency test>.csv". For example, after
  # GRIM-testing "pigs1.csv", the downloaded file will be called
  # "pigs1_GRIM.csv". The file itself has `results_by_case()`: renaming can't be
  # part of the definition of `tested_df()` itself without breaking compatibility
  # with `audit()` etc.

  # Results by case:
  output$download_consistency_test <- downloadHandler(
    filename = function() {
      format_download_file_name(name_input_file(), input$name_test)
    },
    content = function(file) {
      write_download(results_by_case(), file, test_settings())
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
          format_tested_values() |>
          rename_after_testing_seq(percent()),
        file,
        test_settings_seq()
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
        test_settings_seq()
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
        file,
        mark_setting()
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
        file,
        mark_setting()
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
        file,
        mark_setting()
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
        file,
        mark_setting()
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
        file,
        mark_setting()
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
        file,
        mark_setting()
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
      "To check just a few values, the",
      a(
        "INSPECT-SR Consistency Tester",
        href = "https://errors.shinyapps.io/inspect-sr-means-variances/"
      ),
      "is the simple option: type them in instead of uploading a file. It can",
      "also recalculate the p-values of t-tests.",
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
