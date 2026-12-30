# Error detection webapp

<!-- badges: start -->

<!-- badges: end -->

This repo contains the source code of the [**error detection webapp**](https://errors.shinyapps.io/scrutiny/). It's a Shiny app that leverages the R package [scrutiny](https://lhdjung.github.io/scrutiny/) for error detection in science.

Run the app locally using this R code:

```
install.packages(c(
  "shiny", "bslib", "DT", "dplyr", "ggplot2", "ggrepel", "janitor", "readr",
  "rlang", "scrutiny", "stringr"
))
shiny::runGitHub("shiny_scrutiny", "lhdjung")
```

It needs [scrutiny](https://lhdjung.github.io/scrutiny/) 1.0.0 or later.

The app provides an intuitive web interface that brings the powers of scrutiny to the broader scientific public:

-   Consistency testing with GRIM, GRIMMER, and DEBIT. These tests assume that the raw data are whole numbers. Means of continuous measurements, such as weight or reaction time, would be flagged as inconsistent even if they are correct.

-   Duplicate detection

To check just a few values, the [INSPECT-SR Consistency Tester](https://errors.shinyapps.io/inspect-sr-means-variances/) is the simple option: type them in instead of uploading a file.

Run the tests with `Rscript tests.R`.

## License

Copyright (C) 2023 Lukas Jung. Licensed under the [GNU General Public License, version 3](LICENSE).
