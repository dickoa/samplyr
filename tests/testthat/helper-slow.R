## Tests skipped on CRAN for their time

## A test that took more than 0.2 s on a fast machine calls skip_if_slow()
## first. CRAN runs the rest, which keeps its check within a few minutes.
## Continuous integration and local runs set NOT_CRAN to true and run every
## test.
skip_if_slow <- function() {
  testthat::skip_on_cran()
}
