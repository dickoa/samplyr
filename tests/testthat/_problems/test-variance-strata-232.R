# Extracted from test-variance-strata.R:232

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
vs_file_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_file_with <- function(strata, stage = 1L) {
  doc <- jsonlite::fromJSON(
    design_json(vs_file_design()),
    simplifyVector = FALSE
  )
  doc$design$stages[[stage]]$strata <- strata
  as.character(jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null"))
}
vs_frame <- function() {
  data.frame(
    id = 1:40,
    region = rep(c("a", "b", "c", "d"), each = 10),
    pair = rep(c(1, 1, 2, 2), each = 10),
    y = 1:40
  )
}
vs_design <- function(n = 1) {
  sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = n)
}
vs_entry_points <- function(design, frame) {
  quiet <- function(expr) suppressMessages(suppressWarnings(expr))
  list(
    execute = function() quiet(execute(design, frame, seed = 1)),
    validate_frame = function() quiet(validate_frame(design, frame)),
    variance_estimators = function() quiet(variance_estimators(design, frame)),
    read_design = function() {
      quiet(execute(read_design(design_json(design)), frame, seed = 1))
    }
  )
}

# test -------------------------------------------------------------------------
frame <- vs_frame()
cases <- list(
    samplyr_error_frame_missing_vars = frame[names(frame) != "pair"],
    samplyr_error_variance_strata_mapping = transform(
      frame,
      pair = replace(pair, 3, NA)
    ),
    samplyr_error_variance_strata_split = transform(
      frame,
      pair = replace(pair, 3, 9)
    ),
    samplyr_error_variance_strata_singleton = transform(
      frame,
      pair = ifelse(region == "d", 3, pair)
    )
  )
reached <- character(0)
for (class in names(cases)) {
    for (entry in names(vs_entry_points(vs_design(), cases[[class]]))) {
      expect_error(
        vs_entry_points(vs_design(), cases[[class]])[[entry]](),
        class = class,
        label = paste(class, entry)
      )
      reached <- c(reached, paste(class, entry))
    }
  }
