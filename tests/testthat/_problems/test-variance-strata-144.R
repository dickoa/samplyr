# Extracted from test-variance-strata.R:144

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

# test -------------------------------------------------------------------------
expect_error(
    read_design(vs_file_with(list(vars = list("region"), variance_strata = 1))),
    class = "samplyr_error_design_file_malformed"
  )
expect_error(
    read_design(vs_file_with(list(
      vars = list("region"),
      variance_strata = list()
    ))),
    class = "samplyr_error_design_file_malformed"
  )
