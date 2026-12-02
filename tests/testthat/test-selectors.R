test_that("stratify_by() rejects tidy-select helpers and expressions", {
  expect_error(
    sampling_design() |>
      stratify_by(starts_with("reg")),
    class = "samplyr_error_grouping_variables"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region == "A"),
    class = "samplyr_error_grouping_variables"
  )
})

test_that("cluster_by() rejects tidy-select helpers and expressions", {
  expect_error(
    sampling_design() |>
      cluster_by(ends_with("_id")),
    class = "samplyr_error_grouping_variables"
  )

  expect_error(
    sampling_design() |>
      cluster_by(paste0("ea", "_id")),
    class = "samplyr_error_grouping_variables"
  )
})
