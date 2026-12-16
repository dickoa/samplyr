test_that("sampling_design() returns an empty sampling_design", {
  d <- sampling_design()

  expect_s3_class(d, "sampling_design")
  expect_true(is_sampling_design(d))
  expect_null(d$title)
  expect_equal(length(d$stages), 1)
  expect_equal(d$current_stage, 1L)
})

test_that("sampling_design() accepts a title", {
  d <- sampling_design(title = "My Survey")

  expect_equal(d$title, "My Survey")
})

test_that("the title must be a single character string", {
  expect_error(
    sampling_design(title = 123),
    "character",
    class = "samplyr_error_design_argument"
  )
  expect_error(
    sampling_design(title = c("a", "b")),
    "single string",
    class = "samplyr_error_design_argument"
  )
})

test_that("is_sampling_design() identifies a sampling_design", {
  d <- sampling_design()

  expect_true(is_sampling_design(d))
  expect_false(is_sampling_design(list()))
  expect_false(is_sampling_design(NULL))
  expect_false(is_sampling_design(data.frame()))
})

test_that("sampling_design() is the first call of a pipe", {
  # Should not error
  result <- sampling_design() |>
    stratify_by(region)

  expect_s3_class(result, "sampling_design")
})
