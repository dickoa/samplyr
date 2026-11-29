test_that("draw() adds selection parameters to design", {
  d <- sampling_design() |>
    draw(n = 100)

  expect_s3_class(d, "sampling_design")
  expect_false(is.null(d$stages[[1]]$draw_spec))
  expect_equal(d$stages[[1]]$draw_spec$n, 100)
  expect_equal(d$stages[[1]]$draw_spec$method, "srswor")
})

test_that("draw() accepts frac instead of n", {
  d <- sampling_design() |>
    draw(frac = 0.1)

  expect_equal(d$stages[[1]]$draw_spec$frac, 0.1)
  expect_null(d$stages[[1]]$draw_spec$n)
})

test_that("draw() requires n or frac for fixed-size methods", {
  expect_error(
    sampling_design() |> draw(),
    "n.*frac"
  )

  expect_error(
    sampling_design() |> draw(method = "srswor"),
    "n.*frac"
  )
})

test_that("draw() rejects both n and frac", {
  expect_error(
    sampling_design() |> draw(n = 100, frac = 0.1),
    "not both"
  )
})

test_that("draw() rejects frac when allocation method is specified", {
  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(frac = 0.1),
    "cannot be combined"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "equal") |>
      draw(frac = c(A = 0.1, B = 0.2)),
    "cannot be combined"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(0.1, 0.2))),
    "cannot be combined"
  )
})

test_that("draw() validates method", {
  # Valid methods
  expect_no_error(sampling_design() |> draw(n = 100, method = "srswor"))
  expect_no_error(sampling_design() |> draw(n = 100, method = "srswr"))
  expect_no_error(sampling_design() |> draw(n = 100, method = "systematic"))

  # Invalid method
  expect_error(
    sampling_design() |> draw(n = 100, method = "invalid"),
    "Unknown sampling method"
  )
})

test_that("draw() with bernoulli requires n or frac", {
  expect_error(
    sampling_design() |> draw(method = "bernoulli"),
    "requires.*n.*or.*frac"
  )

  expect_error(
    sampling_design() |> draw(n = 100, frac = 0.1, method = "bernoulli"),
    "not both"
  )

  expect_no_error(
    sampling_design() |> draw(frac = 0.1, method = "bernoulli")
  )

  expect_no_error(
    sampling_design() |> draw(n = 100, method = "bernoulli")
  )
})

test_that("draw() with PPS methods requires mos", {
  pps_methods <- c(
    "pps_systematic",
    "pps_brewer",
    "pps_cps",
    "pps_sps",
    "pps_pareto",
    "pps_multinomial"
  )

  for (method in pps_methods) {
    expect_error(
      sampling_design() |> draw(n = 100, method = method),
      "mos"
    )
  }
})

test_that("draw() with pps_poisson requires n or frac", {
  expect_error(
    sampling_design() |> draw(method = "pps_poisson", mos = size),
    "requires.*n.*or.*frac"
  )

  expect_error(
    sampling_design() |>
      draw(n = 100, frac = 0.1, method = "pps_poisson", mos = size),
    "not both"
  )

  expect_no_error(
    sampling_design() |> draw(frac = 0.1, method = "pps_poisson", mos = size)
  )

  expect_no_error(
    sampling_design() |> draw(n = 100, method = "pps_poisson", mos = size)
  )
})

test_that("draw() with pps_cps requires n", {
  expect_error(
    sampling_design() |> draw(frac = 0.1, method = "pps_cps", mos = size),
    "n.*not.*frac"
  )

  expect_no_error(
    sampling_design() |> draw(n = 50, method = "pps_cps", mos = size)
  )
})

test_that("draw() validates n is positive", {
  expect_error(
    sampling_design() |> draw(n = 0),
    "positive"
  )

  expect_error(
    sampling_design() |> draw(n = -10),
    "positive"
  )
})

test_that("draw() validates n is integer", {
  expect_error(
    sampling_design() |> draw(n = 10.5),
    "integer"
  )
})

test_that("draw() rejects non-finite n values", {
  expect_error(
    sampling_design() |> draw(n = NA_real_),
    "NA, NaN, or Inf"
  )

  expect_error(
    sampling_design() |> draw(n = Inf),
    "NA, NaN, or Inf"
  )
})

test_that("draw() validates frac is positive", {
  expect_error(
    sampling_design() |> draw(frac = 0),
    "positive"
  )

  expect_error(
    sampling_design() |> draw(frac = -0.1),
    "positive"
  )
})

test_that("draw() validates frac <= 1 for WOR methods", {
  expect_error(
    sampling_design() |> draw(frac = 1.5, method = "srswor"),
    "cannot exceed 1"
  )
})

test_that("draw() rejects non-finite frac values", {
  expect_error(
    sampling_design() |> draw(frac = NA_real_),
    "NA, NaN, or Inf"
  )

  expect_error(
    sampling_design() |> draw(frac = Inf),
    "NA, NaN, or Inf"
  )
})

test_that("draw() allows frac > 1 for WR methods", {
  expect_no_error(
    sampling_design() |> draw(frac = 1.5, method = "srswr")
  )
})

test_that("draw() errors on double draw", {
  expect_error(
    sampling_design() |>
      draw(n = 100) |>
      draw(n = 50),
    class = "samplyr_error_stage_closed"
  )
})

test_that("draw() accepts data frame for n (custom allocation)", {
  sizes_df <- data.frame(region = c("A", "B"), n = c(100, 200))

  d <- sampling_design() |>
    stratify_by(region) |>
    draw(n = sizes_df)

  expect_true(is.data.frame(d$stages[[1]]$draw_spec$n))
  expect_equal(nrow(d$stages[[1]]$draw_spec$n), 2)
})

test_that("draw() accepts data frame for frac (custom allocation)", {
  rates_df <- data.frame(region = c("A", "B"), frac = c(0.1, 0.2))

  d <- sampling_design() |>
    stratify_by(region) |>
    draw(frac = rates_df)

  expect_true(is.data.frame(d$stages[[1]]$draw_spec$frac))
  expect_equal(nrow(d$stages[[1]]$draw_spec$frac), 2)
})

test_that("draw() with data frame requires stratification", {
  sizes_df <- data.frame(region = c("A", "B"), n = c(100, 200))

  expect_error(
    sampling_design() |> draw(n = sizes_df),
    "stratify"
  )
})

test_that("draw() validates data frame has required columns", {
  # Missing stratification variable
  sizes_df <- data.frame(wrong_col = c("A", "B"), n = c(100, 200))

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = sizes_df),
    "missing"
  )

  # Missing n column
  sizes_df <- data.frame(region = c("A", "B"), wrong_col = c(100, 200))

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = sizes_df),
    "n"
  )
})

test_that("draw() validates custom n data frame values", {
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("A", "B"), n = c(1, NA_real_))),
    "finite numbers"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("A", "B"), n = c(1.5, 2))),
    "integer-valued"
  )
})

test_that("draw() validates custom frac data frame values", {
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(NA_real_, 0.3))),
    "finite numbers"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(1.2, 0.3))),
    "cannot exceed 1"
  )
})

test_that("draw() accepts round parameter", {
  d_up <- sampling_design() |>
    draw(frac = 0.1, round = "up")
  expect_equal(d_up$stages[[1]]$draw_spec$round, "up")

  d_down <- sampling_design() |>
    draw(frac = 0.1, round = "down")
  expect_equal(d_down$stages[[1]]$draw_spec$round, "down")

  d_nearest <- sampling_design() |>
    draw(frac = 0.1, round = "nearest")
  expect_equal(d_nearest$stages[[1]]$draw_spec$round, "nearest")
})

test_that("draw() defaults round to 'up'", {
  d <- sampling_design() |>
    draw(frac = 0.1)
  expect_equal(d$stages[[1]]$draw_spec$round, "up")
})

test_that("draw() rejects named vector n without stratification", {
  expect_error(
    sampling_design() |> draw(n = c(A = 5, B = 6)),
    "scalar"
  )
})

test_that("draw() rejects named vector frac without stratification", {
  expect_error(
    sampling_design() |> draw(frac = c(A = 0.1, B = 0.2)),
    "scalar"
  )
})

test_that("draw() accepts named vector n with stratification", {
  d <- sampling_design() |>
    stratify_by(group) |>
    draw(n = c(A = 5, B = 6))
  expect_equal(d$stages[[1]]$draw_spec$n, c(A = 5, B = 6))
})

test_that("draw() limits named frac to one stratification variable", {
  d <- sampling_design() |>
    stratify_by(group) |>
    draw(frac = c(A = 0.1, B = 0.2))
  expect_equal(d$stages[[1]]$draw_spec$frac, c(A = 0.1, B = 0.2))

  expect_error(
    sampling_design() |>
      stratify_by(group, domain) |>
      draw(frac = c(A = 0.1, B = 0.2)),
    "single stratification"
  )
})

test_that("draw() refuses a named n or frac that repeats or omits a name", {
  strat <- sampling_design() |> stratify_by(group)

  # Equal and conflicting repeats alike: indexing by name keeps the first.
  expect_error(
    draw(strat, n = c(A = 1, A = 4, B = 2)),
    class = "samplyr_error_alloc_duplicate_keys"
  )
  expect_error(
    draw(strat, n = c(A = 2, A = 2, B = 2)),
    class = "samplyr_error_alloc_duplicate_keys"
  )
  expect_error(
    draw(strat, frac = c(A = 0.1, B = 0.2, B = 0.3)),
    class = "samplyr_error_alloc_duplicate_keys"
  )
  expect_error(
    draw(strat, n = stats::setNames(c(2, 3), c("A", ""))),
    class = "samplyr_error_alloc_invalid_input_type"
  )
  expect_error(
    draw(strat, frac = stats::setNames(c(0.1, 0.2), c("A", NA))),
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("draw() validates round parameter", {
  expect_error(
    sampling_design() |> draw(frac = 0.1, round = "invalid"),
    class = "samplyr_error_draw_argument"
  )

  expect_error(
    sampling_design() |> draw(frac = 0.1, round = 123),
    "character"
  )
})

test_that("draw records the probabilities tier for built-in methods", {
  tier_of <- function(method) {
    design <- if (method %in% c("lpm2", "scps")) {
      sampling_design() |>
        draw(n = 5, method = method, spread = c(x, y))
    } else if (startsWith(method, "pps_")) {
      sampling_design() |> draw(n = 5, method = method, mos = size)
    } else {
      sampling_design() |> draw(n = 5, method = method)
    }
    design$stages[[1]]$draw_spec$method_probabilities
  }

  methods <- c(
    "srswor",
    "srswr",
    "systematic",
    "bernoulli",
    "pps_brewer",
    "pps_systematic",
    "pps_cps",
    "pps_sampford",
    "pps_poisson",
    "pps_sps",
    "pps_pareto",
    "pps_multinomial",
    "pps_chromy",
    "pps_systematic_mr",
    "cube",
    "lpm2",
    "scps",
    "balanced"
  )
  expected <- setNames(rep("exact", length(methods)), methods)
  expected[c("pps_sps", "pps_pareto")] <- "approximate"

  expect_identical(vapply(methods, tier_of, character(1)), expected)
})
