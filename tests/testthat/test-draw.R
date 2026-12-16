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
    "n.*frac",
    class = "samplyr_error_alloc_size_absent"
  )

  expect_error(
    sampling_design() |> draw(method = "srswor"),
    "n.*frac",
    class = "samplyr_error_alloc_size_absent"
  )
})

test_that("draw() rejects both n and frac", {
  expect_error(
    sampling_design() |> draw(n = 100, frac = 0.1),
    "not both",
    class = "samplyr_error_alloc_size_conflict"
  )
})

test_that("draw() rejects frac when allocation method is specified", {
  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(frac = 0.1),
    "cannot be combined",
    class = "samplyr_error_alloc_frac_with_alloc"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "equal") |>
      draw(frac = c(A = 0.1, B = 0.2)),
    "cannot be combined",
    class = "samplyr_error_alloc_frac_with_alloc"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(0.1, 0.2))),
    "cannot be combined",
    class = "samplyr_error_alloc_frac_with_alloc"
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
    "Unknown sampling method",
    class = "samplyr_error_unknown_method"
  )
})

test_that("draw() with bernoulli requires n or frac", {
  expect_error(
    sampling_design() |> draw(method = "bernoulli"),
    "requires.*n.*or.*frac",
    class = "samplyr_error_alloc_size_absent"
  )

  expect_error(
    sampling_design() |> draw(n = 100, frac = 0.1, method = "bernoulli"),
    "not both",
    class = "samplyr_error_alloc_size_conflict"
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
      "mos",
      class = "samplyr_error_draw_method_argument"
    )
  }
})

test_that("draw() with pps_poisson requires n or frac", {
  expect_error(
    sampling_design() |> draw(method = "pps_poisson", mos = size),
    "requires.*n.*or.*frac",
    class = "samplyr_error_alloc_size_absent"
  )

  expect_error(
    sampling_design() |>
      draw(n = 100, frac = 0.1, method = "pps_poisson", mos = size),
    "not both",
    class = "samplyr_error_alloc_size_conflict"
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
    "n.*not.*frac",
    class = "samplyr_error_alloc_size_conflict"
  )

  expect_no_error(
    sampling_design() |> draw(n = 50, method = "pps_cps", mos = size)
  )
})

test_that("draw() validates n is positive", {
  expect_error(
    sampling_design() |> draw(n = 0),
    "positive",
    class = "samplyr_error_alloc_n_bounds"
  )

  expect_error(
    sampling_design() |> draw(n = -10),
    "positive",
    class = "samplyr_error_alloc_n_bounds"
  )
})

test_that("draw() validates n is integer", {
  expect_error(
    sampling_design() |> draw(n = 10.5),
    "whole number",
    class = "samplyr_error_alloc_n_integer"
  )
})

test_that("draw() rejects non-finite n values", {
  expect_error(
    sampling_design() |> draw(n = NA_real_),
    "NA, NaN",
    class = "samplyr_error_alloc_n_non_finite"
  )

  err <- expect_error(
    sampling_design() |> draw(n = Inf),
    class = "samplyr_error_alloc_n_non_finite"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    'draw(frac = 1, method = "srswor")',
    fixed = TRUE
  )
})

test_that("the census call suggested by the Inf error selects every unit", {
  frame <- data.frame(id = 1:5, size = 1:5)
  s <- execute(sampling_design() |> draw(frac = 1, method = "srswor"), frame)
  expect_identical(sort(s$id), frame$id)
  expect_identical(s$.weight, rep(1, 5))
  # With pps_poisson and frac = 1, the probabilities 5 * size / 15 are capped
  # at 1, and the expected sample size is 4, not 5.
  chance <- exante_expectation(
    sampling_design() |> draw(frac = 1, method = "pps_poisson", mos = size),
    frame,
    key = id
  )
  expect_equal(chance$expectation, c(1 / 3, 2 / 3, 1, 1, 1))
})

test_that("draw() validates frac is positive", {
  expect_error(
    sampling_design() |> draw(frac = 0),
    "positive",
    class = "samplyr_error_alloc_frac_bounds"
  )

  expect_error(
    sampling_design() |> draw(frac = -0.1),
    "positive",
    class = "samplyr_error_alloc_frac_bounds"
  )
})

test_that("draw() validates frac <= 1 for WOR methods", {
  expect_error(
    sampling_design() |> draw(frac = 1.5, method = "srswor"),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
  )
})

test_that("draw() rejects non-finite frac values", {
  expect_error(
    sampling_design() |> draw(frac = NA_real_),
    "must contain finite numbers",
    class = "samplyr_error_alloc_frac_non_finite"
  )

  expect_error(
    sampling_design() |> draw(frac = Inf),
    "must contain finite numbers",
    class = "samplyr_error_alloc_frac_non_finite"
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
    "stratify",
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("draw() validates data frame has required columns", {
  # Missing stratification variable
  sizes_df <- data.frame(wrong_col = c("A", "B"), n = c(100, 200))

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = sizes_df),
    "must contain every stratification variable",
    class = "samplyr_error_alloc_missing_columns"
  )

  # Missing n column
  sizes_df <- data.frame(region = c("A", "B"), wrong_col = c(100, 200))

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = sizes_df),
    "n",
    class = "samplyr_error_alloc_missing_value_column"
  )
})

test_that("draw() validates custom n data frame values", {
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("A", "B"), n = c(1, NA_real_))),
    "must be numbers, and not NA, NaN",
    class = "samplyr_error_alloc_n_non_finite"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("A", "B"), n = c(1.5, 2))),
    "must be whole numbers",
    class = "samplyr_error_alloc_n_integer"
  )
})

test_that("draw() validates custom frac data frame values", {
  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(NA_real_, 0.3))),
    "finite numbers",
    class = "samplyr_error_alloc_frac_non_finite"
  )

  expect_error(
    sampling_design() |>
      stratify_by(region) |>
      draw(frac = data.frame(region = c("A", "B"), frac = c(1.2, 0.3))),
    "must be at most 1",
    class = "samplyr_error_alloc_frac_wor_bounds"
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
    "single value",
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("draw() rejects named vector frac without stratification", {
  expect_error(
    sampling_design() |> draw(frac = c(A = 0.1, B = 0.2)),
    "single value",
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("draw() accepts named vector n with stratification", {
  d <- sampling_design() |>
    stratify_by(group) |>
    draw(n = c(A = 5, B = 6))
  expect_equal(d$stages[[1]]$draw_spec$n, c(A = 5, B = 6))
})

test_that("draw() limits a named n or frac to one stratification variable", {
  d <- sampling_design() |>
    stratify_by(group) |>
    draw(frac = c(A = 0.1, B = 0.2))
  expect_equal(d$stages[[1]]$draw_spec$frac, c(A = 0.1, B = 0.2))

  expect_error(
    sampling_design() |>
      stratify_by(group, domain) |>
      draw(frac = c(A = 0.1, B = 0.2)),
    "stratified by one variable",
    class = "samplyr_error_alloc_invalid_input_type"
  )
  expect_error(
    sampling_design() |>
      stratify_by(group, domain) |>
      draw(n = c(A = 5, B = 5)),
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("draw() rejects a named n or frac that repeats or omits a name", {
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
    "character",
    class = "samplyr_error_draw_argument"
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

## Whole numbers computed in floating point

test_that("draw() accepts n from floating-point arithmetic that is near-integer", {
  # 100 * (0.1 + 0.2) is 30.000000000000004.
  n_val <- 100 * (0.1 + 0.2)
  expect_false(n_val == round(n_val))

  design <- sampling_design() |>
    draw(n = n_val)

  expect_equal(design$stages[[1]]$draw_spec$n, n_val)
})

test_that("draw() accepts min_n/max_n from floating-point arithmetic", {
  frame <- data.frame(
    id = 1:100,
    region = rep(c("A", "B"), 50)
  )

  min_val <- 2 + 1e-15
  max_val <- 40 - 1e-15

  result <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 60, min_n = min_val, max_n = max_val) |>
    execute(frame, seed = 42)

  expect_equal(nrow(result), 60)
})

test_that("a count computed as a near-integer double is taken as the integer", {
  thirty <- (0.3 / 0.1) * 10
  expect_lt(thirty, 30)
  frame <- data.frame(
    id = 1:100,
    ea = rep(1:50, each = 2),
    st = rep(c("a", "b"), 50),
    size = rep(1:10, 10)
  )
  for (method in c("srswor", "systematic", "srswr")) {
    s <- execute(
      sampling_design() |> draw(n = thirty, method = method),
      frame,
      seed = 1
    )
    expect_identical(nrow(s), 30L, info = method)
  }
  clusters <- execute(
    sampling_design() |> cluster_by(ea) |> draw(n = thirty),
    frame,
    seed = 1
  )
  expect_identical(length(unique(clusters$ea)), 30L)
  allocated <- execute(
    sampling_design() |>
      stratify_by(st, alloc = "proportional") |>
      draw(n = 2 * thirty),
    frame,
    seed = 1
  )
  expect_identical(nrow(allocated), 60L)
  expect_identical(
    execute(sampling_design() |> draw(n = 10), frame, seed = thirty)$id,
    execute(sampling_design() |> draw(n = 10), frame, seed = 30)$id
  )
  expect_identical(
    subrounds((0.3 / 0.1) * 1)$k,
    3L
  )
  master <- execute(
    sampling_design() |> draw(n = 30),
    frame,
    seed = 1,
    panels = (0.3 / 0.1) * 1
  )
  expect_identical(attr(master, "metadata")$panel_assignment$panels, 3L)
  # Two stages are taken as the second stage alone, not truncated to the first.
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5) |>
    add_stage() |>
    draw(n = 1)
  expect_error(
    execute(two, frame, stages = (0.2 / 0.1) * 1 - 1e-15, seed = 1),
    class = "samplyr_error_stage_selector"
  )
})

test_that("draw() rejects a size beyond the largest integer", {
  expect_error(
    draw(sampling_design(), n = 3e9),
    class = "samplyr_error_alloc_n_bounds"
  )
  expect_error(
    draw(sampling_design(), n = 3e9, method = "srswr"),
    class = "samplyr_error_alloc_n_bounds"
  )
  expect_error(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = data.frame(st = c("a", "b"), n = c(2, 3e9))),
    class = "samplyr_error_alloc_n_bounds"
  )
  proportional <- sampling_design() |> stratify_by(st, alloc = "proportional")
  expect_error(
    draw(proportional, n = 4, min_n = 3e9),
    class = "samplyr_error_draw_argument"
  )
  expect_error(
    draw(proportional, n = 4, max_n = 3e9),
    class = "samplyr_error_draw_argument"
  )
  expect_no_error(draw(sampling_design(), n = .Machine$integer.max))
})

## Take-all strata (n = Inf)

whole_frame <- function(n_large = 10) {
  data.frame(
    id = seq_len(60 + 30 + n_large),
    size = rep(c("S", "M", "L"), c(60, 30, n_large)),
    x = seq_len(60 + 30 + n_large)
  )
}

test_that("Inf in a size table selects every unit of its stratum", {
  named <- sampling_design() |>
    stratify_by(size) |>
    draw(n = c(S = 6, M = 6, L = Inf))
  table_n <- sampling_design() |>
    stratify_by(size) |>
    draw(
      n = data.frame(size = c("S", "M", "L"), n = c(6, 6, Inf)),
      method = "systematic"
    )
  for (n_large in c(10, 15)) {
    frame <- whole_frame(n_large)
    for (design in list(named, table_n)) {
      s <- execute(design, frame, seed = 4)
      expect_identical(
        as.vector(table(factor(s$size, c("S", "M", "L")))),
        c(6L, 6L, as.integer(n_large))
      )
      expect_setequal(s$id[s$size == "L"], frame$id[frame$size == "L"])
      expect_identical(unique(s$.weight[s$size == "L"]), 1)
      expect_identical(unique(s$.weight[s$size == "S"]), 10)
      expect_identical(unique(s$.weight[s$size == "M"]), 5)
    }
  }
})

test_that("Inf selects the same units as the stratum count", {
  frame <- whole_frame(15)
  whole <- sampling_design() |>
    stratify_by(size) |>
    draw(n = c(S = 6, M = 6, L = Inf))
  counted <- sampling_design() |>
    stratify_by(size) |>
    draw(n = c(S = 6, M = 6, L = 15))
  for (seed in 1:5) {
    a <- execute(whole, frame, seed = seed)
    b <- execute(counted, frame, seed = seed)
    expect_identical(sort(a$id), sort(b$id))
  }
})

test_that("previews resolve Inf to the stratum count of the frame", {
  frame <- whole_frame(15)
  design <- sampling_design() |>
    stratify_by(size) |>
    draw(n = c(S = 6, M = 6, L = Inf), on_capped = "error")
  chance <- exante_expectation(design, frame, key = id)
  expect_identical(
    unname(c(tapply(chance$expectation, frame$size, unique))[c("S", "M", "L")]),
    c(0.1, 0.2, 1)
  )
  summary_tbl <- frame_summary(design, frame)
  expect_identical(summary_tbl$n_target, 27)
  expect_identical(summary_tbl$n_capped, 0L)
  expect_true(validate_frame(design, frame))
})

test_that("Inf selects every unit of the stratum under every method that accepts it", {
  frame <- whole_frame(15)
  frame$y <- rev(frame$x)
  toy <- function(pik, n = NULL, prn = NULL, ...) {
    order(pik, decreasing = TRUE)[seq_len(n)]
  }
  on.exit(sondage::unregister_method("inf_toy"), add = TRUE)
  sondage::register_method(
    "inf_toy",
    "wor",
    sample_fn = toy,
    probabilities = "exact"
  )
  n <- c(S = 6, M = 6, L = Inf)
  taken <- character(0)
  refused <- character(0)
  for (method in c(names(builtin_traits), "pps_inf_toy")) {
    equal <- method %in% c("srswor", "srswr", "systematic", "bernoulli")
    spread <- method %in% c("lpm2", "scps")
    strata <- sampling_design() |> stratify_by(size)
    design <- tryCatch(
      if (equal) {
        strata |> draw(n = n, method = method)
      } else if (spread) {
        strata |> draw(n = n, method = method, mos = x, spread = c(x, y))
      } else {
        strata |> draw(n = n, method = method, mos = x)
      },
      samplyr_error_alloc_n_non_finite = function(e) NULL
    )
    if (is.null(design)) {
      refused <- c(refused, method)
      next
    }
    s <- suppressWarnings(execute(design, frame, seed = 2))
    large <- s$size == "L"
    expect_identical(
      sort(s$id[large]),
      frame$id[frame$size == "L"],
      info = method
    )
    expect_identical(unique(s$.weight[large]), 1, info = method)
    taken <- c(taken, method)
  }
  expect_setequal(
    refused,
    c("srswr", "pps_multinomial", "pps_chromy", "pps_systematic_mr", "cube_wr")
  )
  expect_setequal(
    taken,
    setdiff(c(names(builtin_traits), "pps_inf_toy"), refused)
  )
})

test_that("the size has no effect on selection in a take-all stratum, under every method", {
  toy <- function(pik, n = NULL, prn = NULL, ...) {
    order(pik, decreasing = TRUE)[seq_len(n)]
  }
  on.exit(sondage::unregister_method("zero_toy"), add = TRUE)
  sondage::register_method(
    "zero_toy",
    "wor",
    sample_fn = toy,
    probabilities = "exact"
  )
  sized <- c(
    "pps_brewer",
    "pps_systematic",
    "pps_sampford",
    "pps_poisson",
    "pps_sps",
    "pps_pareto",
    "cube",
    "lpm2",
    "scps",
    "pps_zero_toy"
  )
  base <- data.frame(
    id = 1:12,
    h = rep(c("a", "b"), c(8, 4)),
    x = c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8),
    y = c(2, 7, 1, 8, 2, 8, 1, 8, 2, 8, 4, 5)
  )
  sizes_b <- list(
    some = c(0, 3, 0, 5),
    all = c(0, 0, 0, 0),
    missing = c(NA, 3, 0, 5)
  )
  checked <- character(0)
  for (method in sized) {
    for (case in names(sizes_b)) {
      frame <- base
      frame$size <- c(1:8, sizes_b[[case]])
      design <- sampling_design() |> stratify_by(h)
      design <- if (method %in% c("lpm2", "scps")) {
        design |>
          draw(
            n = c(a = 3, b = Inf),
            method = method,
            mos = size,
            spread = c(x, y)
          )
      } else {
        design |> draw(n = c(a = 3, b = Inf), method = method, mos = size)
      }
      info <- paste(method, case)
      # The zero sizes are in the take-all stratum, so no warning is raised.
      expect_no_warning(expect_true(validate_frame(design, frame)))
      chance <- exante_expectation(
        design,
        frame,
        key = id,
        allow_approximate = TRUE
      )$expectation
      expect_identical(chance[9:12], rep(1, 4), info = info)
      s <- expect_no_warning(execute(design, frame, seed = 1))
      expect_identical(sort(s$id[s$h == "b"]), 9:12, info = info)
      expect_identical(unique(s$.weight[s$h == "b"]), 1, info = info)
      checked <- c(checked, info)
    }
  }
  expect_length(checked, length(sized) * 3L)

  # A zero size in the stratum drawn by size still raises the warning, and the
  # inclusion probabilities there do not depend on the take-all sizes.
  frame <- base
  frame$size <- c(0, 2:8, 1:4)
  design <- sampling_design() |>
    stratify_by(h) |>
    draw(n = c(a = 3, b = Inf), method = "pps_brewer", mos = size)
  expect_warning(
    execute(design, frame, seed = 1),
    "is zero for 1 unit in strata drawn by size",
    class = "samplyr_warning_mos_zero"
  )
  census_zero <- frame
  census_zero$size[9:12] <- c(0, NA, 0, 0)
  expect_identical(
    suppressWarnings(exante_expectation(design, frame, key = id)),
    suppressWarnings(exante_expectation(design, census_zero, key = id))
  )
  # A missing size outside the take-all stratum is still an error.
  frame$size[2] <- NA
  expect_error(
    execute(design, frame, seed = 1),
    class = "samplyr_error_frame_invalid"
  )
})

test_that("a lower-stage cluster of size zero is counted within its parent", {
  areas <- data.frame(ea = 1:2)
  # Household ids repeat across areas, and each household has two rows.
  listing <- data.frame(
    ea = rep(1:2, each = 8L),
    hh = rep(rep(1:4, each = 2L), 2L),
    size = 1
  )
  design <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, method = "pps_brewer", mos = size)
  zeros <- function(expr) {
    found <- integer(0)
    withCallingHandlers(
      suppressMessages(expr),
      samplyr_warning_mos_zero = function(w) {
        found <<- c(
          found,
          as.integer(sub(
            "(?s).*is zero for ([0-9]+) unit.*",
            "\\1",
            conditionMessage(w),
            perl = TRUE
          ))
        )
        invokeRestart("muffleWarning")
      }
    )
    sum(found)
  }
  # Household 1 of area 2 has size 0; household 1 of area 1 is positive.
  one <- listing
  one$size[one$ea == 2L & one$hh == 1L] <- 0
  # Household 1 has size 0 in both areas.
  two <- one
  two$size[two$ea == 1L & two$hh == 1L] <- 0
  cases <- list(
    one = one,
    one_reversed = one[rev(seq_len(nrow(one))), ],
    two = two,
    two_reversed = two[rev(seq_len(nrow(two))), ]
  )
  expected <- c(one = 1L, one_reversed = 1L, two = 2L, two_reversed = 2L)
  for (case in names(cases)) {
    frames <- list(areas, cases[[case]])
    expect_identical(
      zeros(execute(design, frames, seed = 12)),
      expected[[case]],
      info = case
    )
    expect_identical(
      zeros(exante_digest(design, frames)),
      expected[[case]],
      info = case
    )
  }
})

test_that("sizes may differ within a cluster of a take-all stratum", {
  units <- data.frame(
    id = 1:10,
    h = rep(c("A", "B"), c(4, 6)),
    size = c(1:4, 1:6)
  )
  listing <- units[rep(seq_len(nrow(units)), each = 2L), ]
  design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(id) |>
    draw(n = c(A = Inf, B = 3), method = "pps_brewer", mos = size)
  reference <- execute(design, listing, seed = 12)
  # One row of a cluster in the take-all stratum has a missing size, as in a
  # joined listing.
  mixed <- listing
  mixed$size[1L] <- NA
  expect_true(validate_frame(design, mixed))
  expect_no_error(exante_digest(design, mixed))
  s <- execute(design, mixed, seed = 12)
  expect_identical(s$id, reference$id)
  expect_identical(s$.weight, reference$.weight)
  expect_setequal(s$id[s$h == "A"], 1:4)
  # The same inconsistency in the stratum drawn by size is an error.
  drawn <- listing
  drawn$size[9L] <- 99
  expect_error(
    execute(design, drawn, seed = 12),
    class = "samplyr_error_frame_cluster_invariant"
  )
  expect_error(
    validate_frame(design, drawn),
    class = "samplyr_error_frame_cluster_invariant"
  )
  expect_error(
    exante_digest(design, drawn),
    class = "samplyr_error_frame_cluster_invariant"
  )
  # A size in the take-all stratum must still be finite and not negative.
  negative <- listing
  negative$size[1:2] <- -1
  expect_error(
    execute(design, negative, seed = 12),
    class = "samplyr_error_frame_invalid"
  )

  # A take-all stratum within the clusters of a stage above.
  areas <- data.frame(ea = 1:2)
  households <- data.frame(
    ea = rep(1:2, each = 20L),
    hh = rep(rep(1:10, each = 2L), 2L),
    h = rep(rep(c("A", "B"), c(8, 12)), 2L),
    size = rep(rep(1:10, each = 2L), 2L)
  )
  households$size[c(1L, 22L)] <- NA
  two <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(hh) |>
    draw(n = c(A = Inf, B = 3), method = "pps_brewer", mos = size)
  expect_true(validate_frame(two, list(areas, households)))
  s2 <- execute(two, list(areas, households), seed = 3)
  expect_identical(nrow(unique(s2[s2$h == "A", c("ea", "hh")])), 8L)
})

test_that("a missing size in a take-all stratum does not affect a certainty threshold", {
  # Stratum B has one unit above the threshold: 10 of 15 is above 0.6.
  frame <- data.frame(
    id = 1:10,
    h = rep(c("A", "B"), c(4, 6)),
    size = c(NA, 0, 0, 0, 10, rep(1, 5))
  )
  checked <- character(0)
  for (method in c("pps_brewer", "pps_poisson")) {
    design <- sampling_design() |>
      stratify_by(h) |>
      draw(
        n = c(A = Inf, B = 3),
        method = method,
        mos = size,
        certainty_prop = 0.6
      )
    expect_true(validate_frame(design, frame))
    chance <- exante_expectation(design, frame, key = id)$expectation
    expect_identical(chance[1:5], rep(1, 5), info = method)
    s <- suppressMessages(execute(design, frame, seed = 12))
    expect_setequal(s$id[s$h == "A"], 1:4)
    expect_identical(unique(s$.weight[s$h == "A"]), 1, info = method)
    expect_true(5L %in% s$id, info = method)
    expect_true(s$.certainty_1[s$id == 5L], info = method)
    checked <- c(checked, method)
  }
  expect_identical(checked, c("pps_brewer", "pps_poisson"))
})

test_that("a take-all stratum of zero sizes is selected in full in tables, plans, later stages and replay", {
  frame <- data.frame(
    id = 1:14,
    h = rep(c("a", "b"), c(8, 6)),
    size = c(1:8, 0, 3, NA, 5, 0, 2),
    y = c(4, 9, 2, 7, 5, 1, 8, 3, 6, 2, 9, 4, 7, 1)
  )
  design <- sampling_design() |>
    stratify_by(h) |>
    draw(
      n = data.frame(h = c("a", "b"), n = c(3, Inf)),
      method = "pps_brewer",
      mos = size
    )
  s <- execute(design, frame, seed = 3)
  census <- s$h == "b"
  expect_identical(sort(s$id[census]), 9:14)
  # The joint inclusion probability of a take-all unit and any other unit
  # equals the inclusion probability of the other unit.
  joint <- joint_expectation(s, frame)$stage_1
  pik <- 1 / s$.weight
  for (i in which(census)) {
    expect_equal(unname(joint[i, ]), pik)
  }
  path <- withr::local_tempfile(fileext = ".json")
  write_design(s, path, frame = frame)
  replayed <- replay_design(read_design(path), frame)
  expect_identical(replayed$id, s$id)
  expect_identical(replayed$.weight, s$.weight)

  # A svyplan take_all stratum whose register has sizes of zero.
  plan <- svyplan::n_alloc(
    data.frame(
      stratum = c("S", "M", "L"),
      N = c(600, 300, 40),
      mean = c(5, 10, 50),
      sd = c(1, 2, 10),
      take_all = c(FALSE, FALSE, TRUE)
    ),
    cv = 0.02
  )
  register <- data.frame(
    id = 1:960,
    stratum = rep(c("S", "M", "L"), c(600, 300, 60)),
    size = c(rep(1:30, 30), rep(c(0, 4), 30))
  )
  planned <- execute(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = plan, method = "pps_brewer", mos = size),
    register,
    seed = 1
  )
  expect_identical(sum(planned$stratum == "L"), 60L)
  expect_identical(unique(planned$.weight[planned$stratum == "L"]), 1)

  # At a later stage, every unit of the stratum is selected in every parent,
  # and the overall weight includes the stage 1 weight.
  households <- data.frame(
    ea = rep(1:4, each = 7),
    hid = 1:28,
    h = rep(c(rep("a", 4), rep("b", 3)), 4),
    size = rep(c(1, 2, 3, 4, 0, 5, NA), 4)
  )
  two <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 2) |>
      add_stage() |>
      stratify_by(h) |>
      draw(n = c(a = 2, b = Inf), method = "pps_brewer", mos = size),
    households,
    seed = 2
  )
  b <- two$h == "b"
  expect_identical(sum(b), 6L)
  expect_identical(unique(two$.weight_2[b]), 1)
  expect_identical(unique(two$.weight[b]), 2)
})

test_that("Inf selects every unit of the stratum under pps_poisson, in every preview", {
  frame <- data.frame(
    id = 1:25,
    h = rep(c("small", "large"), c(5, 20)),
    size = c(10, 10, 10, 10, 12, rep(1:4, 5))
  )
  for (n in list(
    c(small = Inf, large = 4),
    data.frame(h = c("small", "large"), n = c(Inf, 4))
  )) {
    design <- sampling_design() |>
      stratify_by(h) |>
      draw(n = n, method = "pps_poisson", mos = size, on_empty = "silent")
    small <- frame$h == "small"
    chance <- exante_expectation(design, frame, key = id)
    expect_identical(chance$expectation[small], rep(1, 5))
    # The probabilities of the other stratum remain 4 * size / 50.
    expect_equal(chance$expectation[!small], 4 * frame$size[!small] / 50)
    expect_identical(frame_summary(design, frame)$n_expected, 9)
    for (seed in 1:30) {
      s <- execute(design, frame, seed = seed)
      expect_setequal(s$id[s$h == "small"], frame$id[small])
      expect_identical(unique(s$.weight[s$h == "small"]), 1)
    }
  }
})

test_that("Inf at a later stage selects every unit of the stratum in each parent", {
  frame <- data.frame(
    ea = rep(1:6, each = 20),
    hh = 1:120,
    type = rep(c("a", "b"), 60)
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    stratify_by(type) |>
    draw(n = c(a = 2, b = Inf))
  s <- execute(design, frame, seed = 1)
  expect_identical(as.vector(table(s$ea, s$type)[, "b"]), rep(10L, 3))
  expect_identical(as.vector(table(s$ea, s$type)[, "a"]), rep(2L, 3))
})

test_that("Inf is rejected where it cannot select every unit of a stratum", {
  strata <- function() sampling_design() |> stratify_by(size)
  expect_error(
    strata() |> draw(n = Inf),
    class = "samplyr_error_alloc_n_non_finite"
  )
  expect_error(
    strata() |> draw(n = c(S = 6, M = 6, L = Inf), method = "srswr"),
    class = "samplyr_error_alloc_n_non_finite"
  )
  for (method in c("pps_multinomial", "pps_chromy")) {
    expect_error(
      strata() |>
        draw(n = c(S = 6, M = 6, L = Inf), method = method, mos = x),
      class = "samplyr_error_alloc_n_non_finite"
    )
  }
  expect_error(
    sampling_design() |>
      stratify_by(size, alloc = "proportional") |>
      draw(n = data.frame(size = "L", n = Inf)),
    class = "samplyr_error_alloc_n_non_finite"
  )
  expect_error(
    strata() |> draw(n = c(S = 6, M = NA, L = Inf)),
    class = "samplyr_error_alloc_n_non_finite"
  )
})

test_that("every stratum can be a take-all stratum", {
  frame <- whole_frame(10)
  for (n in list(
    c(S = Inf, M = Inf, L = Inf),
    data.frame(size = c("S", "M", "L"), n = Inf)
  )) {
    s <- execute(
      sampling_design() |> stratify_by(size) |> draw(n = n),
      frame,
      seed = 1
    )
    expect_setequal(s$id, frame$id)
  }
})
