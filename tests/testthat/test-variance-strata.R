## Variance strata declared on stratify_by()

## The argument

test_that("variance_strata stores the columns it names", {
  stored <- function(design) design$stages[[1]]$strata$variance_strata
  expect_identical(
    stored(sampling_design() |> stratify_by(region, variance_strata = pair)),
    "pair"
  )
  expect_identical(
    stored(sampling_design() |> stratify_by(region, variance_strata = c(a, b))),
    c("a", "b")
  )
  v <- "pair"
  expect_identical(
    stored(
      sampling_design() |> stratify_by(region, variance_strata = .data[[v]])
    ),
    "pair"
  )
  expect_null(stored(sampling_design() |> stratify_by(region)))
})

test_that("variance_strata is rejected where strata cannot be collapsed", {
  expect_error(
    sampling_design() |> stratify_by(region, variance_strata = "pair"),
    class = "samplyr_error_variance_strata_argument"
  )
  expect_error(
    sampling_design() |> stratify_by(region, variance_strata = region),
    class = "samplyr_error_variance_strata_argument"
  )
  expect_error(
    sampling_design() |>
      stratify_by(region, district, variance_strata = c(district, region, x)),
    class = "samplyr_error_variance_strata_argument"
  )
  # One of several stratification variables pools the strata of its values.
  design <- sampling_design() |>
    stratify_by(region, district, variance_strata = region)
  expect_identical(design$stages[[1]]$strata$variance_strata, "region")
  # A later stage groups its strata within each parent.
  later <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(zone, variance_strata = pair)
  expect_identical(later$stages[[2]]$strata$variance_strata, "pair")
})

test_that("a misspelled or misplaced variance_strata is named", {
  err <- expect_error(
    sampling_design() |> stratify_by(region, variance_strat = pair),
    class = "samplyr_error_unknown_argument"
  )
  expect_match(conditionMessage(err), "variance_strata", fixed = TRUE)
  err <- expect_error(
    sampling_design() |> draw(n = 2, variance_strata = pair),
    class = "samplyr_error_unknown_argument"
  )
  expect_match(conditionMessage(err), "stratify_by", fixed = TRUE)
  # `variance` is a prefix of `variance_strata` and still reaches its own
  # checks.
  expect_error(
    sampling_design() |> stratify_by(region, variances = x),
    "Did you mean `variance`",
    class = "samplyr_error_unknown_argument"
  )
  expect_no_error(
    sampling_design() |>
      stratify_by(
        region,
        alloc = "neyman",
        variance = data.frame(region = c("a", "b"), var = 1:2)
      )
  )
})

test_that("declared variance strata are rejected with a certainty plan with zones", {
  zoned <- certainty_pair_fixture()
  expect_error(
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum, variance_strata = pair) |>
      cluster_by(psu_id) |>
      draw(n = zoned, method = "pps_brewer", mos = N),
    class = "samplyr_error_variance_strata_unsupported"
  )
  # Without zones in the plan, the design sets the variance strata.
  expect_no_error(
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum, variance_strata = pair) |>
      cluster_by(psu_id) |>
      draw(n = certainty_plan_fixture(), method = "pps_brewer", mos = N)
  )
})

## The design file

vs_file_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}

# A design written to JSON with its stage-1 strata replaced.
vs_file_with <- function(strata, stage = 1L) {
  doc <- jsonlite::fromJSON(
    design_json(vs_file_design()),
    simplifyVector = FALSE
  )
  doc$design$stages[[stage]]$strata <- strata
  as.character(jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null"))
}

test_that("variance strata round-trip through a design file", {
  design <- vs_file_design()
  json <- design_json(design)
  doc <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(doc$format_version, 6L)
  expect_identical(doc$design$stages[[1]]$strata$variance_strata, list("pair"))
  restored <- read_design(json)
  expect_identical(restored$stages[[1]]$strata$variance_strata, "pair")
  # `variance` is a prefix of the field and must not read it.
  expect_null(restored$stages[[1]]$strata[["variance"]])
  # A stage without the field writes none.
  expect_null(doc$design$stages[[2]]$strata)
  plain <- jsonlite::fromJSON(
    design_json(sampling_design() |> stratify_by(region) |> draw(n = 1)),
    simplifyVector = FALSE
  )
  expect_false("variance_strata" %in% names(plain$design$stages[[1]]$strata))
})

test_that("a design file lists the variance-strata columns that the frame requires", {
  required <- function(design) {
    doc <- jsonlite::fromJSON(design_json(design), simplifyVector = FALSE)
    vapply(
      doc$frame$required_variables,
      function(r) paste(r$role, r$name, r$stage),
      ""
    )
  }
  expect_setequal(
    required(vs_file_design()),
    c("strata region 1", "variance_strata pair 1", "clusters ea 1")
  )
  # A strata column used for the variance is listed in both roles.
  expect_setequal(
    required(
      sampling_design() |>
        stratify_by(region, district, variance_strata = region) |>
        draw(n = 1)
    ),
    c("strata region 1", "strata district 1", "variance_strata region 1")
  )
})

test_that("the reader rejects the variance strata that the builder rejects", {
  # Not an array of strings.
  expect_error(
    read_design(vs_file_with(list(vars = list("region"), variance_strata = 1))),
    class = "samplyr_error_design_file_malformed"
  )
  # An empty array spells null in the format.
  restored <- read_design(vs_file_with(list(
    vars = list("region"),
    variance_strata = list()
  )))
  expect_null(restored$stages[[1]]$strata$variance_strata)
  # Every stratification variable.
  expect_error(
    read_design(vs_file_with(list(
      vars = list("region"),
      variance_strata = list("region")
    ))),
    class = "samplyr_error_variance_strata_argument"
  )
  expect_error(
    read_design(vs_file_with(list(
      vars = list("region", "district"),
      variance_strata = list("district", "region")
    ))),
    class = "samplyr_error_variance_strata_argument"
  )
  restored <- read_design(vs_file_with(list(
    vars = list("region", "district"),
    variance_strata = list("region")
  )))
  expect_identical(restored$stages[[1]]$strata$variance_strata, "region")
  # A later stage is read as the builder writes it.
  later <- read_design(vs_file_with(
    list(vars = list("zone"), variance_strata = list("pair")),
    stage = 2L
  ))
  expect_identical(later$stages[[2]]$strata$variance_strata, "pair")
})

test_that("a design file of format 5 is rejected", {
  json <- design_json(vs_file_design())
  expect_error(
    read_design(sub(
      '"format_version":6',
      '"format_version":5',
      json,
      fixed = TRUE
    )),
    class = "samplyr_error_design_file_unsupported"
  )
})

## Validation on a frame

# Four strata of ten units, paired as (a, b) and (c, d) in `pair`.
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

# Every entry point that reads a frame, with its messages muffled.
vs_entry_points <- function(design, frame) {
  list(
    execute = function() execute(design, frame, seed = 1),
    validate_frame = function() validate_frame(design, frame),
    variance_estimators = function() variance_estimators(design, frame),
    read_design = function() {
      execute(read_design(design_json(design)), frame, seed = 1)
    }
  )
}

test_that("a frame that breaks the variance strata is rejected at every entry point", {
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
  expect_length(unique(reached), 16L)
  # A missing value and a split in one stratum report the missing value.
  both <- transform(frame, pair = replace(pair, 3:4, c(NA, 9)))
  expect_error(
    execute(vs_design(), both, seed = 1),
    class = "samplyr_error_variance_strata_mapping"
  )
})

test_that("a stratum selected in full requires no variance stratum", {
  skip_if_not_installed("survey")
  # Strata a, b and c draw one unit each into pair 1, and d is selected in full.
  design <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = c(a = 1, b = 1, c = 1, d = 10))
  frame <- transform(
    vs_frame(),
    pair = ifelse(region == "d", NA, 1),
    y = (1:40)^1.3
  )
  # Values that vary inside the census stratum are not read either.
  varied <- transform(frame, pair = replace(pair, 31:32, c(5, 6)))
  for (f in list(frame, varied)) {
    for (entry in vs_entry_points(design, f)) {
      expect_no_error(entry())
    }
  }
  # Rung 1: the census adds nothing, and the three draws of pair 1 give
  # 3 / 2 times the sum of squared deviations of their weighted values.
  s <- execute(design, frame, seed = 1)
  t <- 10 * s$y[s$region != "d"]
  target <- 3 / 2 * sum((t - mean(t))^2)
  expect_equal(
    stats::vcov(survey::svytotal(~y, as_svydesign(s)))[1],
    target
  )
  expect_equal(
    stats::vcov(survey::svytotal(
      ~y,
      as_svrepdesign(s, type = "fay_gen_rep")
    ))[1],
    target
  )
})

test_that("a unit whose inclusion probability reaches one counts as certain in a variance stratum", {
  skip_if_not_installed("survey")
  # Region c draws two units by size, one with probability 1, so one unit is
  # drawn outside certainty in a separate variance stratum.
  frame <- vs_frame()
  frame$size <- ifelse(frame$id == 21, 100, 1)
  design <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = c(a = 1, b = 1, c = 2, d = 2), method = "pps_brewer", mos = size)
  alone <- transform(frame, pair = c(1, 1, 2, 3)[match(region, letters)])
  reached <- character(0)
  for (entry in names(vs_entry_points(design, alone))) {
    expect_error(
      vs_entry_points(design, alone)[[entry]](),
      class = "samplyr_error_variance_strata_singleton",
      label = entry
    )
    reached <- c(reached, entry)
  }
  expect_setequal(names(vs_entry_points(design, alone)), reached)
  # The sample confirms it: the capped unit weighs one.
  s <- suppressMessages(
    execute(design, frame, seed = 1),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_variance_strata_collapsed"
    )
  )
  expect_identical(s$.weight[s$id == 21], 1)
  expect_identical(sum(s$region == "c" & s$id != 21), 1L)
  # Grouped with d, the stratum has three drawn units and exports.
  expect_s3_class(as_svydesign(s), "survey.design")
})

test_that("complete variance strata give no singleton message", {
  frame <- vs_frame()
  expect_no_message(
    s <- execute(vs_design(), frame, seed = 1),
    class = "samplyr_message_singleton_pool"
  )
  expect_identical(nrow(s), 4L)
  # The same draw without the grouping takes one unit per stratum.
  expect_message(
    execute(
      sampling_design() |> stratify_by(region) |> draw(n = 1),
      frame,
      seed = 1
    ),
    class = "samplyr_message_singleton_pool"
  )
})

test_that("a stratum selected in full with variance strata gives no singleton message", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    h = rep(c("a", "b", "c"), c(3, 3, 1)),
    g = c(rep(1L, 6), NA_integer_),
    y = c(1:6, 99)
  )
  design <- sampling_design() |>
    stratify_by(h, variance_strata = g) |>
    draw(n = 1)
  expect_no_message(
    s <- execute(design, frame, seed = 2),
    class = "samplyr_message_singleton_pool"
  )
  expect_identical(s$.weight[s$h == "c"], 1)
  # Oracle: the collapsed pair gives (t_a - t_b)^2, the census nothing.
  t <- (s$.weight * s$y)[s$h != "c"]
  target <- (t[1] - t[2])^2
  for (export in list(
    as_svydesign(s),
    as_svrepdesign(s, type = "fay_gen_rep")
  )) {
    v <- stats::vcov(survey::svytotal(~y, export))[1, 1]
    expect_equal(unname(v), target)
  }
  # A take-all stratum does not complete a group of one stochastic draw.
  hidden <- data.frame(
    h = rep(c("a", "c", "b", "e"), c(3, 2, 3, 3)),
    g = rep(c(1L, 2L), c(5, 6)),
    y = (1:11)^2
  )
  expect_error(
    execute(
      sampling_design() |>
        stratify_by(h, variance_strata = g) |>
        draw(n = c(a = 1, c = 2, b = 1, e = 1)),
      hidden,
      seed = 2
    ),
    class = "samplyr_error_variance_strata_singleton"
  )
})

test_that("collapsing a stratum whose variance could be estimated alone gives a message", {
  expect_message(
    execute(vs_design(c(a = 2, b = 1, c = 1, d = 1)), vs_frame(), seed = 1),
    class = "samplyr_message_variance_strata_collapsed"
  )
  expect_no_message(
    execute(vs_design(), vs_frame(), seed = 1),
    class = "samplyr_message_variance_strata_collapsed"
  )
})

test_that("variance strata require fixed sizes without replacement", {
  for (build in list(
    function(d) draw(d, frac = 0.2, method = "bernoulli"),
    function(d) draw(d, n = 1, method = "srswr"),
    function(d) draw(d, n = 2, method = "pps_multinomial", mos = y)
  )) {
    expect_error(
      build(sampling_design() |> stratify_by(region, variance_strata = pair)),
      class = "samplyr_error_variance_strata_unsupported"
    )
  }
  # The reader stops with an error on such a stage too.
  doc <- jsonlite::fromJSON(
    design_json(
      sampling_design() |> stratify_by(region) |> draw(n = 1, method = "srswr")
    ),
    simplifyVector = FALSE
  )
  doc$design$stages[[1]]$strata$variance_strata <- list("pair")
  expect_error(
    read_design(as.character(jsonlite::toJSON(
      doc,
      auto_unbox = TRUE,
      null = "null"
    ))),
    class = "samplyr_error_variance_strata_unsupported"
  )
})

test_that("the report gives the reason a collapsed stratum is unsupported on one line", {
  design <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = c(a = 1, b = 1, c = 2, d = 2))
  risk <- variance_estimators(design)$sample_risk
  risk <- risk[grepl("variance_strata_unsupported", risk, fixed = TRUE)]
  expect_true(any(grepl(
    "Not supported if design strata of stage 1 are collapsed, because survey's",
    risk,
    fixed = TRUE
  )))
  expect_true(any(grepl("because RWYB uses one method", risk, fixed = TRUE)))
  expect_false(any(grepl("\n", risk, fixed = TRUE)))
})

## Execution and the sample

vs_two_stage <- function(declared = TRUE) {
  design <- sampling_design() |> add_stage()
  design <- if (declared) {
    stratify_by(design, region, variance_strata = pair)
  } else {
    stratify_by(design, region)
  }
  design |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}

vs_psu <- function() {
  data.frame(
    ea = 1:8,
    region = rep(c("a", "b", "c", "d"), each = 2),
    pair = rep(c(1, 1, 2, 2), each = 2)
  )
}

vs_hh <- function() {
  data.frame(ea = rep(1:8, each = 5), hh = 1:40, y = 1:40)
}

# Rung 1, by enumeration: one unit from each of strata a and b, both with
# x = (0, 2), balances to one unit of each x. With y = (0, 2) in a and
# (2, 0) in b the total is 0 or 8 with probability one half, a variance of 16,
# while the contrast of the collapsed pair is 0 on both samples.
test_that("variance strata are rejected with a draw balanced over all strata at once", {
  on.exit(sondage::unregister_method("vs_joint"), add = TRUE)
  sondage::register_method(
    "vs_joint",
    "balanced",
    sample_fn = function(pik, aux = NULL, strata = NULL, ...) which(pik > 0.5),
    supports_strata = TRUE,
    variance_family = "unsupported",
    probabilities = "exact"
  )
  for (build in list(
    function(d) draw(d, n = 1, method = "cube", aux = x),
    function(d) draw(d, n = 1, method = "balanced_vs_joint", aux = x)
  )) {
    err <- expect_error(
      build(sampling_design() |> stratify_by(h, variance_strata = g)),
      class = "samplyr_error_variance_strata_unsupported"
    )
    expect_match(conditionMessage(err), "all strata are drawn at once")
  }
  # The reader stops with an error on such a stage too.
  doc <- jsonlite::fromJSON(
    design_json(
      sampling_design() |>
        stratify_by(h) |>
        draw(n = 1, method = "cube", aux = x)
    ),
    simplifyVector = FALSE
  )
  doc$design$stages[[1]]$strata$variance_strata <- list("g")
  expect_error(
    read_design(as.character(jsonlite::toJSON(
      doc,
      auto_unbox = TRUE,
      null = "null"
    ))),
    class = "samplyr_error_variance_strata_unsupported"
  )
})

test_that("the declaration does not change the sample", {
  for (seed in 1:3) {
    with <- execute(
      vs_two_stage(),
      list(vs_psu(), vs_hh()),
      seed = seed
    )
    without <- suppressMessages(
      execute(
        vs_two_stage(FALSE),
        list(vs_psu(), vs_hh()),
        seed = seed
      ),
      classes = "samplyr_message_singleton_pool"
    )
    expect_identical(with$.sample_id, without$.sample_id)
    expect_identical(with$hh, without$hh)
    expect_identical(with$.weight, without$.weight)
  }
})

test_that("the sample contains the declared columns on every route", {
  routes <- list(
    one_call = function() {
      execute(vs_two_stage(), list(vs_psu(), vs_hh()), seed = 1)
    },
    continued = function() {
      first <- execute(vs_two_stage(), vs_psu(), stages = 1, seed = 1)
      execute(first, vs_hh(), seed = 2)
    },
    replayed = function() {
      s <- execute(vs_two_stage(), list(vs_psu(), vs_hh()), seed = 1)
      replay_design(
        read_design(design_json(s, frame = list(vs_psu(), vs_hh()))),
        list(vs_psu(), vs_hh())
      )
    }
  )
  for (route in names(routes)) {
    s <- routes[[route]]()
    expect_true("pair" %in% names(s), label = route)
    expect_identical(
      s$pair,
      vs_psu()$pair[match(s$ea, vs_psu()$ea)],
      label = route
    )
    expect_true(
      "pair" %in% attr(s, "metadata")$integrity$cols,
      label = route
    )
  }
})

test_that("a sample whose declared columns changed is rejected at export", {
  skip_if_not_installed("survey")
  s <- execute(
    vs_two_stage(),
    list(vs_psu(), vs_hh()),
    seed = 1
  )
  edited <- s
  edited$pair <- 1
  expect_error(as_svydesign(edited), class = "samplyr_error_modified_sample")
  dropped <- s[names(s) != "pair"]
  expect_error(as_svydesign(dropped), class = "samplyr_error_modified_sample")
})

## Exports

# Oracle rung 1: n_g / (n_g - 1) times the squared deviations of the
# weighted unit totals within each variance stratum (Wolter 2007, eq.
# 2.5.8), which is (t_1 - t_2)^2 for a pair.
vs_collapsed_variance <- function(t, group) {
  sum(vapply(
    split(t, group),
    function(v) length(v) / (length(v) - 1) * sum((v - mean(v))^2),
    numeric(1)
  ))
}

vs_frame_y <- function(groups) {
  h <- length(groups)
  data.frame(
    id = seq_len(10 * h),
    region = rep(letters[seq_len(h)], each = 10),
    pair = rep(groups, each = 10),
    y = (seq_len(10 * h))^1.5
  )
}

vs_variance <- function(design, type = NULL) {
  out <- if (is_null(type)) {
    as_svydesign(design)
  } else if (identical(type, "gen_boot")) {
    as_svrepdesign(
      design,
      type = type,
      variance_options = list(exact_vcov = TRUE)
    )
  } else {
    as_svrepdesign(design, type = type)
  }
  stats::vcov(survey::svytotal(~y, out))[1]
}

test_that("one of several stratification variables collapses its strata", {
  skip_if_not_installed("survey")
  # Rung 1 as above, grouping the districts of each region. A copy of the
  # column under another name draws and exports the same.
  frame <- data.frame(
    id = 1:80,
    region = rep(c("N", "S"), each = 40),
    district = rep(c("d1", "d2", "d3", "d4"), each = 10, times = 2),
    y = (1:80)^1.5
  )
  frame$copy <- frame$region
  by <- function(v) {
    sampling_design() |>
      stratify_by(region, district, variance_strata = !!rlang::sym(v)) |>
      draw(n = 1)
  }
  s <- execute(by("region"), frame, seed = 4)
  twin <- execute(by("copy"), frame, seed = 4)
  expect_identical(s$id, twin$id)
  expected <- vs_collapsed_variance(s$y * s$.weight, s$region)
  reached <- character(0)
  for (type in list(NULL, "JKn", "fay_gen_rep", "gen_boot")) {
    label <- type %||% "linearization"
    expect_equal(vs_variance(s, type), expected, tolerance = 1e-10)
    expect_equal(vs_variance(twin, type), expected, tolerance = 1e-10)
    reached <- c(reached, label)
  }
  expect_setequal(
    reached,
    c("linearization", "JKn", "fay_gen_rep", "gen_boot")
  )
  report <- variance_estimators(by("region"), frame)
  expect_false("samplyr_error_variance_strata_argument" %in% report$class)
  # The shared column is protected as a design column.
  expect_error(
    as_svydesign(dplyr::mutate(s, region = "N")),
    class = "samplyr_error_modified_sample"
  )
})

test_that("collapsed strata receive the collapsed-strata variance on every exact route", {
  skip_if_not_installed("survey")
  for (groups in list(c(1, 1, 2, 2), c(1, 1, 1, 2, 2, 2))) {
    frame <- vs_frame_y(groups)
    s <- execute(vs_design(), frame, seed = 1)
    expected <- vs_collapsed_variance(s$y * s$.weight, s$pair)
    reached <- character(0)
    for (type in list(NULL, "JKn", "BRR", "fay_gen_rep", "gen_boot")) {
      if (identical(type, "BRR") && length(groups) == 6L) {
        next
      }
      expect_equal(
        vs_variance(s, type),
        expected,
        tolerance = 1e-10,
        label = paste(
          c("linearization", type)[length(c(type, 1))],
          length(groups)
        )
      )
      reached <- c(reached, type %||% "linearization")
    }
    expect_identical(
      survey::degf(as_svydesign(s)),
      nrow(s) - length(unique(s$pair))
    )
  }
})

test_that("strata that are not collapsed keep their form with collapsed ones", {
  skip_if_not_installed("survey")
  # a and b draw one unit each and are paired; c and d draw two and keep
  # their stratum and its correction.
  frame <- vs_frame_y(c(1, 1, 2, 3))
  s <- execute(
    vs_design(c(a = 1, b = 1, c = 2, d = 2)),
    frame,
    seed = 1
  )
  t <- s$y * s$.weight
  pooled <- (t[s$region == "a"] - t[s$region == "b"])^2
  alone <- sum(vapply(
    c("c", "d"),
    function(h) 10^2 * (1 - 2 / 10) * stats::var(s$y[s$region == h]) / 2,
    numeric(1)
  ))
  for (type in list(NULL, "fay_gen_rep")) {
    expect_equal(vs_variance(s, type), pooled + alone, tolerance = 1e-10)
  }
  # survey's resampling reads one form of fraction per stage, RWYB one
  # method per stage.
  for (type in c("JKn", "bootstrap", "rwyb")) {
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_variance_strata_unsupported",
      label = type
    )
  }
})

test_that("a stratum selected in full next to a collapsed pair has no variance", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:23,
    region = c(rep("a", 10), rep("b", 10), rep("c", 3)),
    pair = c(rep(1, 20), rep(2, 3)),
    y = (1:23)^1.5
  )
  s <- execute(
    vs_design(c(a = 1, b = 1, c = 3)),
    frame,
    seed = 1
  )
  t <- s$y * s$.weight
  expected <- (t[s$region == "a"] - t[s$region == "b"])^2
  for (type in list(NULL, "fay_gen_rep")) {
    expect_equal(vs_variance(s, type), expected, tolerance = 1e-10)
  }
  # JKn and the bootstrap require a correction for every stratum or for none.
  for (type in c("JKn", "bootstrap")) {
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_variance_strata_unsupported",
      label = type
    )
  }
})

test_that("strata selected in full stay separate strata with any labels", {
  skip_if_not_installed("survey")
  # Regions of each exported stratum, so a merge or a split shows.
  cells <- function(s) {
    strata <- as_svydesign(s)$strata[[1]]
    sort(vapply(
      split(s$region, strata),
      function(r) paste(sort(unique(r)), collapse = "+"),
      ""
    ))
  }
  y <- c(3, 8, 20, 41, 100, 200, 300, 400, 500)
  frame <- data.frame(region = rep(c("a", "c", "d"), c(4, 2, 3)), y = y)
  design <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = c(a = 2, c = 2, d = 3))
  # Rung 1: only region a varies, by N^2 (1 - n / N) s^2 / n with N = 4.
  srs_target <- function(s) {
    16 * (1 - 2 / 4) * stats::var(s$y[s$region == "a"]) / 2
  }
  # Two census strata share a missing label, then one has two labels.
  shared <- transform(frame, pair = c("a", "a", "a", "a", NA, NA, NA, NA, NA))
  varied <- transform(frame[1:6, ], pair = c("a", "a", "a", "a", "x", "q"))
  s <- execute(design, shared, seed = 1)
  expect_identical(unname(cells(s)), c("a", "c", "d"))
  expect_equal(vs_variance(s), srs_target(s))
  expect_equal(vs_variance(s, "fay_gen_rep"), srs_target(s))
  s <- execute(
    sampling_design() |>
      stratify_by(region, variance_strata = pair) |>
      draw(n = c(a = 2, c = 2)),
    varied,
    seed = 1
  )
  expect_identical(unname(cells(s)), c("a", "c"))
  expect_equal(vs_variance(s), srs_target(s))
  expect_equal(vs_variance(s, "fay_gen_rep"), srs_target(s))

  # With a pair, a census stratum with two labels stays one stratum of two
  # units, so balanced half-samples can be formed as the preview reports.
  frame <- data.frame(
    region = rep(c("a", "b", "c"), c(4, 4, 2)),
    pair = c(rep("p", 8), "x", "q"),
    y = c(y[1:8], 600, 700)
  )
  design <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = c(a = 1, b = 1, c = 2))
  s <- execute(design, frame, seed = 1)
  expect_identical(unname(cells(s)), c("a+b", "c"))
  t <- s$y * s$.weight
  expect_equal(vs_variance(s), (t[s$region == "a"] - t[s$region == "b"])^2)
  for (route in list(design = list(design, frame), sample = list(s))) {
    report <- do.call(variance_estimators, route)
    brr <- report$estimator %in%
      c("Balanced repeated replication", "Fay's balanced repeated replication")
    expect_identical(report$status[brr], c("approximate", "approximate"))
  }
  for (type in c("BRR", "Fay")) {
    expect_no_error(as_svrepdesign(s, type = type))
  }
})

test_that("a first stage entirely in collapsed strata gets no with-replacement warning", {
  skip_if_not_installed("survey")
  key <- "samplyr_warning_replicate_wr_first_stage"
  warned <- function(s, type) {
    raised <- character(0)
    withCallingHandlers(
      as_svrepdesign(s, type = type),
      warning = function(w) {
        raised <<- c(raised, class(w)[1])
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    )
    key %in% raised
  }
  states <- function(report, type) {
    row <- report[
      report$call == sprintf('as_svrepdesign(x, type = "%s")', type),
    ]
    grepl(key, ifelse(is.na(row$class), "", row$class), fixed = TRUE)
  }
  design <- function(n) {
    sampling_design() |> stratify_by(st, variance_strata = vg) |> draw(n = n)
  }
  frame <- function(st, vg) data.frame(st = st, vg = vg, y = seq_along(st)^1.5)
  cases <- list(
    pair = list(design(1), frame(rep(c("A", "B"), each = 4), "p"), FALSE),
    census_beside_pair = list(
      design(c(A = 1, B = 1, C = 2)),
      frame(rep(c("A", "B", "C"), c(4, 4, 2)), c(rep("p", 8), "x", "q")),
      FALSE
    ),
    # Stratum C keeps its own fraction, so its correction is dropped.
    pair_beside_kept = list(
      design(c(A = 1, B = 1, C = 2)),
      frame(rep(c("A", "B", "C"), each = 4), rep(c("p", "p", "c"), each = 4)),
      TRUE
    )
  )
  for (case in names(cases)) {
    d <- cases[[case]][[1]]
    f <- cases[[case]][[2]]
    s <- execute(d, f, seed = 1)
    t <- s$y * s$.weight
    for (type in c("BRR", "Fay")) {
      label <- paste(case, type)
      expect_identical(warned(s, type), cases[[case]][[3]], label = label)
      for (report in list(
        variance_estimators(s),
        variance_estimators(s, f),
        variance_estimators(d, f)
      )) {
        expect_identical(
          states(report, type),
          cases[[case]][[3]],
          label = label
        )
      }
      if (!cases[[case]][[3]]) {
        # Rung 1: the pair's contrast, and nothing from a take-all stratum.
        expect_equal(
          vs_variance(s, type),
          (t[s$st == "A"] - t[s$st == "B"])^2,
          label = label
        )
      }
    }
  }
  # The design alone cannot tell whether a stratum keeps its fraction.
  report <- variance_estimators(design(1))
  row <- report[report$call == 'as_svrepdesign(x, type = "BRR")', ]
  expect_false(grepl(
    key,
    ifelse(is.na(row$class), "", row$class),
    fixed = TRUE
  ))
  expect_match(row$sample_risk, key, fixed = TRUE)
})

test_that("JK1 reports the first error of its export with a collapsed pair", {
  skip_if_not_installed("survey")
  # Take-all stratum C keeps a fraction with the collapsed pair A and B.
  design <- sampling_design() |>
    stratify_by(st, variance_strata = vg) |>
    draw(n = c(A = 1, B = 1, C = 2))
  frame <- data.frame(
    st = rep(c("A", "B", "C"), c(4, 4, 2)),
    vg = c(rep("p", 8), "x", "q"),
    y = 1:10
  )
  s <- execute(design, frame, seed = 1)
  expect_error(
    as_svrepdesign(s, type = "JK1"),
    class = "samplyr_error_variance_strata_unsupported"
  )
  for (report in list(
    variance_estimators(s),
    variance_estimators(s, frame),
    variance_estimators(design, frame)
  )) {
    row <- report[report$call == 'as_svrepdesign(x, type = "JK1")', ]
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, "samplyr_error_variance_strata_unsupported")
  }
})

test_that("RWYB leaves a stratum selected in full out of collapsed resampling", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  rwyb <- function(s) {
    set.seed(1)
    out <- as_svrepdesign(s, type = "rwyb", replicates = 4000)
    stats::vcov(survey::svytotal(~y, out))[1]
  }
  # Stratum C is a take-all stratum with values far apart, so resampling it as
  # drawn would add about 1000^2 to the pair's contrast.
  design <- sampling_design() |>
    stratify_by(st, variance_strata = vg) |>
    draw(n = c(A = 1, B = 1, C = 2))
  for (labels in list(c(NA, NA), c("x", "q"))) {
    frame <- data.frame(
      st = rep(c("A", "B", "C"), c(4, 4, 2)),
      vg = c(rep("p", 8), labels),
      y = c(1:8 * 10, 0, 1000)
    )
    s <- execute(design, frame, seed = 1)
    t <- s$y * s$.weight
    target <- (t[s$st == "A"] - t[s$st == "B"])^2
    expect_equal(rwyb(s), target, tolerance = 0.1, label = labels[1])
  }
  # At stage 2, within two take-all PSUs.
  frame <- expand.grid(k = 1:4, s2 = c("a", "b"), psu = 1:2)
  frame <- rbind(
    frame[c("psu", "s2")],
    data.frame(psu = rep(1:2, each = 2), s2 = "c")
  )
  frame$g2 <- ifelse(frame$s2 == "c", c("x", "q"), "p")
  frame$y <- ifelse(frame$s2 == "c", c(0, 1000), seq_len(nrow(frame)) * 10)
  s <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(frac = 1) |>
      add_stage() |>
      stratify_by(s2, variance_strata = g2) |>
      draw(n = c(a = 1, b = 1, c = 2)),
    frame,
    seed = 1
  )
  expect_equal(
    rwyb(s),
    stats::vcov(survey::svytotal(~y, as_svydesign(s)))[1],
    tolerance = 0.1
  )
})

test_that("a unit selected with certainty stays a separate stratum", {
  skip_if_not_installed("survey")
  # PSU 1 is selected with certainty in a, with one drawn PSU. Pairs (a, b)
  # and (c, d) each have two drawn PSUs.
  psu <- data.frame(
    ea = 1:12,
    region = rep(c("a", "b", "c", "d"), each = 3),
    pair = rep(c(1, 1, 2, 2), each = 3),
    size = c(100, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3)
  )
  hh <- data.frame(
    ea = rep(1:12, each = 5),
    hh = 1:60,
    y = (1:60 %% 7)^2 + 1:60
  )
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(
      n = c(a = 2, b = 1, c = 1, d = 1),
      method = "pps_brewer",
      mos = size,
      certainty_size = 50
    ) |>
    add_stage() |>
    draw(n = 2)
  s <- execute(design, list(psu, hh), seed = 3)
  expect_true(1L %in% s$ea)
  d <- as.data.frame(s)
  certain <- d$ea == 1L
  t_psu <- tapply(d$y[!certain] * d$.weight[!certain], d$ea[!certain], sum)
  grp <- tapply(d$pair[!certain], d$ea[!certain], unique)
  y1 <- d$y[certain]
  expected <- vs_collapsed_variance(t_psu, grp) +
    5^2 * (1 - 2 / 5) * stats::var(y1) / 2
  for (type in list(NULL, "fay_gen_rep")) {
    expect_equal(vs_variance(s, type), expected, tolerance = 1e-10)
  }
})

test_that("routes that combine samples reject declared variance strata", {
  skip_if_not_installed("survey")
  frame <- vs_frame_y(c(1, 1, 2, 2))
  s <- suppressMessages(
    execute(vs_design(2), frame, seed = 1),
    classes = "samplyr_message_variance_strata_collapsed"
  )
  # A second phase drawn from the sample.
  phase2 <- execute(
    sampling_design() |> draw(n = 4),
    s,
    seed = 2
  )
  # A frame stack.
  frame$in_a <- TRUE
  frame$in_b <- frame$id > 20
  a <- suppressMessages(
    execute(vs_design(2), frame, seed = 1),
    classes = "samplyr_message_variance_strata_collapsed"
  )
  b <- execute(
    sampling_design() |> draw(n = 5),
    frame[frame$in_b, ],
    seed = 3
  )
  stack <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  refused <- character(0)
  for (case in list(
    list("phase 2", function() as_svydesign(phase2)),
    list("phase 2 replicates", function() as_svrepdesign(phase2, type = "JKn")),
    list("stack", function() as_svydesign(stack)),
    list("stack replicates", function() as_svrepdesign(stack, type = "JKn"))
  )) {
    expect_error(
      case[[2]](),
      class = "samplyr_error_variance_strata_unsupported",
      label = case[[1]]
    )
    refused <- c(refused, case[[1]])
  }
  expect_length(refused, 4L)
  # A joint matrix does not describe units treated as with replacement.
  pps <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = 1, method = "pps_brewer", mos = y)
  sp <- execute(pps, vs_frame_y(c(1, 1, 2, 2)), seed = 1)
  expect_error(
    as_svydesign(
      sp,
      pps = survey::ppsmat(joint_expectation(sp, vs_frame_y(c(1, 1, 2, 2)))[[
        1
      ]]),
      variance = "YG"
    ),
    class = "samplyr_error_variance_strata_unsupported"
  )
})

test_that("the preflight rejects declared variance strata in phases as the exports do", {
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(
      expr,
      classes = "samplyr_message_variance_strata_collapsed"
    )
  }
  frame <- data.frame(
    h = rep(letters[1:4], each = 3),
    h2 = rep(c("p", "q"), 6),
    g = 1L,
    y = 1:12
  )
  declared1 <- quiet(execute(
    sampling_design() |> stratify_by(h, variance_strata = g) |> draw(n = 1),
    frame,
    seed = 1
  ))
  plain1 <- quiet(execute(sampling_design() |> draw(n = 8), frame, seed = 1))
  cases <- list(
    earlier = list(sampling_design() |> draw(n = 3), declared1),
    later = list(
      sampling_design() |> stratify_by(h2, variance_strata = g) |> draw(n = 2),
      plain1
    )
  )
  checked <- character(0)
  for (case in names(cases)) {
    design2 <- cases[[case]][[1]]
    phase1 <- cases[[case]][[2]]
    s <- quiet(execute(design2, phase1, seed = 2))
    for (route in c("design", "sample")) {
      report <- quiet(
        if (route == "design") {
          variance_estimators(design2, phase1)
        } else {
          variance_estimators(s)
        }
      )
      exports <- report$status != "not_applicable" &
        report$estimator != "Random groups"
      expect_true(all(report$status[exports] == "unsupported"))
      expect_true(all(
        report$class[exports] == "samplyr_error_variance_strata_unsupported"
      ))
      checked <- c(checked, paste(case, route))
    }
    expect_error(
      as_svydesign(s),
      class = "samplyr_error_variance_strata_unsupported"
    )
    for (type in c("gen_boot", "fay_gen_rep")) {
      expect_error(
        as_svrepdesign(s, type = type),
        class = "samplyr_error_variance_strata_unsupported"
      )
    }
  }
  expect_setequal(
    checked,
    c("earlier design", "earlier sample", "later design", "later sample")
  )
})

test_that("variance strata of a stage not drawn leave a later phase unchanged", {
  skip_if_slow()
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressWarnings(
      expr,
      classes = c(
        "samplyr_warning_census",
        "samplyr_warning_psd_projected",
        "samplyr_warning_twophase_across_units"
      )
    )
  }
  frame <- expand.grid(k = 1:3, sst = 1:4, ea = 1:6)
  frame$pair <- (frame$sst + 1) %/% 2
  frame$y <- (seq_len(nrow(frame)) %% 9)^2
  two_stage <- function(declared) {
    d <- sampling_design() |> cluster_by(ea) |> draw(n = 4) |> add_stage()
    d <- if (declared) {
      stratify_by(d, sst, variance_strata = pair)
    } else {
      stratify_by(d, sst)
    }
    draw(d, n = 1)
  }
  follow_up <- sampling_design() |> draw(n = 30)
  plain1 <- quiet(execute(sampling_design() |> draw(n = 40), frame, seed = 1))
  # Each case with its twin without the declaration: phase 1 drawn
  # through stage 1, and phase 2 drawn through stage 1.
  cases <- list(
    earlier = function(declared) {
      phase1 <- quiet(execute(two_stage(declared), frame, stages = 1, seed = 1))
      list(follow_up, phase1)
    },
    later = function(declared) list(two_stage(declared), plain1)
  )
  # The variance, or the class of the error.
  outcome <- function(sample, type = NULL) {
    tryCatch(
      withr::with_seed(1, {
        export <- quiet(
          if (is_null(type)) {
            as_svydesign(sample)
          } else {
            as_svrepdesign(sample, type = type)
          }
        )
        stats::vcov(survey::svytotal(~y, export))[1, 1]
      }),
      error = function(e) class(e)[1]
    )
  }
  cols <- c("status", "class")
  for (case in names(cases)) {
    with <- cases[[case]](TRUE)
    without <- cases[[case]](FALSE)
    s <- quiet(execute(with[[1]], with[[2]], stages = 1, seed = 2))
    twin <- quiet(execute(without[[1]], without[[2]], stages = 1, seed = 2))
    expect_type(outcome(twin), "double")
    for (type in list(NULL, "gen_boot", "fay_gen_rep")) {
      expect_identical(
        outcome(s, type),
        outcome(twin, type),
        label = paste(case, type %||% "linearization")
      )
    }
    expect_identical(
      quiet(variance_estimators(s))[cols],
      quiet(variance_estimators(twin))[cols]
    )
    if (case == "earlier") {
      expect_identical(
        quiet(variance_estimators(with[[1]], with[[2]]))[cols],
        quiet(variance_estimators(without[[1]], without[[2]]))[cols]
      )
    }
  }
  # So does a frame stack with the sample drawn through stage 1.
  frame$id <- seq_len(nrow(frame))
  frame$in_a <- TRUE
  frame$in_b <- frame$ea > 3
  b <- quiet(execute(
    sampling_design() |> draw(n = 10),
    frame[frame$in_b, ],
    seed = 3
  ))
  stacked <- lapply(c(TRUE, FALSE), function(declared) {
    a <- quiet(execute(two_stage(declared), frame, stages = 1, seed = 1))
    stack <- stack_frames(
      a = a,
      b = b,
      membership = c(a = "in_a", b = "in_b"),
      key = id
    )
    outcome(stack)
  })
  expect_type(stacked[[2]], "double")
  expect_identical(stacked[[1]], stacked[[2]])
  # Drawn through stage 2, phase 1's declaration is used and is an error.
  phase1 <- quiet(execute(two_stage(TRUE), frame, seed = 1))
  s <- quiet(execute(follow_up, phase1, seed = 2))
  expect_error(
    as_svydesign(s),
    class = "samplyr_error_variance_strata_unsupported"
  )
  report <- quiet(variance_estimators(follow_up, phase1))
  expect_identical(
    report$class[report$call == "as_svydesign(x)"],
    "samplyr_error_variance_strata_unsupported"
  )
})

test_that("random groups repeat the design and require no variance strata", {
  skip_if_not_installed("survey")
  s <- execute(
    vs_design(),
    vs_frame_y(c(1, 1, 2, 2)),
    seed = 1,
    reps = 3
  )
  expect_s3_class(as_svrepdesign(s, type = "random_groups"), "svyrep.design")
})

## Preflight, printing and messages

# Regions a and b draw one EA of three, c selects its two EAs in full, d draws
# two of four, and each EA has five households, two drawn.
vs_census_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = c(a = 1, b = 1, c = 2, d = 2)) |>
    add_stage() |>
    draw(n = 2)
}

vs_census_frame <- function(pairs) {
  ea <- data.frame(
    ea = 1:12,
    region = rep(c("a", "b", "c", "d"), c(3, 3, 2, 4)),
    pair = rep(pairs, c(3, 3, 2, 4))
  )
  frame <- ea[rep(seq_len(12), each = 5), ]
  frame$hh <- seq_len(60)
  frame$y <- (frame$hh * 7) %% 11 + frame$hh / 4
  frame
}

test_that("the preflight agrees with every export of declared variance strata", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  quiet <- function(expr) {
    suppressWarnings(expr, classes = "samplyr_warning_replicate_wr_first_stage")
  }
  types <- c(
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "gen_boot",
    "fay_gen_rep"
  )
  designs <- list(
    pairs = list(vs_design(), vs_frame_y(c(1, 1, 2, 2))),
    mixed = list(
      vs_design(c(a = 1, b = 1, c = 2, d = 2)),
      vs_frame_y(c(1, 1, 2, 3))
    ),
    pps = list(
      sampling_design() |>
        stratify_by(region, variance_strata = pair) |>
        draw(n = 1, method = "pps_brewer", mos = y),
      vs_frame_y(c(1, 1, 2, 2))
    ),
    # A take-all stratum above a later stage is a set of certainty units, which
    # the generic types use to rebuild stage 1, collapsed or alone.
    census_pooled = list(vs_census_design(), vs_census_frame(c(1, 1, 1, 2))),
    census_alone = list(vs_census_design(), vs_census_frame(c(1, 1, 3, 2)))
  )
  checked <- character(0)
  for (case in names(designs)) {
    design <- designs[[case]][[1]]
    frame <- designs[[case]][[2]]
    s <- quiet(execute(design, frame, seed = 1))
    for (route in c("sample", "frame")) {
      report <- quiet(
        if (route == "sample") {
          variance_estimators(s)
        } else {
          variance_estimators(design, frame)
        }
      )
      expect_identical(
        report$status[report$estimator == "Taylor linearization"],
        "approximate"
      )
      for (type in types) {
        status <- report$status[
          report$call == sprintf('as_svrepdesign(x, type = "%s")', type)
        ]
        exported <- tryCatch(
          {
            quiet(as_svrepdesign(s, type = type))
            TRUE
          },
          error = function(e) FALSE
        )
        expect_identical(
          exported,
          status != "unsupported",
          label = paste(case, route, type, status)
        )
        checked <- c(checked, paste(case, route, type))
      }
    }
  }
  expect_length(unique(checked), 100L)
})

test_that("the design and the comparison show the declaration", {
  design <- vs_design()
  printed <- paste(
    cli::ansi_strip(capture.output(print(design))),
    collapse = "\n"
  )
  expect_match(printed, "variance_strata = pair", fixed = TRUE)
  plain <- sampling_design() |> stratify_by(region) |> draw(n = 1)
  result <- compare_designs(design, plain, vs_frame())
  row <- result$specification[
    result$specification$aspect == "variance_strata",
  ]
  expect_identical(row$x, "pair")
  expect_identical(row$y, NA_character_)
  expect_identical(row$status, "differ")
  # It stays outside the verdict.
  expect_identical(result$verdict, "agree")
})

test_that("the summary counts the declared variance strata", {
  # Pairs (a, b) and (e, f), and c and d alone with two draws each.
  s <- execute(
    vs_design(c(a = 1, b = 1, c = 2, d = 2, e = 1, f = 1)),
    vs_frame_y(c(1, 1, 2, 3, 4, 4)),
    seed = 1
  )
  expect_identical(
    summary(s)$variance_strata,
    data.frame(
      stage = 1L,
      columns = "pair",
      n_variance_strata = 4L,
      n_collapsed = 2L,
      n_strata_collapsed = 4L
    )
  )
  printed <- capture.output(print(summary(s)))
  expect_true("  stratify       region, variance_strata = pair" %in% printed)
  expect_true("  collapsed      4 strata in 2 variance strata" %in% printed)
  expect_true("  not_collapsed  2 strata" %in% printed)
  # A take-all stratum has no drawn unit, so its group is not counted.
  frame <- data.frame(
    id = 1:23,
    region = c(rep("a", 10), rep("b", 10), rep("c", 3)),
    pair = c(rep(1, 20), rep(2, 3)),
    y = 1:23
  )
  whole <- execute(vs_design(c(a = 1, b = 1, c = 3)), frame, seed = 1)
  expect_identical(
    unlist(summary(whole)$variance_strata[c(
      "n_variance_strata",
      "n_collapsed"
    )]),
    c(n_variance_strata = 1L, n_collapsed = 1L)
  )
  plain <- execute(
    sampling_design() |> stratify_by(region) |> draw(n = 2),
    frame,
    seed = 1
  )
  expect_null(summary(plain)$variance_strata)
})

test_that("frame_summary() counts the declared variance strata", {
  design <- vs_design(c(a = 1, b = 1, c = 2, d = 2, e = 1, f = 1))
  frame <- vs_frame_y(c(1, 1, 2, 3, 4, 4))
  expect_identical(frame_summary(design, frame)$n_variance_strata, 4L)
  s <- execute(design, frame, seed = 1)
  expect_identical(frame_summary(s)$n_variance_strata, 4L)
  # A grouping that splits a stratum has no count. The preview accepts
  # it, since first-order probabilities do not depend on it.
  split <- frame
  split$pair[1] <- 9
  expect_identical(
    frame_summary(design, split)$n_variance_strata,
    NA_integer_
  )
  # Stage 2 declares none.
  two <- frame_summary(vs_two_stage(), list(vs_psu(), vs_hh()))
  expect_identical(two$n_variance_strata, c(2L, NA))
  plain <- sampling_design() |> stratify_by(region) |> draw(n = 2)
  expect_false(
    "n_variance_strata" %in% names(frame_summary(plain, frame))
  )
})

test_that("the singleton advice names variance_strata where it applies", {
  skip_if_not_installed("survey")
  frame <- vs_frame()
  msg <- tryCatch(
    execute(
      sampling_design() |> stratify_by(region) |> draw(n = 1),
      frame,
      seed = 1
    ),
    samplyr_message_singleton_pool = function(m) conditionMessage(m)
  )
  expect_match(msg, "variance_strata", fixed = TRUE)
  s <- suppressMessages(
    execute(
      sampling_design() |> stratify_by(region) |> draw(n = 1),
      frame,
      seed = 1
    ),
    classes = "samplyr_message_singleton_pool"
  )
  warning <- tryCatch(
    as_svydesign(s),
    samplyr_warning_lonely_psu = function(w) conditionMessage(w)
  )
  expect_match(warning, "variance_strata", fixed = TRUE)
})

## Expectation over every sample

test_that("the expectation formula reproduces two closed forms", {
  # Strata (1, 3, 5) and (8, 10, 12), one unit each by srswor, paired.
  Y <- c(1, 3, 5, 8, 10, 12)
  h <- rep(1:2, each = 3)
  pik <- rep(1 / 3, 6)
  pikl <- outer(pik, pik)
  pikl[outer(h, h, "==")] <- 0
  diag(pikl) <- pik
  u <- uc_expectation(Y, rep(0, 6), pik, pikl, rep(1, 6))
  expect_equal(u$variance, 48)
  expect_equal(u$expected, 489)
  pairs <- expand.grid(i = 1:3, j = 4:6)
  v <- mapply(
    function(i, j) uc_estimate(3 * Y[c(i, j)], c(1, 1)),
    pairs$i,
    pairs$j
  )
  expect_equal(mean(v), 489)
  parts <- uc_bias_parts(Y, rep(0, 6), pik, pikl, h, rep(1, 6))
  expect_equal(unname(parts), c(0, 441, 441))

  # One unit of three collapsed with two units of four by srswor: 18 samples.
  Y <- c(1, 3, 5, 8, 10, 12, 20)
  h <- c(1, 1, 1, 2, 2, 2, 2)
  pik <- c(rep(1 / 3, 3), rep(1 / 2, 4))
  pikl <- outer(pik, pik)
  pikl[1:3, 1:3] <- 0
  pikl[4:7, 4:7] <- 1 / 6
  diag(pikl) <- pik
  second <- utils::combn(4:7, 2)
  grid <- expand.grid(a = 1:3, b = seq_len(ncol(second)))
  t <- lapply(seq_len(nrow(grid)), function(r) {
    c(3 * Y[grid$a[r]], 2 * Y[second[, grid$b[r]]])
  })
  totals <- vapply(t, sum, numeric(1))
  v <- vapply(t, uc_estimate, numeric(1), group = c(1, 1, 1))
  u <- uc_expectation(Y, rep(0, 7), pik, pikl, rep(1, 7))
  expect_equal(mean(totals^2) - mean(totals)^2, 404 / 3)
  expect_equal(u$variance, 404 / 3)
  expect_equal(mean(v), 1421 / 3)
  expect_equal(u$expected, 1421 / 3)
  parts <- uc_bias_parts(Y, rep(0, 7), pik, pikl, h, rep(1, 7))
  expect_equal(unname(parts), c(83, 256, 339))
})

test_that("the exported variance averages to the collapsed expectation", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # One PSU by PPS in each of four strata paired in two, two of three households
  # below. A seed reaches each first-stage sample, and y is swapped in below.
  mos <- c(3, 5, 1, 1, 1, 3, 5, 3)
  psu <- data.frame(
    ea = 1:8,
    region = rep(letters[1:4], each = 2),
    pair = rep(c(1, 1, 2, 2), each = 2),
    size = mos
  )
  y <- c(
    1,
    2,
    4,
    3,
    7,
    8,
    2,
    2,
    5,
    9,
    1,
    4,
    6,
    6,
    3,
    8,
    12,
    10,
    4,
    1,
    2,
    7,
    5,
    9
  )
  hh <- data.frame(ea = rep(1:8, each = 3), hh = 1:24, y = y)
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 2)
  found <- list()
  for (seed in 1:2000) {
    s <- execute(design, list(psu, hh), seed = seed)
    key <- paste(sort(unique(s$ea)), collapse = ",")
    found[[key]] <- found[[key]] %||% s
    if (length(found) == 16L) {
      break
    }
  }
  expect_length(found, 16L)
  pik <- mos / rep(tapply(mos, psu$region, sum), each = 2)
  subsets <- utils::combn(3, 2)
  grid <- as.matrix(expand.grid(rep(list(1:3), 4)))
  prob <- mean_v <- mean_t <- mean_t2 <- 0
  for (s in found) {
    eas <- sort(unique(s$ea))
    variants <- vapply(
      seq_len(nrow(grid)),
      function(r) {
        out <- s$y
        for (j in 1:4) {
          out[s$ea == eas[j]] <- y[3 * (eas[j] - 1) + subsets[, grid[r, j]]]
        }
        out
      },
      numeric(nrow(s))
    )
    colnames(variants) <- paste0("v", seq_len(nrow(grid)))
    sv <- as_svydesign(s)
    sv$variables <- cbind(sv$variables, variants)
    est <- survey::svytotal(
      stats::reformulate(colnames(variants)),
      sv
    )
    p <- prod(pik[eas]) / 3^4
    prob <- prob + p * nrow(grid)
    mean_v <- mean_v + p * sum(diag(stats::vcov(est)))
    mean_t <- mean_t + p * sum(stats::coef(est))
    mean_t2 <- mean_t2 + p * sum(stats::coef(est)^2)
  }
  Y <- as.vector(tapply(y, hh$ea, sum))
  V2 <- as.vector(3^2 * (1 - 2 / 3) * tapply(y, hh$ea, stats::var) / 2)
  pikl <- outer(pik, pik)
  pikl[outer(psu$region, psu$region, "==")] <- 0
  diag(pikl) <- pik
  u <- uc_expectation(Y, V2, pik, pikl, psu$pair)
  parts <- uc_bias_parts(Y, V2, pik, pikl, psu$region, psu$pair)
  expect_equal(prob, 1)
  expect_equal(mean_t, sum(y))
  expect_equal(mean_t2 - mean_t^2, u$variance)
  expect_equal(mean_v, u$expected)
  expect_equal(mean_v - u$variance, parts[["between"]])
  expect_equal(parts[["wr"]], 0)
})

## Invariance and entry points

test_that("row order changes neither the preflight nor the variance", {
  skip_if_not_installed("survey")
  frame <- vs_frame_y(c(1, 1, 2, 2, 3, 3))
  design <- vs_design(2)
  quiet <- function(expr) {
    suppressMessages(
      expr,
      classes = "samplyr_message_variance_strata_collapsed"
    )
  }
  expect_identical(
    as.data.frame(quiet(variance_estimators(design, frame))),
    as.data.frame(quiet(variance_estimators(design, frame[rev(seq_len(60)), ])))
  )
  s <- quiet(execute(design, frame, seed = 1))
  expect_identical(s$id, quiet(execute(design, frame, seed = 1))$id)
  reversed <- dplyr::arrange(s, dplyr::desc(id))
  for (type in list(NULL, "JKn", "fay_gen_rep")) {
    expect_equal(
      vs_variance(reversed, type),
      vs_variance(s, type),
      tolerance = 1e-10,
      label = type %||% "linearization"
    )
  }
})

test_that("the builder, the design file and a replay export the same variance", {
  skip_if_not_installed("survey")
  frame <- vs_frame_y(c(1, 1, 2, 2))
  built <- execute(vs_design(), frame, seed = 3)
  read <- execute(read_design(design_json(vs_design())), frame, seed = 3)
  replayed <- replay_design(
    read_design(design_json(built, frame = frame)),
    frame
  )
  for (type in list(NULL, "JKn", "BRR")) {
    expected <- vs_variance(built, type)
    expect_equal(vs_variance(read, type), expected, label = type)
    expect_equal(vs_variance(replayed, type), expected, label = type)
  }
})

## Random sizes, domains and ratios

test_that("random sizes reject variance strata and keep the variance of each stratum", {
  skip_if_not_installed("survey")
  # Two units with probability 1/2 and y = 1 have variance 2. Pairing them
  # would give 0 whenever both are drawn.
  frame <- data.frame(id = 1:2, h = c("a", "b"), pair = 1, y = 1)
  expect_error(
    sampling_design() |>
      stratify_by(h, variance_strata = pair) |>
      draw(frac = 0.5, method = "bernoulli"),
    class = "samplyr_error_variance_strata_unsupported"
  )
  design <- sampling_design() |>
    draw(frac = 0.5, method = "bernoulli", on_empty = "silent")
  checked <- 0L
  for (seed in 1:20) {
    s <- execute(design, frame, seed = seed)
    if (nrow(s) < 2L) {
      next
    }
    expect_equal(vs_variance(s), 2 * (1 - 0.5) / 0.5^2)
    checked <- checked + 1L
  }
  expect_gt(checked, 0L)
})

test_that("a domain and a ratio on collapsed strata use the collapsed form", {
  skip_if_not_installed("survey")
  frame <- vs_frame_y(c(1, 1, 2, 2, 3, 3))
  frame$x <- frame$id %% 5 + 2
  frame$dom <- rep(c("u", "r"), 30)
  s <- suppressMessages(
    execute(vs_design(2), frame, seed = 1),
    classes = "samplyr_message_variance_strata_collapsed"
  )
  sv <- as_svydesign(s)
  by_dom <- survey::svyby(~y, ~dom, sv, survey::svytotal)
  for (d in c("r", "u")) {
    expect_equal(
      survey::SE(by_dom)[by_dom$dom == d]^2,
      vs_collapsed_variance(s$.weight * s$y * (s$dom == d), s$pair),
      tolerance = 1e-10,
      label = d
    )
  }
  ratio <- survey::svyratio(~y, ~x, sv)
  z <- s$.weight * (s$y - stats::coef(ratio)[[1]] * s$x) / sum(s$.weight * s$x)
  expect_equal(
    survey::SE(ratio)[[1]]^2,
    vs_collapsed_variance(z, s$pair),
    tolerance = 1e-10
  )
})

## Later stages

# Two take-all PSUs, segment strata 1 to 4 numbered again in each, and
# pairs of strata within each PSU.
vs_later_frame <- function() {
  f <- data.frame(psu = rep(1:2, each = 12), sst = rep(rep(1:4, each = 3), 2))
  f$hh <- seq_len(24)
  f$pair <- (f$sst + 1) %/% 2
  f$y <- (f$hh * 7) %% 9 + 1
  f
}

vs_later_design <- function() {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    stratify_by(sst, variance_strata = pair) |>
    draw(n = 1)
}

# PSU 1 pairs strata (1, 2) and (3, 4). PSU 2 uses label A for stratum 1
# alone, which draws two units, and B for strata 2 to 4.
vs_reused_frame <- function() {
  f <- data.frame(
    psu = rep(1:2, c(12, 13)),
    sst = c(rep(1:4, each = 3), rep(1, 4), rep(2:4, each = 3))
  )
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 7) %% 11 + f$hh / 4
  f$grp <- ifelse(
    f$psu == 1,
    ifelse(f$sst <= 2, "A", "B"),
    ifelse(f$sst == 1, "A", "B")
  )
  f
}

vs_reused_design <- function(take_a = 2) {
  takes <- data.frame(
    psu = rep(1:2, each = 4),
    sst = rep(1:4, 2),
    n = c(1, 1, 1, 1, take_a, 1, 1, 1)
  )
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    stratify_by(psu, sst, variance_strata = grp) |>
    draw(n = takes)
}

# Two regions of three EAs, two drawn in each. Eight segments per EA in
# strata of two, one drawn per stratum, the strata paired, two households
# of three below.
vs_corrected_frame <- function() {
  seg <- data.frame(
    ea = rep(1:6, each = 8),
    seg = rep(1:8, 6),
    sst = rep(rep(1:4, each = 2), 6),
    pair = rep(rep(c(1, 1, 2, 2), each = 2), 6)
  )
  f <- merge(seg, data.frame(k = 1:3))
  f <- f[order(f$ea, f$seg, f$k), ]
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 5) %% 13 + f$ea
  f$region <- ifelse(f$ea <= 3, "n", "s")
  f
}

vs_corrected_design <- function(declared = TRUE) {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage()
  design <- if (declared) {
    stratify_by(design, sst, variance_strata = pair)
  } else {
    stratify_by(design, sst)
  }
  design |>
    cluster_by(seg) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}

# The stage-1 term of each region, with its correction, plus each PSU's
# collapsed stage-2 term at its stage-1 fraction.
vs_corrected_variance <- function(s) {
  d <- as.data.frame(s)
  t <- d$y * d$.weight
  out <- 0
  for (h in unique(d$region)) {
    r <- d$region == h
    t_psu <- tapply(t[r], d$ea[r], sum)
    out <- out + (1 - 2 / 3) * vs_collapsed_variance(t_psu, rep(1, 2))
  }
  for (i in unique(d$ea)) {
    r <- d$ea == i
    t_seg <- tapply(t[r], d$seg[r], sum)
    g <- tapply(d$pair[r], d$seg[r], unique)
    out <- out + 2 / 3 * vs_collapsed_variance(t_seg, g)
  }
  out
}

# Three stages. Regions a to d draw one EA each by PPS, paired in rpair,
# and region e takes its single EA with certainty, whose segment strata
# are paired in spair.
vs_three_stage_frame <- function() {
  psu <- data.frame(
    ea = 1:9,
    region = c("a", "a", "b", "b", "c", "c", "d", "d", "e"),
    rpair = c(1, 1, 1, 1, 2, 2, 2, 2, 3),
    size = c(1, 2, 1, 1, 2, 1, 1, 1, 40)
  )
  seg <- data.frame(
    ea = rep(1:9, each = 8),
    seg = rep(1:8, 9),
    sst = rep(rep(1:4, each = 2), 9),
    spair = rep(rep(c("x", "x", "y", "y"), each = 2), 9)
  )
  f <- merge(merge(psu, seg), data.frame(k = 1:3))
  f <- f[order(f$ea, f$seg, f$k), ]
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 7) %% 17 + 2 * f$seg
  f
}

vs_three_stage_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = rpair) |>
    cluster_by(ea) |>
    draw(
      n = c(a = 1, b = 1, c = 1, d = 1, e = 1),
      method = "pps_brewer",
      mos = size
    ) |>
    add_stage() |>
    stratify_by(sst, variance_strata = spair) |>
    cluster_by(seg) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}

test_that("a later stage collapses strata within each parent on every exact route", {
  skip_if_not_installed("survey")
  s <- execute(vs_later_design(), vs_later_frame(), seed = 3)
  expected <- vs_collapsed_variance(s$y * s$.weight, paste(s$psu, s$pair))
  for (type in list(NULL, "JKn", "BRR", "fay_gen_rep", "gen_boot")) {
    expect_equal(
      vs_variance(s, type),
      expected,
      tolerance = 1e-10,
      label = type %||% "linearization"
    )
  }
  expect_no_message(
    execute(vs_later_design(), vs_later_frame(), seed = 3),
    class = "samplyr_message_singleton_pool"
  )
})

test_that("a later-stage label names a group inside its parent only", {
  skip_if_not_installed("survey")
  s <- execute(
    vs_reused_design(),
    vs_reused_frame(),
    seed = 2
  )
  d <- as.data.frame(s)
  t <- d$y * d$.weight
  one <- d$psu == 1
  alone <- d$psu == 2 & d$sst == 1
  rest <- d$psu == 2 & d$sst != 1
  expected <- vs_collapsed_variance(t[one], d$grp[one]) +
    4^2 * (1 - 2 / 4) * stats::var(d$y[alone]) / 2 +
    vs_collapsed_variance(t[rest], d$grp[rest])
  for (type in list(NULL, "JKn", "fay_gen_rep", "gen_boot")) {
    expect_equal(
      vs_variance(s, type),
      expected,
      tolerance = 1e-10,
      label = type %||% "linearization"
    )
  }
  expect_error(
    as_svrepdesign(s, type = "rwyb"),
    class = "samplyr_error_variance_strata_unsupported"
  )
  # Label A of PSU 2 has one stratum drawing one unit. Read across PSUs,
  # it would join the A of PSU 1.
  frame <- vs_reused_frame()
  frame <- frame[!(frame$psu == 2 & frame$sst == 1 & frame$hh > 15), ]
  for (route in names(vs_entry_points(vs_reused_design(1), frame))) {
    expect_error(
      vs_entry_points(vs_reused_design(1), frame)[[route]](),
      class = "samplyr_error_variance_strata_singleton",
      label = route
    )
  }
  expect_identical(
    unlist(summary(s)$variance_strata[c(
      "n_variance_strata",
      "n_collapsed",
      "n_strata_collapsed"
    )]),
    c(n_variance_strata = 4L, n_collapsed = 3L, n_strata_collapsed = 7L)
  )
  expect_identical(
    frame_summary(
      vs_reused_design(),
      vs_reused_frame()
    )$n_variance_strata,
    c(NA, 4L)
  )
})

test_that("a corrected first stage passes the collapsed term at its fraction", {
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(
      suppressWarnings(
        expr,
        classes = c(
          "samplyr_warning_replicate_first_stage_fpc",
          "simpleWarning"
        )
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  frame <- vs_corrected_frame()
  for (seed in 1:3) {
    s <- quiet(execute(vs_corrected_design(), frame, seed = seed))
    for (type in list(NULL, "fay_gen_rep", "gen_boot")) {
      expect_equal(
        vs_variance(s, type),
        vs_corrected_variance(s),
        tolerance = 1e-10,
        label = paste(type %||% "linearization", seed)
      )
    }
    # The jackknife reads stage 1 only, so the declaration changes nothing.
    plain <- quiet(execute(vs_corrected_design(FALSE), frame, seed = seed))
    expect_equal(
      quiet(vs_variance(s, "JKn")),
      quiet(vs_variance(plain, "JKn"))
    )
  }
  # A staged execution draws its own later stages and exports them by the
  # same rule.
  psu <- unique(frame[c("ea", "region")])
  first <- quiet(execute(vs_corrected_design(), psu, stages = 1, seed = 7))
  staged <- quiet(execute(
    first,
    frame[frame$ea %in% first$ea, ],
    stages = 2:3,
    seed = 8
  ))
  for (type in list(NULL, "fay_gen_rep")) {
    expect_equal(
      vs_variance(staged, type),
      vs_corrected_variance(staged),
      tolerance = 1e-10
    )
  }
})

test_that("three stages collapse PSU strata and SSU strata under certainty", {
  skip_if_not_installed("survey")
  s <- execute(
    vs_three_stage_design(),
    vs_three_stage_frame(),
    seed = 2
  )
  d <- as.data.frame(s)
  t <- d$y * d$.weight
  certain <- d$region == "e"
  expect_true(all(d$.certainty_1[certain]))
  expected <- vs_collapsed_variance(
    tapply(t[!certain], d$ea[!certain], sum),
    tapply(d$rpair[!certain], d$ea[!certain], unique)
  ) +
    vs_collapsed_variance(
      tapply(t[certain], d$seg[certain], sum),
      tapply(d$spair[certain], d$seg[certain], unique)
    )
  for (type in list(NULL, "JKn", "BRR", "fay_gen_rep", "gen_boot")) {
    expect_equal(
      vs_variance(s, type),
      expected,
      tolerance = 1e-10,
      label = type %||% "linearization"
    )
  }
})

test_that("the preflight agrees with every export at later stages", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  quiet <- function(expr) {
    suppressWarnings(
      expr,
      classes = c(
        "samplyr_warning_replicate_first_stage_fpc",
        "samplyr_warning_replicate_wr_first_stage",
        "simpleWarning"
      )
    )
  }
  types <- c(
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "gen_boot",
    "fay_gen_rep"
  )
  cases <- list(
    paired = list(vs_later_design(), vs_later_frame()),
    reused = list(vs_reused_design(), vs_reused_frame()),
    corrected = list(vs_corrected_design(), vs_corrected_frame()),
    three = list(vs_three_stage_design(), vs_three_stage_frame())
  )
  checked <- character(0)
  for (case in names(cases)) {
    design <- cases[[case]][[1]]
    frame <- cases[[case]][[2]]
    s <- quiet(execute(design, frame, seed = 2))
    for (route in c("sample", "frame")) {
      report <- quiet(
        if (route == "sample") {
          variance_estimators(s)
        } else {
          variance_estimators(design, frame)
        }
      )
      expect_identical(
        report$status[report$estimator == "Taylor linearization"],
        "approximate",
        label = paste(case, route)
      )
      for (type in types) {
        row <- report[
          report$call == sprintf('as_svrepdesign(x, type = "%s")', type),
        ]
        exported <- tryCatch(
          {
            quiet(as_svrepdesign(s, type = type))
            TRUE
          },
          error = function(e) FALSE
        )
        # Without its frame, an error may be reported only as a risk.
        agrees <- if (exported) {
          row$status != "unsupported"
        } else {
          row$status == "unsupported" ||
            (route == "sample" && !is.na(row$sample_risk))
        }
        expect_true(agrees, label = paste(case, route, type, row$status))
        checked <- c(checked, paste(case, route, type))
      }
    }
  }
  expect_length(unique(checked), 80L)
  # RWYB is an error with the frame, which shows both forms in every PSU.
  report <- quiet(variance_estimators(vs_reused_design(), vs_reused_frame()))
  row <- report[report$call == 'as_svrepdesign(x, type = "rwyb")', ]
  expect_identical(row$status, "unsupported")
  expect_identical(row$determined_by, "frame")
  expect_identical(row$stage, 2L)
})

test_that("types that replicate stage 1 alone report no later grouping they skip", {
  skip_if_not_installed("survey")
  quiet <- function(expr) {
    suppressMessages(
      suppressWarnings(
        expr,
        classes = c(
          "samplyr_warning_replicate_first_stage_fpc",
          "samplyr_warning_replicate_wr_first_stage",
          "simpleWarning"
        )
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  first_only <- c("JKn", "BRR", "Fay", "bootstrap", "subbootstrap")
  note_of <- function(report, type) {
    report$note[report$call == sprintf('as_svrepdesign(x, type = "%s")', type)]
  }
  # Stage 1 draws two EAs per region and has no certainty unit, so these
  # types use stage 1 alone: the declaration leaves their variance as is.
  s <- quiet(execute(vs_corrected_design(), vs_corrected_frame(), seed = 2))
  s0 <- quiet(execute(
    vs_corrected_design(declared = FALSE),
    vs_corrected_frame(),
    seed = 2
  ))
  expect_identical(s$.weight, s0$.weight)
  report <- quiet(variance_estimators(s))
  for (type in first_only) {
    withr::with_seed(1, v <- quiet(vs_variance(s, type)))
    withr::with_seed(1, v0 <- quiet(vs_variance(s0, type)))
    expect_equal(v, v0, label = type)
    expect_no_match(note_of(report, type), "variance strata of stage 2")
  }
  expect_match(note_of(report, "fay_gen_rep"), "variance strata of stage 2")
  # The frame cannot rule out a certainty PSU, so the note states where the
  # strata enter.
  report <- quiet(variance_estimators(
    vs_corrected_design(),
    vs_corrected_frame()
  ))
  for (type in first_only) {
    expect_match(note_of(report, type), "enter only inside PSUs selected")
  }
  # Under a take-all stage 1, every PSU is certain and the strata enter.
  s <- quiet(execute(vs_later_design(), vs_later_frame(), seed = 3))
  report <- quiet(variance_estimators(s))
  expect_match(note_of(report, "JKn"), "enter only inside PSUs selected")
})
