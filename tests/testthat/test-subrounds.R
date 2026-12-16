## subrounds(): a one-visit partition of one period

poura_urban <- function() {
  bfa_eas[bfa_eas$commune == "Poura" & bfa_eas$urban_rural == "Urban", ]
}

pps_12 <- function() {
  sampling_design() |>
    draw(n = 12, method = "pps_systematic", mos = households)
}

test_that("a certainty unit belongs to one subround like any other unit", {
  skip_if_slow()
  # Poura's largest urban EA is certain at n = 12, so a count would keep
  # it separate and leave the twelve panels unbalanced.
  certain_period <- integer(0)
  for (seed in 1:20) {
    sample <- suppressMessages(
      execute(pps_12(), poura_urban(), seed = seed, panels = subrounds(12)),
      classes = "samplyr_message_certainty_selected"
    )
    expect_identical(sum(sample$.certainty_1), 1L)
    expect_identical(tabulate(sample$.panel, 12), rep(1L, 12))
    certain_period <- c(certain_period, sample$.panel[sample$.certainty_1])
  }
  expect_gt(length(unique(certain_period)), 1L)
})

test_that("a count assigns certainty units in a separate pool", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = 12),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_panel_certainty"
    )
  )
  record <- attr(sample, "metadata")$panel_assignment
  expect_identical(record$version, 8L)
  expect_identical(record$certainty, "permanent")
  expect_identical(
    vapply(record$pools, `[[`, character(1), "class"),
    c("rotating", "certainty")
  )
})

test_that("a subrounds record assigns certainty with one pool per stratum", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  record <- attr(sample, "metadata")$panel_assignment
  expect_identical(record$version, 8L)
  expect_identical(record$certainty, "assigned")
  expect_identical(record$panels, 12L)
  expect_identical(
    vapply(record$pools, `[[`, character(1), "class"),
    "rotating"
  )
  expect_identical(record$schedule$active, as.vector(diag(12) == 1))
})

test_that("strata allocated in multiples of k have equal subrounds", {
  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(
      n = 24,
      method = "pps_systematic",
      mos = households,
      control = c(province, commune)
    ) |>
    execute(bfa_eas, seed = 1, panels = subrounds(12))
  counts <- table(sample$region, sample$.panel)
  expect_identical(dim(counts), c(13L, 12L))
  expect_true(all(counts == 2L))
})

test_that("a stratum with fewer units than subrounds is rejected", {
  frame <- data.frame(
    st = rep(c("a", "b"), c(30, 20)),
    id = 1:50
  )
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = c(a = 12, b = 5))
  err <- tryCatch(
    execute(design, frame, seed = 1, panels = subrounds(12)),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_panel_small_pool")
  expect_match(conditionMessage(err), "Every subround requires units")
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "\"st = b (5)\"",
    fixed = TRUE
  )

  expect_error(
    execute(
      design,
      frame,
      seed = 1,
      panels = subrounds(12),
      small_pool = "permanent"
    ),
    class = "samplyr_error_subrounds_small_pool"
  )
})

test_that("subrounds() requires one whole number of at least 2", {
  expect_error(subrounds(1), class = "samplyr_error_panel_count")
  expect_error(subrounds(c(2, 3)), class = "samplyr_error_panel_count")
  expect_error(subrounds("a"), class = "samplyr_error_panel_count")
  expect_error(subrounds(2.5), class = "samplyr_error_panel_count")
  # A count beyond R's integers is an error, not coerced to NA.
  expect_no_warning(expect_error(
    subrounds(2^31),
    class = "samplyr_error_panel_count"
  ))
  expect_no_warning(expect_error(
    execute(
      sampling_design() |> draw(n = 4),
      data.frame(id = 1:20),
      seed = 1,
      panels = 2^31
    ),
    class = "samplyr_error_panel_count"
  ))
  expect_identical(subrounds(.Machine$integer.max)$k, .Machine$integer.max)
  expect_identical(subrounds(12)$k, 12L)
  expect_output(print(subrounds(12)), "<subrounds: 12>", fixed = TRUE)
  expect_error(format(subrounds(12), width = 20), class = "rlib_error_dots")
})

test_that("a rotation program rejects a selection divided into subrounds", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  expect_error(
    rotation_program(
      list(a = sample),
      schedule = data.frame(panel = 1:12, period = 1:12)
    ),
    class = "samplyr_error_program_subrounds"
  )
})

test_that("subrounds below the first stage spread the units of one parent", {
  frame <- data.frame(
    psu = rep(1:6, each = 30),
    size = rep(c(500, 10, 10, 10, 10, 10), each = 30)
  )
  frame$hh <- seq_len(nrow(frame))
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_systematic", mos = size) |>
    add_stage() |>
    draw(n = 12)
  sample <- suppressMessages(
    execute(design, frame, seed = 1, panels = subrounds(4), panel_stage = 2),
    classes = "samplyr_message_certainty_selected"
  )
  expect_true(any(sample$.certainty_1))
  expect_false(anyNA(sample$.panel))
  # Each PSU's twelve households fill the four subrounds three times.
  per_psu <- table(sample$psu, sample$.panel)
  expect_true(all(per_psu == 3L))
})

## A period drawn by subround, and the header lines

test_that("each subround can be returned with its exact weights", {
  sample <- sampling_design() |>
    stratify_by(region) |>
    draw(
      n = 24,
      method = "pps_systematic",
      mos = households,
      control = c(province, commune)
    ) |>
    execute(bfa_eas, seed = 1, panels = subrounds(12))
  seen <- integer(0)
  for (t in 1:12) {
    period <- execute(sample, period = 1, subround = t)
    ids <- period$.sample_id
    expect_setequal(ids, sample$.sample_id[sample$.panel == t])
    # Each region's 24 EAs form one block of 2k units with two per period,
    # so the activation probability is 2/24 and the factor 12.
    full <- sample$.weight[match(ids, sample$.sample_id)]
    expect_equal(period$.weight, full * 12)
    seen <- c(seen, ids)
  }
  expect_false(anyDuplicated(seen) > 0L)
  expect_setequal(seen, sample$.sample_id)
})

test_that("a certainty unit is only in the occasion of its subround", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  certain <- sample$.sample_id[sample$.certainty_1]
  found_in <- integer(0)
  for (t in 1:12) {
    period <- execute(sample, period = 1, subround = t)
    if (certain %in% period$.sample_id) found_in <- c(found_in, t)
  }
  expect_identical(found_in, sample$.panel[sample$.certainty_1])
})

test_that("the header names subrounds, rotation groups and occasions", {
  periods_sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(tbl_sum(periods_sample)[["Subrounds"]], "12 (in .panel)")
  expect_identical(
    tbl_sum(execute(periods_sample, period = 1, subround = 3))[["Subround"]],
    "3 of 12"
  )

  count_sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = 12),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_panel_certainty"
    )
  )
  expect_identical(
    tbl_sum(count_sample)[["Panels"]],
    "12 rotation groups, no schedule"
  )

  schedule <- data.frame(
    panel = rep(1:4, 3),
    period = rep(1:3, each = 4),
    active = c(
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE
    )
  )
  rotating <- execute(
    sampling_design() |> draw(n = 40),
    data.frame(id = 1:200),
    seed = 1,
    panels = schedule
  )
  expect_identical(
    tbl_sum(rotating)[["Panels"]],
    "4 rotation groups over 3 periods"
  )
  expect_identical(
    tbl_sum(execute(rotating, period = 2))[["Occasion"]],
    "period 2"
  )

  plain <- execute(
    sampling_design() |> draw(n = 4),
    data.frame(id = 1:20),
    seed = 1
  )
  expect_false(any(
    c("Subrounds", "Panels", "Subround", "Occasion") %in%
      names(tbl_sum(plain))
  ))
})

## Periods survive a design file and a replay

test_that("a subrounds sample round-trips and replays as subrounds", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 3, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = poura_urban())
  read_back <- read_design(path)
  replayed <- suppressMessages(
    replay_design(read_back, poura_urban()),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(replayed$.panel, sample$.panel)
  expect_identical(replayed$ea_id, sample$ea_id)
  record <- attr(replayed, "metadata")$panel_assignment
  expect_identical(record$version, 8L)
  expect_identical(record$certainty, "assigned")
  expect_identical(tabulate(replayed$.panel, 12), rep(1L, 12))
})

## A count with certainty units reports what it does with them

capture_panel_certainty <- function(expr) {
  found <- list()
  withCallingHandlers(
    force(expr),
    samplyr_message_panel_certainty = function(m) {
      found[[length(found) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  found
}

test_that("a count with certainty units points to subrounds()", {
  found <- capture_panel_certainty(suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = 12),
    classes = "samplyr_message_certainty_selected"
  ))
  expect_length(found, 1L)
  expect_identical(found[[1]]$stage, 1L)
  expect_identical(found[[1]]$payload$n_certainty, 1L)
  expect_identical(found[[1]]$payload$n_pools, 1L)
  expect_match(
    conditionMessage(found[[1]]),
    "panels = subrounds(12)",
    fixed = TRUE
  )
})

test_that("subrounds, schedules and samples without certainty stay silent", {
  quiet <- function(expr) {
    capture_panel_certainty(suppressMessages(
      expr,
      classes = "samplyr_message_certainty_selected"
    ))
  }
  expect_length(
    quiet(
      execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12))
    ),
    0L
  )
  schedule <- data.frame(
    panel = rep(1:4, 3),
    period = rep(1:3, each = 4),
    active = c(
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE
    )
  )
  expect_length(
    quiet(
      execute(pps_12(), poura_urban(), seed = 1, panels = schedule)
    ),
    0L
  )
  expect_length(
    quiet(
      execute(
        sampling_design() |> draw(n = 12),
        poura_urban(),
        seed = 1,
        panels = 12
      )
    ),
    0L
  )
})

## summary() reports how evenly each stratum fills the subrounds

subrounds_block <- function(x) {
  out <- withr::with_options(list(width = 80L), format(summary(x)))
  start <- which(out == "Subrounds")
  if (!length(start)) {
    return(character(0))
  }
  end <- start + which(out[-seq_len(start)] == "")[1L]
  out[(start + 1L):(end - 1L)]
}

subrounds_by_region <- function(n) {
  sampling_design() |>
    stratify_by(region) |>
    draw(n = n, method = "pps_systematic", mos = households) |>
    execute(bfa_eas, seed = 1, panels = subrounds(12))
}

test_that("an allocation in multiples of k is even everywhere", {
  expect_identical(
    subrounds_block(subrounds_by_region(24)),
    c("  k      12", "  even   13/13 strata", "  units  2 per subround")
  )
  periods <- summary(subrounds_by_region(24))$subrounds
  expect_identical(periods$k, 12L)
  expect_identical(periods$pools$min, rep(2L, 13))
  expect_identical(periods$pools$max, rep(2L, 13))
})

test_that("uneven strata are named with their range", {
  n <- data.frame(
    region = levels(bfa_eas$region),
    n = c(24, 26, 24, 24, 38, rep(24, 7), 25)
  )
  expect_identical(
    subrounds_block(subrounds_by_region(n)),
    c(
      "  k       12",
      "  even    10/13 strata",
      "  uneven  Cascades 2 to 3, Centre-Nord 3 to 4, Sud-Ouest 2 to 3"
    )
  )
})

test_that("a long list of uneven strata is truncated", {
  block <- subrounds_block(subrounds_by_region(25))
  expect_identical(block[2], "  even    0/13 strata")
  expect_match(block[3], "^  uneven  Boucle du Mouhoun 2 to 3, ")
  expect_match(block[length(block)], ", 8 more$")
})

test_that("a single pool and samples without periods print no strata", {
  sample <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1, panels = subrounds(12)),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(
    subrounds_block(sample),
    c("  k      12", "  units  1 per subround")
  )
  plain <- suppressMessages(
    execute(pps_12(), poura_urban(), seed = 1),
    classes = "samplyr_message_certainty_selected"
  )
  expect_false(any(grepl("Subrounds", capture.output(summary(plain)))))
  expect_null(summary(plain)$subrounds)
  expect_null(summary(execute(sample, period = 1, subround = 1))$subrounds)
})

test_that("periods of a first stage list their units before the next stage", {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 24, method = "pps_systematic", mos = households) |>
    add_stage() |>
    draw(n = 12, method = "systematic")
  selected <- execute(
    design,
    bfa_eas,
    stages = 1,
    seed = 1,
    panels = subrounds(12)
  )
  month <- dplyr::filter(as.data.frame(selected), .panel == 3)
  expect_identical(nrow(month), 26L)
  listing <- function(eas) {
    eas <- as.data.frame(eas)[c("ea_id", "region")]
    eas[rep(seq_len(nrow(eas)), each = 15), ]
  }
  expect_error(
    execute(selected, listing(month), seed = 2),
    class = "samplyr_error_frame_missing_parent"
  )
  expect_error(
    execute(selected, period = 1, subround = 3),
    class = "samplyr_error_occasion_incomplete_master"
  )
  complete <- execute(selected, listing(selected), seed = 2)
  expect_setequal(
    execute(complete, period = 1, subround = 3)$ea_id,
    month$ea_id
  )
})

test_that("an occasion exports the certainty units of its subround as a sample without replacement", {
  skip_if_not_installed("survey")
  # Every unit is selected with certainty, and each subround has three of
  # the twelve.
  frame <- data.frame(id = 1:12, y = seq(10, 120, 10), m = 10)
  master <- execute(
    sampling_design() |>
      draw(n = 12, method = "pps_brewer", mos = m, certainty_size = 5),
    frame,
    seed = 1,
    panels = subrounds(4)
  )
  expect_true(all(master$.certainty_1))
  occasion <- execute(master, period = 1, subround = 1)
  expect_identical(nrow(occasion), 3L)
  # The master has no variance, and the subround is a sample of 3 of the 12
  # without replacement (closed form).
  expected <- 12^2 * (1 - 3 / 12) * stats::var(occasion$y) / 3
  svy <- as_svydesign(occasion)
  expect_null(svy$variables$.census)
  expect_equal(
    as.numeric(vcov(survey::svytotal(~y, svy))),
    expected,
    tolerance = 1e-12
  )
  for (type in c("auto", "JK1")) {
    rep <- as_svrepdesign(occasion, type = type)
    expect_equal(
      as.numeric(vcov(survey::svytotal(~y, rep))),
      expected,
      tolerance = 1e-12,
      info = type
    )
  }

  # A stratified census: each stratum's units fill one quota block, which
  # its subround draws from without replacement.
  frame <- data.frame(id = 1:20, g = rep(1:2, c(8, 12)), y = (1:20)^2)
  master <- sampling_design() |>
    stratify_by(g) |>
    draw(frac = 1) |>
    execute(frame, seed = 3, panels = subrounds(4))
  occasion <- execute(master, period = 1, subround = 1)
  y <- split(occasion$y, occasion$g)
  n <- lengths(y)
  N <- c(8, 12)
  expect_identical(unname(n), c(2L, 3L))
  expect_equal(
    as.numeric(vcov(survey::svytotal(~y, as_svydesign(occasion)))),
    sum(N^2 * (1 - n / N) * vapply(y, stats::var, numeric(1)) / n),
    tolerance = 1e-12
  )

  # With units drawn at random, a certainty unit stays in its pool, so no
  # drawn unit is left alone in a stratum.
  mixed <- data.frame(id = 1:40, m = c(rep(60, 4), rep(1, 36)))
  mixed$y <- c(200, 80, 150, 20, (1:36 * 7) %% 19)
  withr::local_options(survey.lonely.psu = "fail")
  drawn_alone <- logical(0)
  # Seeds 8 and 14 give one drawn unit with two certainty units.
  for (seed in c(1, 3, 8, 14)) {
    master <- suppressMessages(
      execute(
        sampling_design() |> draw(n = 12, method = "pps_brewer", mos = m),
        mixed,
        seed = seed,
        panels = subrounds(4)
      ),
      classes = "samplyr_message_certainty_selected"
    )
    occasion <- execute(master, period = 1, subround = 1)
    drawn_alone <- c(drawn_alone, sum(!occasion$.certainty_1) == 1L)
    se <- survey::SE(survey::svytotal(
      ~y,
      as_svydesign(occasion)
    ))
    expect_gt(as.vector(se), 0)
  }
  expect_identical(drawn_alone, c(FALSE, FALSE, TRUE, TRUE))
})
