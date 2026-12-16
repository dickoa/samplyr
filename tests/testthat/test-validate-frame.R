# validate_frame() input guards, the happy path, and the missing, type and
# range issues. PRN and balanced aux checks are tested in test-prn.R and
# test-balanced.R.

good_frame <- data.frame(
  region = rep(c("N", "S"), each = 10),
  district = rep(letters[1:4], each = 5),
  size = runif(20, 1, 100),
  y = rnorm(20)
)

test_that("validate_frame returns invisibly TRUE for a valid frame", {
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4)

  expect_true(validate_frame(design, good_frame))
  expect_invisible(validate_frame(design, good_frame))
})

test_that("validate_frame() rejects invalid inputs", {
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4)

  expect_error(
    validate_frame(list(), good_frame),
    "sampling_design",
    class = "samplyr_error_design_expected"
  )
  expect_error(
    validate_frame(design, 1:5),
    "data frame",
    class = "samplyr_error_frame_not_data_frame"
  )
  expect_error(
    validate_frame(design, good_frame[0, ]),
    class = "samplyr_error_frame_empty"
  )
  expect_error(
    execute(design, good_frame[0, ], seed = 1),
    class = "samplyr_error_frame_empty"
  )
})

test_that("validate_frame accepts a valid stage selector", {
  design <- sampling_design() |>
    cluster_by(district) |>
    draw(n = 2, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 1)

  # A cluster-level MOS must be constant within the cluster.
  cluster_frame <- good_frame
  cluster_frame$size <- rep(c(10, 20, 30, 40), each = 5)

  expect_true(validate_frame(design, cluster_frame, stages = 1))
  expect_error(
    validate_frame(design, cluster_frame, stages = 1.5),
    class = "samplyr_error_stage_selector"
  )
  expect_error(
    validate_frame(design, good_frame, stages = 1),
    class = "samplyr_error_frame_cluster_invariant"
  )
})

test_that("validate_frame detects a missing stratification variable", {
  design <- sampling_design() |>
    stratify_by(zzz) |>
    draw(n = 4)

  expect_error(
    validate_frame(design, good_frame),
    "stratification variable",
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("validate_frame detects a missing cluster variable", {
  design <- sampling_design() |>
    cluster_by(zzz) |>
    draw(n = 2, method = "pps_brewer", mos = size)

  expect_error(
    validate_frame(design, good_frame),
    "cluster variable",
    class = "samplyr_error_frame_missing_vars"
  )
})

test_that("validate_frame detects MOS problems", {
  base <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = size)

  missing_mos <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = zzz)
  expect_error(
    validate_frame(missing_mos, good_frame),
    "MOS variable",
    class = "samplyr_error_frame_missing_vars"
  )

  type_mos <- sampling_design() |>
    draw(n = 2, method = "pps_brewer", mos = region)
  expect_error(
    validate_frame(type_mos, good_frame),
    "must be numeric",
    class = "samplyr_error_frame_invalid"
  )

  na_frame <- good_frame
  na_frame$size[1] <- NA
  expect_error(
    validate_frame(base, na_frame),
    "contains NA values",
    class = "samplyr_error_frame_invalid"
  )

  neg_frame <- good_frame
  neg_frame$size <- -neg_frame$size
  expect_error(
    validate_frame(base, neg_frame),
    "contains negative values",
    class = "samplyr_error_frame_invalid"
  )

  inf_frame <- good_frame
  inf_frame$size[1] <- Inf
  expect_error(
    validate_frame(base, inf_frame),
    "contains infinite values",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("validate_frame() rejects a PPS pool with no positive size", {
  frame <- data.frame(
    id = 1:20,
    s = rep(c("a", "b"), each = 10),
    size = c(1:10, rep(0, 10))
  )
  # A positive total in stratum a does not make stratum b drawable.
  stratified <- sampling_design() |>
    stratify_by(s) |>
    draw(n = 2, method = "pps_brewer", mos = size)
  err <- expect_error(
    validate_frame(stratified, frame),
    class = "samplyr_error_mos_zero_sum"
  )
  expect_match(conditionMessage(err), "1 of 2 candidate pools")
  expect_identical(err$payload$pool_keys, "b")
  expect_error(
    suppressWarnings(
      execute(stratified, frame, seed = 1),
      classes = "samplyr_warning_mos_zero"
    ),
    class = "samplyr_error_mos_zero_sum"
  )

  # Certainty can take every unit with a positive size.
  certain <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size, certainty_size = 4)
  one_big <- data.frame(id = 1:10, size = c(5, rep(0, 9)))
  expect_error(
    validate_frame(certain, one_big),
    class = "samplyr_error_mos_zero_sum"
  )
  expect_error(
    suppressWarnings(
      execute(certain, one_big, seed = 1),
      classes = "samplyr_warning_mos_zero"
    ),
    class = "samplyr_error_mos_zero_sum"
  )

  # Zero sizes are fine where some size remains, and outside PPS.
  frame$size <- frame$size + 1
  expect_true(validate_frame(stratified, frame))
  frame$size <- 0
  expect_true(validate_frame(sampling_design() |> draw(n = 2), frame))
})

test_that("a random-size draw is checked by the rule of its probabilities", {
  on.exit(sondage::unregister_method("sized_random"), add = TRUE)
  sondage::register_method(
    "sized_random",
    "wor",
    fixed_size = FALSE,
    probabilities = "exact",
    variance_family = "poisson",
    sample_fn = function(pik, ...) {
      sondage::unequal_prob_wor(pik, method = "poisson")$sample
    }
  )
  frame <- data.frame(id = 1:10, size = c(5, 2, rep(0, 8)))
  # A registered random-size method spreads its sample size by inclusion_prob().
  for (design in list(
    sampling_design() |>
      draw(n = 3, method = "pps_sized_random", mos = size, on_empty = "silent"),
    sampling_design() |>
      draw(
        frac = 0.3,
        method = "pps_sized_random",
        mos = size,
        on_empty = "silent"
      )
  )) {
    expect_error(
      validate_frame(design, frame),
      class = "samplyr_error_mos_too_few_positive"
    )
    expect_error(
      suppressWarnings(
        execute(design, frame, seed = 1),
        classes = "samplyr_warning_mos_zero"
      ),
      class = "samplyr_error_mos_too_few_positive"
    )
  }
  # pps_poisson caps its probabilities instead, so the same take proceeds.
  for (design in list(
    sampling_design() |> draw(n = 3, method = "pps_poisson", mos = size),
    sampling_design() |> draw(frac = 0.3, method = "pps_poisson", mos = size)
  )) {
    expect_true(validate_frame(design, frame))
    expect_s3_class(
      suppressWarnings(
        execute(design, frame, seed = 1),
        classes = c(
          "samplyr_warning_mos_zero",
          "samplyr_warning_poisson_shortfall"
        )
      ),
      "tbl_sample"
    )
  }
})

test_that("validate_frame() rejects a sample size above the number of units of positive size", {
  on.exit(sondage::unregister_method("sized_wor"), add = TRUE)
  sondage::register_method(
    "sized_wor",
    "wor",
    sample_fn = function(pik, ...) {
      sondage::unequal_prob_wor(pik, method = "brewer")$sample
    },
    probabilities = "exact"
  )
  # Two units have all the size, and each design selects three.
  frame <- data.frame(
    id = 1:10,
    size = c(5, 2, rep(0, 8)),
    lon = seq(0, 1, length.out = 10),
    lat = rev(seq(0, 1, length.out = 10))
  )
  designs <- list(
    sampling_design() |> draw(n = 3, method = "pps_brewer", mos = size),
    sampling_design() |> draw(n = 3, method = "cube", mos = size),
    sampling_design() |>
      draw(n = 3, method = "lpm2", mos = size, spread = c(lon, lat)),
    sampling_design() |> draw(n = 3, method = "pps_sized_wor", mos = size)
  )
  for (design in designs) {
    expect_error(
      validate_frame(design, frame),
      class = "samplyr_error_mos_too_few_positive"
    )
    expect_error(
      suppressWarnings(
        execute(design, frame, seed = 1),
        classes = "samplyr_warning_mos_zero"
      ),
      class = "samplyr_error_mos_too_few_positive"
    )
  }

  # The same applies to a registered method and a balanced one at zero size.
  frame$size <- 0
  for (design in designs[c(2, 4)]) {
    expect_error(
      validate_frame(design, frame),
      class = "samplyr_error_mos_zero_sum"
    )
    expect_error(
      execute(design, frame, seed = 1),
      class = "samplyr_error_mos_zero_sum"
    )
  }

  # A draw with replacement, or of random size, needs only a positive total.
  frame$size <- c(5, 2, rep(0, 8))
  expect_true(validate_frame(
    sampling_design() |> draw(n = 3, method = "pps_multinomial", mos = size),
    frame
  ))
  expect_true(validate_frame(
    sampling_design() |> draw(frac = 0.3, method = "pps_poisson", mos = size),
    frame
  ))

  # The message counts the sample size, not the units of positive size.
  expect_error(
    suppressWarnings(
      execute(designs[[1]], frame, seed = 1),
      classes = "samplyr_warning_mos_zero"
    ),
    "A draw of 3 units by size requires",
    class = "samplyr_error_mos_too_few_positive"
  )

  # Certainty selects the largest unit, and the rest of the sample size is
  # short.
  certain <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = size, certainty_size = 4)
  err <- expect_error(
    validate_frame(certain, frame),
    class = "samplyr_error_mos_too_few_positive"
  )
  expect_identical(err$payload$n_found, 1L)
  frame$size[3] <- 1
  expect_true(validate_frame(certain, frame))
})

test_that("validate_frame detects auxiliary variable NA values", {
  design <- sampling_design() |>
    draw(n = 2, method = "balanced", aux = size)

  na_frame <- good_frame
  na_frame$size[1] <- NA
  expect_error(
    validate_frame(design, na_frame),
    "auxiliary variable .* contains NA values",
    class = "samplyr_error_frame_invalid"
  )
})

test_that("validate_frame() and execute() reject infinite auxiliary values", {
  design <- sampling_design() |>
    draw(n = 2, method = "cube", aux = size)

  for (bad in c(Inf, -Inf)) {
    inf_frame <- good_frame
    inf_frame$size[1] <- bad
    expect_error(
      validate_frame(design, inf_frame),
      "auxiliary variable .* contains infinite values",
      class = "samplyr_error_frame_invalid"
    )
    expect_error(
      execute(design, inf_frame, seed = 1),
      "Auxiliary variable .* contains infinite values",
      class = "samplyr_error_frame_invalid"
    )
  }
})

test_that("validate_frame detects a missing control variable", {
  design <- sampling_design() |>
    draw(n = 2, method = "systematic", control = zzz)

  expect_error(
    validate_frame(design, good_frame),
    "control variable",
    class = "samplyr_error_frame_missing_vars"
  )
})

## Fingerprint comparison for designs restored with read_design()

fp_design <- sampling_design() |>
  stratify_by(region) |>
  draw(n = 4)

fp_restored <- read_design(design_json(fp_design, frame = good_frame))

test_that("validate_frame is silent when the frame matches the fingerprint", {
  expect_no_message(validate_frame(fp_restored, good_frame))
  expect_true(validate_frame(fp_restored, good_frame))
})

test_that("the fingerprint hash ignores the data-frame class", {
  expect_no_message(validate_frame(fp_restored, tibble::as_tibble(good_frame)))

  from_tibble <- read_design(
    design_json(fp_design, frame = tibble::as_tibble(good_frame))
  )
  expect_no_message(validate_frame(from_tibble, good_frame))
})

test_that("the fingerprint hash ignores column order but not row order", {
  reordered_cols <- good_frame[, rev(names(good_frame))]
  expect_no_message(validate_frame(fp_restored, reordered_cols))

  reordered_rows <- good_frame[rev(seq_len(nrow(good_frame))), ]
  expect_message(
    validate_frame(fp_restored, reordered_rows),
    "same structure but different content",
    class = "samplyr_message_frame_fingerprint"
  )
})

test_that("validate_frame informs when rows changed and still passes", {
  expect_message(
    out <- validate_frame(fp_restored, good_frame[-1, ]),
    "Frame differs",
    class = "samplyr_message_frame_fingerprint"
  )
  expect_true(out)
  expect_message(
    validate_frame(fp_restored, good_frame[-1, ]),
    "19 rows instead of the 20 recorded",
    class = "samplyr_message_frame_fingerprint"
  )
})

test_that("validate_frame reports removed, added, and retyped columns", {
  modified <- good_frame
  modified$y <- NULL
  modified$extra <- 1
  modified$size <- as.character(modified$size)

  # Matched on the condition: a sink-based capture is empty under a reporter.
  expect_message(
    validate_frame(fp_restored, modified),
    "\"y\" no longer present",
    class = "samplyr_message_frame_fingerprint"
  )
  expect_message(
    validate_frame(fp_restored, modified),
    "new column \"extra\"",
    class = "samplyr_message_frame_fingerprint"
  )
  expect_message(
    validate_frame(fp_restored, modified),
    "size \\(character instead of numeric\\)",
    class = "samplyr_message_frame_fingerprint"
  )
})

test_that("validate_frame reports content-only changes", {
  modified <- good_frame
  modified$y[1] <- modified$y[1] + 1

  expect_message(
    validate_frame(fp_restored, modified),
    "same structure but different content",
    class = "samplyr_message_frame_fingerprint"
  )
})

test_that("the fingerprint argument switches between warn and ignore", {
  expect_warning(
    validate_frame(fp_restored, good_frame[-1, ], fingerprint = "warn"),
    "Frame differs",
    class = "samplyr_warning_frame_fingerprint"
  )
  expect_no_message(
    validate_frame(fp_restored, good_frame[-1, ], fingerprint = "ignore")
  )
})

test_that("a design without a fingerprint is validated without a comparison", {
  expect_no_message(validate_frame(fp_design, good_frame[-1, ]))

  no_fp <- read_design(design_json(fp_design))
  expect_no_message(validate_frame(no_fp, good_frame[-1, ]))
})

## Two-phase linkage pre-flight
#
# With a tbl_sample frame, validate_frame() warns about linkage problems that
# would fail at as_svydesign() time, and validation still passes.

test_that("a data frame gives no phase-linkage warning", {
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4)

  expect_no_warning(validate_frame(design, good_frame))
})

test_that("a second phase with a shared unique identifier passes without a warning", {
  frame <- data.frame(id = 1:100, x = rnorm(100))
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 40) |>
    execute(frame, seed = 1)

  phase2_design <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 10)

  expect_no_warning(validate_frame(phase2_design, phase1))
  expect_true(validate_frame(phase2_design, phase1))
})

test_that("phases that declare different units are linkable", {
  # Neither phase redeclares the other's unit. The bridge is their compound.
  frame <- data.frame(
    psu = rep(1:8, each = 6),
    hh = rep(1:24, each = 2),
    id = seq_len(48),
    y = 1
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 1)

  phase2_design <- sampling_design() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 1)

  expect_no_warning(validate_frame(phase2_design, phase1))

  skip_if_not_installed("survey")
  expect_s3_class(
    quiet_across(as_svydesign(execute(phase2_design, phase1, seed = 3))),
    "twophase2"
  )
})

test_that("a phase-2 design that declares no unit still links through phase 1", {
  # Phase 1's identifier is on every phase-2 row, which the bridge needs.
  frame <- data.frame(id = 1:100, x = rnorm(100))
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 40) |>
    execute(frame, seed = 1)

  phase2_design <- sampling_design() |>
    draw(n = 10)

  expect_no_warning(validate_frame(phase2_design, phase1))

  skip_if_not_installed("survey")
  expect_s3_class(
    as_svydesign(execute(phase2_design, phase1, seed = 2)),
    "twophase2"
  )
})

test_that("phases that declare no unit link by row position", {
  frame <- data.frame(id = 1:100, x = rnorm(100), size = 1:100)
  phase1 <- sampling_design() |>
    draw(n = 40) |>
    execute(frame, seed = 1)

  # A simple random subsample is phase 1's design and needs no link.
  srs <- sampling_design() |> draw(n = 10)
  expect_no_warning(validate_frame(srs, phase1))

  phase2_design <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = size)
  expect_no_warning(validate_frame(phase2_design, phase1))

  phase2 <- execute(phase2_design, phase1, seed = 2)
  expect_identical(phase1$id[phase2$.phase1_row], phase2$id)
  skip_if_not_installed("survey")
  expect_s3_class(as_svydesign(phase2), "twophase2")
})

test_that("a phase 2 of complete phase-1 clusters links by row position", {
  # psu repeats across the retained rows, so it cannot be the join key.
  frame <- data.frame(
    psu = rep(1:10, each = 5),
    id = 1:50,
    x = rnorm(50)
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(frame, seed = 2)

  phase2_design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2)
  expect_no_warning(validate_frame(phase2_design, phase1))

  phase2 <- execute(phase2_design, phase1, seed = 1)
  expect_identical(phase1$id[phase2$.phase1_row], phase2$id)
  skip_if_not_installed("survey")
  expect_s3_class(as_svydesign(phase2), "twophase2")
})

## execute() judges later stages before it draws
#
# A later stage is checked on every reachable parent, not only those a seed
# selects, so a frame defect fails on every seed.

na_psu_frame <- function() {
  frame <- data.frame(
    psu = rep(1:20, each = 5),
    id = 1:100,
    st = rep(c("A", "B", "A", "B", "A"), 20),
    m = stats::runif(100, 1, 2)
  )
  frame$st[frame$psu %in% c(3, 8, 14, 19)] <- NA
  frame
}

na_psu_design <- function() {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    stratify_by(st) |>
    draw(n = 1)
}

test_that("a defect at a later stage is rejected with every seed", {
  frame <- na_psu_frame()
  for (seed in 1:20) {
    expect_error(
      execute(na_psu_design(), frame, seed = seed),
      class = "samplyr_error_frame_invalid",
      label = paste("seed", seed)
    )
  }
  # The same class validate_frame() raises for the same frame.
  expect_error(
    validate_frame(na_psu_design(), frame),
    class = "samplyr_error_frame_invalid"
  )
})

test_that("separate registers are checked on every reachable unit", {
  frame <- na_psu_frame()
  psus <- frame[!duplicated(frame$psu), c("psu", "m")]
  for (seed in 1:5) {
    expect_error(
      execute(na_psu_design(), list(psus, frame), seed = seed),
      class = "samplyr_error_frame_invalid"
    )
  }

  # Rows of a PSU the first register does not list are unreachable.
  reachable <- psus[!psus$psu %in% c(3, 8, 14, 19), ]
  expect_s3_class(
    execute(
      na_psu_design(),
      list(reachable, frame),
      seed = 1
    ),
    "tbl_sample"
  )
})

test_that("a defect two stages below is rejected before stage 1 is drawn", {
  frame <- na_psu_frame()
  frame$hh <- rep(1:2, length.out = 100)
  frame$st <- "A"
  frame$m[frame$psu == 11] <- NA
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1, method = "pps_brewer", mos = m)
  for (seed in 1:10) {
    expect_error(
      execute(design, frame, seed = seed),
      class = "samplyr_error_frame_invalid"
    )
  }
})

test_that("units missing from the next register give a warning in execute()", {
  # A parent unit without rows in the next register is accepted unless it
  # is selected.
  frame <- na_psu_frame()
  frame$st <- "A"
  psus <- frame[!duplicated(frame$psu), c("psu", "m")]
  lower <- frame[frame$psu != 20, ]
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)
  expect_warning(
    s <- execute(design, list(psus, lower), seed = 1),
    class = "samplyr_warning_frame_incomplete_register"
  )
  expect_s3_class(s, "tbl_sample")
})

test_that("execute() and validate_frame() reject frame defects with the same class", {
  pps <- sampling_design() |> draw(n = 3, method = "pps_brewer", mos = size)
  strata <- sampling_design() |> stratify_by(region) |> draw(n = 2)
  clusters <- sampling_design() |> cluster_by(psu) |> draw(n = 2)
  later <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 1)
  cases <- list(
    empty = list(pps, data.frame(size = numeric(0)), "frame_empty"),
    mos_na = list(pps, data.frame(size = c(1:9, NA)), "frame_invalid"),
    mos_negative = list(pps, data.frame(size = c(-1, 0, 1:8)), "frame_invalid"),
    mos_infinite = list(pps, data.frame(size = c(Inf, 1:9)), "frame_invalid"),
    strata_na = list(
      strata,
      data.frame(region = c("A", "A", "B", "B", NA, "A", "B")),
      "frame_invalid"
    ),
    cluster_na = list(
      clusters,
      data.frame(psu = c(1, 1, 2, 2, NA, 3, 3)),
      "frame_invalid"
    ),
    later_cluster_na = list(
      later,
      data.frame(psu = c(1, 1, 1, NA, 2, 2)),
      "frame_invalid"
    )
  )
  classes <- c(
    frame_empty = "samplyr_error_frame_empty",
    frame_invalid = "samplyr_error_frame_invalid"
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    expect_error(
      execute(case[[1]], case[[2]], seed = 1),
      class = classes[[case[[3]]]],
      info = name
    )
    expect_error(
      validate_frame(case[[1]], case[[2]]),
      class = classes[[case[[3]]]],
      info = name
    )
  }
  # A separate register is judged strictly on its parent ids.
  registers <- list(data.frame(psu = 1:2), data.frame(psu = c(1, 1, NA, 2)))
  expect_error(
    validate_frame(later, registers),
    class = "samplyr_error_frame_ancestry_na"
  )
})

test_that("validate_frame() reads a listing by hit as execute() does", {
  bern <- function(design, prn) {
    draw(
      design,
      frac = 0.5,
      method = "bernoulli",
      prn = {{ prn }},
      on_empty = "silent"
    )
  }
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2, method = "srswr") |>
    add_stage() |>
    cluster_by(ssu) |>
    bern(u) |>
    add_stage() |>
    bern(v)
  first <- execute(design, data.frame(psu = 1L), stages = 1, seed = 1)
  expect_identical(first$.draw_1, 1:2)
  # Each hit lists the unit with a separate PRN.
  listing <- data.frame(psu = 1L, ssu = 1L, .draw_1 = 1:2, u = c(0.1, 0.2))
  expect_true(validate_frame(first, listing, stages = 2))
  expect_no_error(execute(first, listing, stages = 2, seed = 2))
  # A value that varies inside one hit is an error in both.
  varying <- data.frame(
    psu = 1L,
    ssu = 1L,
    .draw_1 = c(1L, 1L, 2L, 2L),
    u = c(0.1, 0.3, 0.2, 0.2)
  )
  # A hit the stage did not make, and an omitted hit, are an error in both.
  unmade <- transform(listing, .draw_1 = 3:4)
  for (route in list(validate_frame, execute)) {
    expect_error(
      route(first, varying, stages = 2),
      class = "samplyr_error_frame_cluster_invariant"
    )
    expect_error(
      route(first, unmade, stages = 2),
      "has 2 draws that were not made at the previous stage",
      class = "samplyr_error_frame_draws"
    )
    expect_error(
      route(first, listing[1, ], stages = 2),
      "1 draw of a listed unit has no rows",
      class = "samplyr_error_frame_draws"
    )
  }
})

## Sizes for strata the stage cannot reach

strata_frame <- function() {
  data.frame(
    id = 1:60,
    st = rep(c("A", "B", "C"), each = 20),
    g = rep(c("x", "y"), 30),
    psu = rep(1:12, each = 5)
  )
}

test_that("a size for a stratum absent from the frame is rejected", {
  frame <- strata_frame()
  designs <- list(
    named_n = sampling_design() |>
      stratify_by(st) |>
      draw(n = c(A = 2, B = 3, C = 1, Z = 4)),
    named_frac = sampling_design() |>
      stratify_by(st) |>
      draw(frac = c(A = 0.1, B = 0.1, C = 0.1, Z = 0.5)),
    table_n = sampling_design() |>
      stratify_by(st, g) |>
      draw(
        n = data.frame(
          st = c("A", "A", "B", "B", "C", "C", "Z"),
          g = c("x", "y", "x", "y", "x", "y", "x"),
          n = 1
        )
      )
  )
  expect_identical(names(designs), c("named_n", "named_frac", "table_n"))
  for (name in names(designs)) {
    expect_error(
      execute(designs[[name]], frame, seed = 1),
      class = "samplyr_error_alloc_unknown_strata",
      label = name
    )
    expect_error(
      validate_frame(designs[[name]], frame),
      class = "samplyr_error_alloc_unknown_strata",
      label = paste(name, "validate_frame")
    )
  }

  # Tables that describe strata may be reused and keep their extra rows.
  s <- sampling_design() |>
    stratify_by(
      st,
      alloc = "neyman",
      variance = c(A = 1, B = 2, C = 3, Z = 9)
    ) |>
    draw(n = 10) |>
    execute(frame, seed = 1)
  expect_identical(nrow(s), 10L)
})

test_that("a later stage is checked on every parent unit it can reach", {
  skip_if_slow()
  frame <- strata_frame()
  # z exists in PSU 12 only. Most parents lack it, and that is normal.
  frame$g[frame$psu == 12] <- c("x", "y", "z", "z", "z")
  stage_two <- function(n) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3) |>
      add_stage() |>
      stratify_by(g) |>
      draw(n = n)
  }
  expect_error(
    execute(stage_two(c(x = 1, y = 1, z = 1, w = 1)), frame, seed = 1),
    class = "samplyr_error_alloc_unknown_strata"
  )
  # Every seed passes: a parent without z takes its x and y entries only.
  for (seed in 1:5) {
    expect_s3_class(
      execute(stage_two(c(x = 1, y = 1, z = 1)), frame, seed = seed),
      "tbl_sample"
    )
  }

  # A fraction keyed on every unit of the frame, as a take-all table is.
  # Every pool has one unit, so the half rounds up to all of them.
  frame$ea <- frame$id
  by_ea <- data.frame(ea = frame$ea, frac = 0.5)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    stratify_by(ea) |>
    draw(frac = by_ea)
  expect_warning(
    s <- execute(design, frame, seed = 1),
    class = "samplyr_warning_census"
  )
  expect_s3_class(s, "tbl_sample")
})

test_that("a continuation is checked on the register it is given", {
  frame <- strata_frame()
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(st) |>
    draw(n = c(A = 1, B = 1, C = 1, Z = 1))
  first <- execute(design, frame, stages = 1, seed = 1)
  expect_error(
    execute(first, frame, seed = 2),
    class = "samplyr_error_alloc_unknown_strata"
  )

  # Two PSUs reach at most two strata, but the third is still in the register.
  complete <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(st) |>
    draw(n = c(A = 1, B = 1, C = 1))
  first <- execute(complete, frame, stages = 1, seed = 1)
  expect_lt(length(unique(first$st)), 3L)
  expect_s3_class(execute(first, frame, seed = 2), "tbl_sample")
  expect_no_error(validate_frame(first, frame))
})

test_that("a table of sizes over every parent unit applies to a selected listing", {
  # The table is set before stage 1. The listing covers the selected PSUs.
  areas <- data.frame(psu = 1:4)
  frame <- expand.grid(hh = 1:10, psu = 1:4)
  frame$sex <- rep(c("f", "m"), length.out = nrow(frame))
  by_psu <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu) |>
    draw(n = data.frame(psu = 1:4, n = c(2, 3, 4, 5)))
  first <- execute(by_psu, areas, stages = 1, seed = 1)
  expect_identical(sort(first$psu), c(1L, 3L))
  listing <- frame[frame$psu %in% first$psu, ]
  expect_no_error(validate_frame(first, listing))
  resumed <- execute(first, listing, seed = 2)
  expect_identical(c(table(resumed$psu)), c("1" = 2L, "3" = 4L))
  named <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu) |>
    draw(n = c("1" = 2, "2" = 3, "3" = 4, "4" = 5))
  first_named <- execute(named, areas, stages = 1, seed = 1)
  resumed <- execute(first_named, listing, seed = 2)
  expect_identical(c(table(resumed$psu)), c("1" = 2L, "3" = 4L))

  # An entry under a selected parent is still judged.
  cells <- expand.grid(sex = c("f", "m"), psu = 1:4, stringsAsFactors = FALSE)
  cells$n <- 1
  by_cell <- function(take) {
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 2) |>
      add_stage() |>
      stratify_by(psu, sex) |>
      draw(n = take)
  }
  first <- execute(by_cell(cells), areas, stages = 1, seed = 1)
  expect_s3_class(execute(first, listing, seed = 2), "tbl_sample")
  typo <- rbind(cells, data.frame(sex = "x", psu = 3, n = 1))
  first <- execute(by_cell(typo), areas, stages = 1, seed = 1)
  expect_error(
    execute(first, listing, seed = 2),
    class = "samplyr_error_alloc_unknown_strata"
  )
  expect_error(
    validate_frame(first, listing),
    class = "samplyr_error_alloc_unknown_strata"
  )
})

test_that("a size keyed by a selected ancestor applies at every remaining stage", {
  # Resuming stages 2 and 3 together must accept what resuming them one call
  # at a time accepts.
  areas <- data.frame(psu = 1:4)
  frame <- expand.grid(person = 1:6, hh = 1:5, psu = 1:4)
  frame$sex <- rep(c("f", "m"), length.out = nrow(frame))
  takes <- data.frame(psu = 1:4, n = c(2, 3, 4, 5))
  by_psu <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu) |>
    draw(n = takes)
  first <- execute(by_psu, areas, stages = 1, seed = 1)
  expect_identical(sort(first$psu), c(1L, 3L))
  listing <- frame[frame$psu %in% first$psu, ]

  expect_no_error(validate_frame(first, listing, stages = 2:3))
  together <- execute(first, listing, stages = 2:3, seed = 2)
  expect_identical(c(table(together$psu)), c("1" = 4L, "3" = 8L))

  # Keyed by the PSU and by the household this same call selects.
  per_home <- expand.grid(hh = 1:5, psu = 1:4)
  per_home$n <- 1
  by_home <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu, hh) |>
    draw(n = per_home)
  first_home <- execute(by_home, areas, stages = 1, seed = 1)
  expect_no_error(validate_frame(first_home, listing, stages = 2:3))
  expect_identical(
    nrow(execute(first_home, listing, stages = 2:3, seed = 2)),
    4L
  )

  # An entry under a selected PSU is still judged at the lower stage.
  cells <- expand.grid(
    sex = c("f", "m", "x"),
    psu = 1:4,
    stringsAsFactors = FALSE
  )
  cells$n <- 1
  by_cell <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu, sex) |>
    draw(n = cells)
  first <- execute(by_cell, areas, stages = 1, seed = 1)
  expect_error(
    execute(first, listing, stages = 2:3, seed = 2),
    class = "samplyr_error_alloc_unknown_strata"
  )
  expect_error(
    validate_frame(first, listing, stages = 2:3),
    class = "samplyr_error_alloc_unknown_strata"
  )

  # Stage 1 run on the full hierarchy keeps every household column of the
  # selected PSUs, but no household has been selected yet.
  typo <- rbind(per_home, data.frame(hh = 99, psu = 1, n = 1))
  by_home_typo <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(psu, hh) |>
    draw(n = typo)
  expanded <- execute(by_home_typo, frame, stages = 1, seed = 1)
  expect_true("hh" %in% names(expanded))
  expect_error(
    execute(expanded, listing, stages = 2:3, seed = 2),
    class = "samplyr_error_alloc_unknown_strata"
  )
  expect_error(
    validate_frame(expanded, listing, stages = 2:3),
    class = "samplyr_error_alloc_unknown_strata"
  )
})

test_that("a named size that misses a stratum has the table form's class", {
  frame <- strata_frame()
  expect_error(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = c(A = 2, B = 3)) |>
      execute(frame, seed = 1),
    class = "samplyr_error_alloc_missing_coverage"
  )
  expect_error(
    sampling_design() |>
      stratify_by(st) |>
      draw(frac = c(A = 0.1)) |>
      execute(frame, seed = 1),
    class = "samplyr_error_alloc_missing_coverage"
  )
})

test_that("validate_frame() and execute() reject the same pools before the draw", {
  # Certainty units beyond the sample size: one stage, by stratum, stage 2.
  overflow <- list(
    one = list(
      sampling_design() |>
        draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50),
      data.frame(id = 1:3, size = c(100, 90, 80))
    ),
    strata = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50),
      data.frame(
        st = rep(c("a", "b"), each = 3),
        id = 1:6,
        size = c(100, 90, 80, 1, 2, 3)
      )
    ),
    stage_2 = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 4) |>
        add_stage() |>
        draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50),
      data.frame(
        ea = rep(1:4, each = 3),
        hh = 1:12,
        size = c(100, 90, 80, rep(1:3, 3))
      )
    )
  )
  for (name in names(overflow)) {
    case <- overflow[[name]]
    expect_error(
      validate_frame(case[[1]], case[[2]]),
      class = "samplyr_error_certainty_overflow",
      info = name
    )
    expect_error(
      execute(case[[1]], case[[2]], seed = 1),
      class = "samplyr_error_certainty_overflow",
      info = name
    )
  }

  # One EA whose households all have size 0, drawn on some seeds only: the
  # error no longer depends on the seed.
  frame <- data.frame(
    ea = rep(1:10, each = 5),
    hh = 1:50,
    size = c(rep(0, 5), (6:50 %% 4) + 1)
  )
  design <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2, method = "pps_brewer", mos = size)
  expect_error(
    validate_frame(design, frame),
    class = "samplyr_error_mos_zero_sum"
  )
  drawn_ea_1 <- logical(0)
  for (seed in 1:6) {
    first <- execute(design, frame, stages = 1, seed = seed)
    drawn_ea_1 <- c(drawn_ea_1, 1 %in% first$ea)
    expect_error(
      execute(design, frame, seed = seed),
      class = "samplyr_error_mos_zero_sum",
      info = seed
    )
  }
  expect_true(any(drawn_ea_1) && !all(drawn_ea_1))
})

test_that("on_capped = 'error' at the sampled stage of a certainty plan names the plan", {
  plan <- certainty_plan_fixture()
  err <- expect_error(
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(psu_id) |>
      draw(n = plan, method = "pps_systematic", mos = N) |>
      add_stage() |>
      draw(n = plan, on_capped = "error"),
    class = "samplyr_error_draw_argument"
  )
  expect_match(conditionMessage(err), "certainty plan", fixed = TRUE)
  expect_no_match(conditionMessage(err), "frac", fixed = TRUE)
})

test_that("validate_frame() counts the columns a grouped issue names", {
  design <- sampling_design() |>
    stratify_by(region, zone) |>
    cluster_by(ea) |>
    draw(n = 1)
  frame <- data.frame(
    region = c(NA, "a", "b"),
    zone = c("x", NA, "y"),
    ea = 1:3
  )
  err <- tryCatch(validate_frame(design, frame), error = identity)
  expect_s3_class(err, "samplyr_error_frame_invalid")
  expect_match(
    conditionMessage(err),
    "stratification variables `region` and `zone` contain NA values"
  )

  frame$region <- c("a", "a", "b")
  frame$zone <- c("x", "x", "y")
  expect_no_error(validate_frame(design, frame))

  frame$ea[1] <- NA
  err <- tryCatch(validate_frame(design, frame), error = identity)
  expect_match(
    conditionMessage(err),
    "Stage 1: cluster variable `ea` contains NA values"
  )
})
