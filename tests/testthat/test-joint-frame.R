## joint_expectation() from the frame reproduces the executed selection

# The frame path recomputes each pool from the frame, under `control` and the
# executed certainty remainder. The digest path reads what execute() recorded,
# so under frame_digest = "full" the two agree exactly.

joint_frame_fixture <- function() {
  set.seed(7)
  frame <- data.frame(
    psu = rep(1:12, each = 2),
    st = rep(c("a", "b"), each = 12)
  )
  frame$id <- seq_len(nrow(frame))
  frame$size <- round(stats::runif(nrow(frame), 1, 10), 1)
  frame$key <- sample(nrow(frame))
  frame$csize <- stats::ave(frame$size, frame$psu, FUN = function(x) x[1])
  frame$ckey <- stats::ave(frame$key, frame$psu, FUN = function(x) x[1])
  frame
}

# `control` is injected as one expression (NULL for none), so every spelling
# is tested, including the desc() and serp() markers.
joint_designs <- function(method, control, structure) {
  ctl <- control
  switch(
    structure,
    plain = sampling_design() |>
      draw(n = 6, method = method, mos = size, control = !!ctl),
    stratified = sampling_design() |>
      stratify_by(st) |>
      draw(n = 3, method = method, mos = size, control = !!ctl),
    cluster = sampling_design() |>
      cluster_by(psu) |>
      draw(n = 4, method = method, mos = csize, control = !!ctl),
    stage_two = sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 6) |>
      add_stage() |>
      draw(n = 1, method = method, mos = size, control = !!ctl),
    certainty = sampling_design() |>
      draw(
        n = 6,
        method = method,
        mos = size,
        control = !!ctl,
        certainty_size = 9
      )
  )
}

joint_gap <- function(design, frame) {
  sample <- execute(design, frame, seed = 3, frame_digest = "full")
  from_frame <- joint_expectation(sample, frame)
  from_digest <- joint_expectation(sample)
  stages <- which(!vapply(from_frame, is.null, logical(1)))
  expect_gt(length(stages), 0L)
  max(vapply(
    stages,
    function(k) {
      max(abs(from_frame[[k]] - from_digest[[k]]))
    },
    numeric(1)
  ))
}

test_that("the frame path equals the digest path under every control", {
  skip_if_slow()
  frame <- joint_frame_fixture()
  controls <- list(
    none = NULL,
    key = quote(key),
    desc = quote(desc(size)),
    serp = quote(serp(st, key))
  )
  structures <- c("plain", "stratified", "cluster", "stage_two", "certainty")
  # Order-dependent methods, where the order is the design.
  for (method in c("pps_systematic", "pps_chromy", "pps_systematic_mr")) {
    for (ctl in names(controls)) {
      for (structure in structures) {
        if (structure == "certainty" && method != "pps_systematic") {
          next
        }
        ctl_use <- controls[[ctl]]
        if (structure == "cluster" && ctl != "none") {
          ctl_use <- quote(ckey)
        }
        gap <- joint_gap(joint_designs(method, ctl_use, structure), frame)
        expect_lt(gap, 1e-12, label = paste(method, ctl, structure))
      }
    }
  }
  # Order-free methods, whose matrix must not change with `control`.
  for (method in c("pps_brewer", "pps_sampford", "pps_cps")) {
    for (structure in structures) {
      ctl_use <- if (structure == "cluster") quote(ckey) else controls$key
      gap <- joint_gap(joint_designs(method, ctl_use, structure), frame)
      expect_lt(gap, 1e-12, label = paste(method, structure))
    }
  }
})

test_that("a controlled pps_systematic matrix is the sorted order's", {
  skip_if_not_installed("sampling")
  frame <- joint_frame_fixture()
  design <- sampling_design() |>
    draw(n = 6, method = "pps_systematic", mos = size, control = key)
  sample <- execute(design, frame, seed = 3)
  jip <- joint_expectation(sample, frame)[[1]]

  # Systematic PPS on the frame sorted by `key`, computed by `sampling`.
  sorted <- frame[order(frame$key), ]
  pik <- sampling::inclusionprobabilities(sorted$size, 6)
  oracle <- sampling::UPsystematicpi2(pik)
  pos <- match(sample$id, sorted$id)
  expect_equal(jip, oracle[pos, pos], ignore_attr = TRUE, tolerance = 1e-12)

  # The unsorted frame gives a different matrix.
  unsorted <- sampling::UPsystematicpi2(
    sampling::inclusionprobabilities(frame$size, 6)
  )
  at <- match(sample$id, frame$id)
  expect_gt(max(abs(jip - unsorted[at, at])), 0.1)
})

test_that("a random-size certainty remainder has the executed probabilities", {
  set.seed(2)
  frame <- data.frame(
    id = 1:100,
    x = c(80, 60, stats::rgamma(98, 2, scale = 3) + 1),
    st = rep(c("a", "b"), 50)
  )
  designs <- list(
    frac_size = sampling_design() |>
      draw(frac = 0.1, method = "pps_poisson", mos = x, certainty_size = 50),
    frac_prop = sampling_design() |>
      draw(frac = 0.137, method = "pps_poisson", mos = x, certainty_prop = 0.1),
    n_size = sampling_design() |>
      draw(n = 10, method = "pps_poisson", mos = x, certainty_size = 50),
    strat_named_frac = sampling_design() |>
      stratify_by(st) |>
      draw(
        frac = c(a = 0.1, b = 0.15),
        method = "pps_poisson",
        mos = x,
        certainty_size = 50
      ),
    natural = sampling_design() |>
      draw(frac = 0.1, method = "pps_poisson", mos = x)
  )
  for (nm in names(designs)) {
    sample <- execute(designs[[nm]], frame, seed = 3)
    jip <- joint_expectation(sample, frame)[[1]]
    expect_equal(diag(jip), 1 / sample$.weight, info = nm)
  }
})

test_that("a pool whose certainty units were taken is never empty", {
  frame <- data.frame(id = 1:3, x = c(100, 0.01, 0.01))
  design <- sampling_design() |>
    draw(
      frac = 0.4,
      method = "pps_poisson",
      mos = x,
      certainty_size = 50
    )
  sizes <- vapply(
    1:20,
    function(seed) {
      nrow(execute(design, frame, seed = seed))
    },
    integer(1)
  )
  expect_true(all(sizes >= 1L))
  # The certainty unit is in every sample, at weight one.
  expect_true(all(vapply(
    1:20,
    function(seed) {
      s <- execute(design, frame, seed = seed)
      1L %in% s$id && s$.weight[s$id == 1L] == 1
    },
    logical(1)
  )))

  # Without a certainty unit an empty realization is still reported.
  no_certainty <- sampling_design() |>
    draw(frac = 0.01, method = "pps_poisson", mos = x)
  expect_error(
    for (seed in 1:50) {
      execute(no_certainty, frame, seed = seed)
    },
    "zero selections",
    class = "samplyr_error_empty_selection"
  )
})

test_that("an empty realization keeps one NULL entry per stage", {
  frame <- data.frame(id = 1:5, mos = 1:5)
  empty <- sampling_design() |>
    draw(
      frac = 0.001,
      method = "pps_poisson",
      mos = mos,
      on_empty = "silent"
    ) |>
    execute(frame, seed = 1, frame_digest = "full")
  expect_identical(nrow(empty), 0L)
  expect_identical(joint_expectation(empty, frame), list(stage_1 = NULL))
  expect_identical(joint_expectation(empty), list(stage_1 = NULL))

  frame2 <- data.frame(
    psu = rep(1:10, each = 5),
    id = 1:50,
    size = rep(1:10, each = 5),
    m = 1:50
  )
  empty2 <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(frac = 1e-6, method = "pps_poisson", mos = m, on_empty = "silent") |>
    execute(frame2, seed = 2)
  expect_identical(nrow(empty2), 0L)
  expect_identical(
    joint_expectation(empty2, frame2),
    list(stage_1 = NULL, stage_2 = NULL)
  )
})

test_that("edits to the sample after execution leave the matrix unchanged", {
  frame <- data.frame(id = 1:30, mos = 1:30, y = 1:30)
  sample <- sampling_design() |>
    draw(n = 10, method = "pps_sampford", mos = mos) |>
    execute(frame, seed = 3)
  reference <- joint_expectation(sample, frame)[[1]]

  edited <- sample
  edited$y <- -edited$y
  expect_identical(joint_expectation(edited, frame)[[1]], reference)
  one <- sample
  one$y[1] <- 0
  expect_identical(joint_expectation(one, frame)[[1]], reference)
  # A column of the same name added on both sides with other values.
  added <- sample
  added$z <- 1
  frame_z <- frame
  frame_z$z <- 2
  expect_identical(joint_expectation(added, frame_z)[[1]], reference)

  # Reordered and edited: the same matrix in the new row order.
  turned <- dplyr::arrange(dplyr::mutate(sample, y = 2 * y), dplyr::desc(id))
  back <- order(-sample$id)
  expect_equal(
    unname(joint_expectation(turned, frame)[[1]]),
    unname(reference[back, back])
  )
})

test_that("a user column whose name starts with a dot can be the key", {
  frame <- data.frame(.id = 1:12, .size = 1:12)
  s <- sampling_design() |>
    draw(n = 4, method = "pps_multinomial", mos = .size) |>
    execute(frame, seed = 1, frame_digest = "full")
  # Oracle: multinomial expected hits, n (n - 1) p_i p_j and
  # n p_i (1 - p_i) + (n p_i)^2 on the diagonal.
  p <- s$.size / sum(frame$.size)
  target <- 4 * 3 * outer(p, p)
  diag(target) <- 4 * p * (1 - p) + (4 * p)^2
  expect_equal(unname(joint_expectation(s, frame)[[1]]), target)
  for (method in c("pps_brewer", "pps_systematic_mr")) {
    s <- sampling_design() |>
      draw(n = 4, method = method, mos = .size) |>
      execute(frame, seed = 1, frame_digest = "full")
    expect_equal(
      joint_expectation(s, frame),
      joint_expectation(s),
      info = method
    )
  }

  # Without the dotted id, the other column has repeated values.
  frame <- data.frame(.id = 1:12, size = rep(1:3, 4))
  s <- sampling_design() |>
    draw(n = 4, method = "pps_sampford", mos = size) |>
    execute(frame, seed = 2, frame_digest = "full")
  reference <- joint_expectation(s)[[1]]
  expect_equal(joint_expectation(s, frame)[[1]], reference)
  # An edited dotted column is a change, and units match on the others.
  edited <- s
  edited$.id <- edited$.id + 100L
  expect_identical(samplyr:::sample_changed_columns(edited), ".id")
  expect_error(
    joint_expectation(edited, frame),
    class = "samplyr_error_joint_frame_key"
  )
})

test_that("dropping unused levels of a factor id keeps the matrix", {
  # The factor id is the only column that distinguishes the frame rows.
  frame <- data.frame(
    id = factor(sprintf("u%02d", 1:40)),
    y = 1,
    size = rep(1:4, 10)
  )
  sample <- sampling_design() |>
    draw(n = 8, method = "pps_sampford", mos = size) |>
    execute(frame, seed = 1)
  reference <- joint_expectation(sample, frame)[[1]]

  dropped <- droplevels(sample)
  expect_length(levels(dropped$id), 8L)
  expect_identical(samplyr:::sample_changed_columns(dropped), character(0))
  expect_identical(joint_expectation(dropped, frame)[[1]], reference)

  # A changed label is still a change.
  relabeled <- dropped
  levels(relabeled$id)[1] <- "u99"
  expect_identical(samplyr:::sample_changed_columns(relabeled), "id")
})

test_that("a sampled unit without a matching frame row stops with an error, and is not dropped", {
  frame <- data.frame(id = 1:30, mos = 1:30, y = 1:30)
  sample <- sampling_design() |>
    draw(n = 10, method = "pps_sampford", mos = mos) |>
    execute(frame, seed = 3)
  # The frame changed outside the design's columns, which the fingerprint
  # does not cover, so the sample's rows no longer match it.
  changed <- frame
  changed$y <- -changed$y
  expect_error(
    joint_expectation(sample, changed),
    class = "samplyr_error_joint_frame_key"
  )
  changed$y[] <- frame$y
  changed$y[sample$id[1]] <- 0
  expect_error(
    joint_expectation(sample, changed),
    "1 sampled unit has no matching row",
    class = "samplyr_error_joint_frame_key"
  )
})

## The frame must be the one the sample was drawn from

# One case per reason a frame can differ. The fingerprint recorded at
# execution covers the design's columns in row order, so a reordered or
# retyped frame differs from it as well as a changed one does.

joint_check_fixture <- function() {
  set.seed(7)
  frame <- data.frame(
    psu = rep(1:12, each = 2),
    st = rep(c("a", "b"), each = 12)
  )
  frame$id <- seq_len(nrow(frame))
  frame$size <- round(stats::runif(nrow(frame), 1, 10), 1)
  frame$key <- sample(nrow(frame))
  frame
}

test_that("a frame equal in content to the executed one is accepted", {
  frame <- joint_check_fixture()
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_brewer", mos = size)
  sample <- execute(design, frame, seed = 3)
  reference <- joint_expectation(sample, frame)

  set.seed(1)
  variants <- list(
    extra_column = transform(frame, note = "x"),
    reordered = frame[sample(nrow(frame)), ],
    retyped = transform(frame, id = as.double(id), st = factor(st))
  )
  for (nm in names(variants)) {
    expect_silent(got <- joint_expectation(sample, variants[[nm]]))
    expect_equal(got, reference, info = nm)
  }
})

test_that("a changed or resized frame is refused", {
  frame <- joint_check_fixture()
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_brewer", mos = size)
  sample <- execute(design, frame, seed = 3)

  corrected <- frame
  corrected$size[5] <- corrected$size[5] + 3
  err <- expect_error(
    joint_expectation(sample, corrected),
    class = "samplyr_error_joint_frame_mismatch"
  )
  expect_match(conditionMessage(err), "first-order values differ")

  larger <- rbind(frame, transform(frame[1, ], id = 99L))
  err <- expect_error(
    joint_expectation(sample, larger),
    class = "samplyr_error_joint_frame_mismatch"
  )
  expect_match(conditionMessage(err), "25 rows")

  expect_error(
    joint_expectation(sample, frame[, setdiff(names(frame), "size")]),
    class = "samplyr_error_joint_frame_mismatch"
  )
})

test_that("an order-dependent method stops with an error on any reordering", {
  frame <- joint_check_fixture()
  set.seed(1)
  reordered <- frame[sample(nrow(frame)), ]
  designs <- list(
    no_control = sampling_design() |>
      draw(n = 6, method = "pps_systematic", mos = size),
    with_control = sampling_design() |>
      draw(n = 6, method = "pps_systematic", mos = size, control = key)
  )
  for (nm in names(designs)) {
    sample <- execute(designs[[nm]], frame, seed = 3)
    expect_silent(joint_expectation(sample, frame))
    err <- expect_error(
      joint_expectation(sample, reordered),
      class = "samplyr_error_joint_frame_mismatch"
    )
    expect_match(conditionMessage(err), "order-dependent", info = nm)
  }
})

test_that("a sample without a digest is computed but not checked", {
  frame <- joint_check_fixture()
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_brewer", mos = size)
  sample <- execute(design, frame, seed = 3, frame_digest = "none")
  expect_warning(
    got <- joint_expectation(sample, frame),
    class = "samplyr_warning_joint_frame_unverified"
  )
  expect_equal(
    got,
    joint_expectation(execute(design, frame, seed = 3), frame)
  )
})

test_that("both routes order units by first appearance when pools interleave", {
  # Two strata inside each PSU, and rows shuffled, so the sampled blocks of
  # one (PSU, stratum) pool are not contiguous in the sample.
  frame <- expand.grid(
    hh = 1:3,
    blk = 1:6,
    psu = 1:3,
    st = c("a", "b"),
    stringsAsFactors = FALSE
  )
  frame$m1 <- frame$psu + 2 + (frame$st == "b")
  frame$m2 <- (frame$blk * 3 + frame$psu) %% 5 + 1
  frame$s2 <- ifelse(frame$blk <= 3, "x", "y")
  frame <- frame[
    c(
      37L,
      5L,
      90L,
      61L,
      12L,
      100L,
      1L,
      74L,
      49L,
      28L,
      setdiff(
        seq_len(nrow(frame)),
        c(37L, 5L, 90L, 61L, 12L, 100L, 1L, 74L, 49L, 28L)
      )
    ),
  ]
  frame <- frame[order(frame$blk %% 2, decreasing = TRUE), ]
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_brewer", mos = m1) |>
    add_stage() |>
    stratify_by(s2) |>
    cluster_by(blk) |>
    draw(n = 2, method = "pps_cps", mos = m2)
  s <- suppressMessages(
    execute(design, frame, seed = 3, frame_digest = "full"),
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_singleton_pool"
    )
  )

  units <- as.data.frame(s)
  units <- units[!duplicated(units[c("st", "psu", "blk")]), ]
  pool <- paste(units$st, units$psu, units$s2)
  expect_true(anyDuplicated(rle(pool)$values) > 0L)

  from_frame <- joint_expectation(s, frame)$stage_2
  from_digest <- joint_expectation(s)$stage_2
  expect_equal(from_frame, from_digest)

  # An independent reference built with sondage, pool by pool.
  blocks <- unique(frame[c("st", "psu", "s2", "blk", "m2")])
  expected <- outer(1 / units$.weight_2, 1 / units$.weight_2)
  for (key in unique(pool)) {
    pool_units <- blocks[paste(blocks$st, blocks$psu, blocks$s2) == key, ]
    pik <- sondage::inclusion_prob(pool_units$m2, 2)
    joint <- sondage::joint_inclusion_prob(
      sondage::unequal_prob_wor(pik, method = "cps")
    )
    rows <- which(pool == key)
    at <- match(units$blk[rows], pool_units$blk)
    expected[rows, rows] <- joint[at, at]
  }
  expect_equal(unname(diag(from_frame)), 1 / units$.weight_2)
  expect_equal(unname(from_frame), expected)
})

test_that("survey pairs a stage-1 matrix with the right rows", {
  skip_if_not_installed("survey")
  # One row per PSU, strata interleaved in the frame and so in the sample.
  psus <- data.frame(
    st = rep(c("a", "b", "c"), times = 6),
    psu = 1:18,
    mos = c(4, 9, 2, 7, 3, 8, 6, 1, 5, 9, 4, 7, 2, 6, 8, 3, 5, 1)
  )
  psus$y <- psus$mos * 10 + psus$psu
  s <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_cps", mos = mos) |>
    execute(psus, seed = 4)
  rows <- as.data.frame(s)
  expect_true(anyDuplicated(rle(rows$st)$values) > 0L)

  jip <- joint_expectation(s, psus)[[1]]
  pik <- 1 / rows$.weight
  expect_equal(unname(diag(jip)), pik)

  # Each row paired with its own matrix row under YG (default) and HT.
  y_pik <- rows$y / pik
  dcheck <- (jip - outer(pik, pik)) / jip
  diag(dcheck) <- 1 - pik
  v_ht <- as.numeric(t(y_pik) %*% dcheck %*% y_pik)
  v_yg <- v_ht - sum(dcheck %*% (y_pik * y_pik))
  svy_yg <- as_svydesign(s, pps = survey::ppsmat(jip))
  svy_ht <- as_svydesign(s, pps = survey::ppsmat(jip), variance = "HT")
  expect_identical(svy_yg$variance, "YG")
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, svy_yg))), v_yg)
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, svy_ht))), v_ht)
})

test_that("key columns named like internal counters are matched as keys", {
  frame <- data.frame(.joint_rank = 1:10, mos = 1:10)
  s <- sampling_design() |>
    cluster_by(.joint_rank) |>
    draw(n = 3, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 2, frame_digest = "full")
  expect_identical(s$.joint_rank, c(5L, 6L, 8L))
  from_frame <- joint_expectation(s, frame)[[1]]
  expect_equal(unname(diag(from_frame)), 1 / s$.weight)
  expect_equal(from_frame, joint_expectation(s)[[1]])

  # Two key columns use the joined path, which numbers rows internally.
  for (name in c(".sample_row", ".frame_row", ".joint_rank")) {
    frame <- expand.grid(k = 1:6, psu = 1:4)
    frame[[name]] <- c(5L, 2L, 6L, 1L, 4L, 3L)[frame$k]
    frame$m1 <- frame$psu + 1
    frame$m2 <- frame$k
    design <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 2, method = "pps_brewer", mos = m1) |>
      add_stage()
    design <- do.call(cluster_by, list(design, as.name(name))) |>
      draw(n = 3, method = "pps_brewer", mos = m2)
    s <- execute(design, frame, seed = 2, frame_digest = "full")
    units <- as.data.frame(s)
    units <- units[!duplicated(units[c("psu", name)]), ]
    from_frame <- joint_expectation(s, frame)[[2]]
    expect_equal(unname(diag(from_frame)), 1 / units$.weight_2, label = name)
    expect_equal(from_frame, joint_expectation(s)[[2]], label = name)
  }
})

# Phase 2 draws one unit systematically inside each PSU phase 1 drew by
# CPS. joint_expectation() computes stage 1 only, yet a reordered frame
# was an error for the systematic stage 2 it never reads.
test_that("only a stage given a matrix makes the row order matter", {
  skip_if_slow()
  frame <- data.frame(
    psu = rep(1:6, each = 5),
    mos = rep(10 * (1:6), each = 5),
    y = (1:30) %% 7
  )
  composed <- function(method1, frame, within = "systematic") {
    first <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3, method = method1, mos = mos) |>
      add_stage() |>
      draw(n = 4)
    phase1 <- execute(first, frame, seed = 1)
    suppressMessages(
      execute(
        sampling_design() |> stratify_by(psu) |> draw(n = 1, method = within),
        phase1,
        seed = 2
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  reversed <- frame[rev(seq_len(nrow(frame))), ]
  s <- composed("pps_cps", frame)
  reference <- joint_expectation(s)
  got <- joint_expectation(s, frame = reversed)
  expect_equal(got$stage_1, reference$stage_1)
  expect_null(got$stage_2)
  expect_equal(
    joint_expectation(s, frame = reversed, stages = 1)$stage_1,
    reference$stage_1
  )

  # The other checks are unchanged: a changed probability and a missing row.
  changed <- reversed
  changed$mos[changed$psu == 2] <- 25
  err <- expect_error(
    joint_expectation(s, frame = changed),
    class = "samplyr_error_joint_frame_mismatch"
  )
  expect_match(conditionMessage(err), "differ")
  expect_error(
    joint_expectation(s, frame = reversed[-1, ]),
    class = "samplyr_error_joint_frame_mismatch"
  )

  # A stage given a matrix by an order-dependent method is still an error on a
  # reordered frame: systematic PPS, and a registered method.
  s <- composed("pps_systematic", frame)
  err <- expect_error(
    joint_expectation(s, frame = reversed),
    class = "samplyr_error_joint_frame_mismatch"
  )
  expect_match(conditionMessage(err), "order-dependent")
  on.exit(sondage::unregister_method("frame_order_wor"), add = TRUE)
  sondage::register_method(
    "frame_order_wor",
    "wor",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      order(pik, decreasing = TRUE)[seq_len(n)]
    },
    joint_fn = function(pik, sample_idx = NULL, ...) {
      if (!is.null(sample_idx)) {
        pik <- pik[sample_idx]
      }
      joint <- outer(pik, pik)
      diag(joint) <- pik
      joint
    },
    probabilities = "exact"
  )
  s <- composed("pps_frame_order_wor", frame)
  err <- expect_error(
    joint_expectation(s, frame = reversed),
    class = "samplyr_error_joint_frame_mismatch"
  )
  expect_match(conditionMessage(err), "order-dependent")
})

test_that("a rare unit's probability is checked relative to its size", {
  # Oracle: closed form, Poisson PPS gives 2 * size / sum(size), capped at
  # one, so unit 1 has 2e-10 / (101 + 1e-10) and unit 2 has one.
  frame <- data.frame(
    id = 1:3,
    size = c(1e-10, 100, 1),
    u = c(1e-15, 0.5, 0.99)
  )
  design <- sampling_design() |>
    draw(n = 2, method = "pps_poisson", mos = size, prn = u)
  quiet <- function(expr) {
    suppressWarnings(
      expr,
      classes = c(
        "samplyr_warning_joint_frame_unverified",
        "samplyr_warning_poisson_shortfall"
      )
    )
  }
  sample <- quiet(execute(design, frame, seed = 1, frame_digest = "none"))
  expect_identical(sample$id, 1:2)
  expect_equal(1 / sample$.weight, c(2e-10 / (101 + 1e-10), 1))
  expect_no_error(quiet(joint_expectation(sample, frame = frame)))
  # A larger unit 3, never sampled, lowers unit 1's probability by a third.
  changed <- transform(frame, size = c(1e-10, 100, 50))
  expect_error(
    quiet(joint_expectation(sample, frame = changed)),
    class = "samplyr_error_joint_frame_mismatch"
  )
})

test_that("joint_expectation returns list of correct length", {
  jip <- joint_expectation(fix_multistage, test_frame)
  expect_type(jip, "list")
  expect_length(jip, 2)
  # Stage 1 is PPS, so a matrix. Stage 2 is SRS, so NULL.
  expect_true(is.matrix(jip[[1]]))
  expect_null(jip[[2]])
})

test_that("joint_expectation stage argument filters correctly", {
  jip <- joint_expectation(fix_multistage, test_frame, stages = 1)
  expect_length(jip, 2)
  expect_true(is.matrix(jip[[1]]))
  expect_null(jip[[2]])
})

test_that("joint_expectation matrix is square and symmetric", {
  jip <- joint_expectation(fix_pps_brewer, test_frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)
})

test_that("joint_expectation diagonal equals marginal pik", {
  jip <- joint_expectation(fix_pps_brewer, test_frame)
  mat <- jip[[1]]

  pik_from_weights <- 1 / fix_pps_brewer$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)
})

test_that("joint_expectation errors on invalid stage", {
  expect_error(
    joint_expectation(fix_srs, test_frame, stages = 2),
    "Not executed stages: 2",
    class = "samplyr_error_stage_selector"
  )
})

test_that("joint_expectation requires integer stage values", {
  expect_error(
    joint_expectation(fix_srs, test_frame, stages = 1.5),
    "whole, finite stage numbers",
    class = "samplyr_error_stage_selector"
  )
})

test_that("joint_expectation returns NULL for non-PPS stages", {
  jip <- joint_expectation(fix_srs, test_frame)
  expect_null(jip[[1]])
})

test_that("joint_expectation works with ppsmat for survey export", {
  skip_if_not_installed("survey")

  jip <- joint_expectation(fix_pps_brewer, test_frame)
  svy <- as_svydesign(fix_pps_brewer, pps = survey::ppsmat(jip[[1]]))
  # ppsmat designs return "pps"/"survey.design", not "survey.design2"
  expect_s3_class(svy, "survey.design")
})

test_that("systematic PPS ppsmat export warns about unseen pair probabilities", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = seq_len(80),
    mos = 1 + seq_len(80) %% 9
  )
  sample <- sampling_design() |>
    draw(n = 12, method = "pps_systematic", mos = mos) |>
    execute(frame, seed = 42)
  joint <- joint_expectation(sample, frame)

  expect_warning(
    as_svydesign(sample, pps = survey::ppsmat(joint[[1L]])),
    class = "samplyr_warning_systematic_ppsmat"
  )
  # A supplied matrix is not the systematic-variance warning's business.
  expect_warning(
    as_svydesign(sample, pps = "brewer"),
    class = "samplyr_warning_systematic_variance"
  )
  classes <- character()
  withCallingHandlers(
    as_svydesign(sample, pps = survey::ppsmat(joint[[1L]])),
    warning = function(w) {
      classes <<- c(classes, class(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true("samplyr_warning_systematic_ppsmat" %in% classes)
  expect_false("samplyr_warning_systematic_variance" %in% classes)
})

test_that("joint_expectation works with proportional allocation", {
  jip <- joint_expectation(fix_strat_pps, test_frame, stages = 1)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  sample_df <- as.data.frame(fix_strat_pps)
  sample_clusters <- sample_df |>
    dplyr::distinct(cluster, .keep_all = TRUE)
  pik_from_weights <- 1 / sample_clusters$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)
})

test_that("joint_expectation works with stage vector", {
  jip <- joint_expectation(fix_multistage, test_frame, stages = c(1, 2))
  expect_length(jip, 2)
  expect_true(is.matrix(jip[[1]]))
  expect_null(jip[[2]])
})

test_that("joint_expectation works with stratified pps_poisson and named frac", {
  levels_s <- levels(test_frame$stratum)
  frac_vec <- setNames(rep(0.15, length(levels_s)), levels_s)

  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = frac_vec, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 42)

  jip <- joint_expectation(sample, test_frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)
  pik_from_weights <- 1 / sample$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)
})

test_that("joint_expectation works with frac data frame", {
  frac_df <- data.frame(
    stratum = levels(test_frame$stratum),
    frac = c(0.18, 0.12, 0.18, 0.12)
  )

  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = frac_df, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 42)

  jip <- joint_expectation(sample, test_frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)

  pik_from_weights <- 1 / sample$.weight_1
  expect_equal(sort(diag(mat)), sort(pik_from_weights), tolerance = 1e-6)
})

test_that("joint_expectation decomposes certainty units correctly", {
  frame <- data.frame(
    id = paste0("u", 1:10),
    size = c(5000, rep(20, 9))
  )

  sample <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = size, certainty_size = 1000) |>
    execute(frame, seed = 42)

  jip <- joint_expectation(sample, frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)

  pik_from_weights <- 1 / sample$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)

  cert_rows <- which(sample$.certainty_1)
  if (length(cert_rows) > 0) {
    expect_equal(
      diag(mat)[cert_rows],
      rep(1, length(cert_rows)),
      tolerance = 1e-10
    )
    # Off-diagonal: certainty x non-certainty = pi_j
    non_cert_rows <- setdiff(seq_len(nrow(mat)), cert_rows)
    if (length(non_cert_rows) > 0) {
      for (ci in cert_rows) {
        expect_equal(
          mat[ci, non_cert_rows],
          pik_from_weights[non_cert_rows],
          tolerance = 1e-6
        )
      }
    }
  }
})

test_that("joint_expectation honors explicit certainty thresholds", {
  frame <- data.frame(
    id = 1:100,
    size = 1:100
  )

  sample <- sampling_design() |>
    draw(n = 20, method = "pps_brewer", mos = size, certainty_size = 95) |>
    execute(frame, seed = 1)

  expect_true(any(sample$.certainty_1))

  jip <- joint_expectation(sample, frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), nrow(sample))
  expect_equal(mat, t(mat), tolerance = 1e-10)

  pik_from_weights <- 1 / sample$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-8)
  expect_equal(diag(mat)[sample$.certainty_1], rep(1, sum(sample$.certainty_1)))
})

test_that("joint_expectation cross-stratum entries equal pi_i * pi_j", {
  jip <- joint_expectation(fix_strat_pps, test_frame)
  mat <- jip[[1]]

  # Cross-stratum entries are pi_i * pi_j, not 0.
  expect_true(all(mat > 0))

  pi_vec <- diag(mat)
  expected_cross <- outer(pi_vec, pi_vec)
  sample_clusters <- as.data.frame(fix_strat_pps) |>
    dplyr::distinct(cluster, stratum)
  strata <- sample_clusters$stratum
  for (i in seq_along(strata)) {
    for (j in seq_along(strata)) {
      if (strata[i] != strata[j]) {
        expect_equal(
          mat[i, j],
          expected_cross[i, j],
          tolerance = 1e-12,
          info = paste("Cross-stratum entry [", i, ",", j, "]")
        )
      }
    }
  }
})

test_that("joint_expectation matrix matches sample PSU ordering", {
  jip <- joint_expectation(fix_strat_pps, test_frame)
  mat <- jip[[1]]

  sample_clusters <- as.data.frame(fix_strat_pps) |>
    dplyr::distinct(cluster, .keep_all = TRUE)
  pik_from_weights <- 1 / sample_clusters$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)
})

test_that("joint_expectation with ppsmat gives valid SE for stratified PPS", {
  skip_if_not_installed("survey")

  # ppsmat needs one matrix row per sample row, so the PPS is unclustered.
  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5, method = "pps_brewer", mos = mos) |>
    execute(test_frame, seed = 2025)

  jip <- joint_expectation(sample, test_frame)

  svy_exact <- as_svydesign(sample, pps = survey::ppsmat(jip[[1]]))
  svy_brewer <- as_svydesign(sample)

  est_exact <- survey::svymean(~mos, svy_exact)
  est_brewer <- survey::svymean(~mos, svy_brewer)

  expect_false(any(is.nan(survey::SE(est_exact))))
  expect_equal(coef(est_exact), coef(est_brewer), tolerance = 1e-6)
  expect_equal(
    survey::SE(est_exact)[[1]],
    survey::SE(est_brewer)[[1]],
    tolerance = 1
  )
})

test_that("joint_expectation with certainty works in stratified design", {
  cert_frame <- test_frame
  cert_frame$mos[cert_frame$cluster == "cl01"] <- 5000L

  sample <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 1000) |>
    execute(cert_frame, seed = 42)

  jip <- joint_expectation(sample, cert_frame)
  mat <- jip[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)

  sample_clusters <- as.data.frame(sample) |>
    dplyr::distinct(cluster, .keep_all = TRUE)
  pik_from_weights <- 1 / sample_clusters$.weight_1
  expect_equal(diag(mat), pik_from_weights, tolerance = 1e-6)
})

test_that("joint_expectation works with pps_sps", {
  jip <- joint_expectation(fix_pps_sps, test_frame)
  jip_mat <- jip[[1]]

  expect_true(is.matrix(jip_mat))
  expect_equal(nrow(jip_mat), ncol(jip_mat))
  expect_equal(nrow(jip_mat), nrow(fix_pps_sps))
})

test_that("joint_expectation works with pps_pareto", {
  jip <- joint_expectation(fix_pps_pareto, test_frame)
  jip_mat <- jip[[1]]

  expect_true(is.matrix(jip_mat))
  expect_equal(nrow(jip_mat), ncol(jip_mat))
  expect_equal(nrow(jip_mat), nrow(fix_pps_pareto))
})

test_that("joint_expectation returns matrix for pps_multinomial", {
  je <- joint_expectation(fix_pps_multinomial, test_frame)
  mat <- je[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)
  n_unique <- dplyr::n_distinct(fix_pps_multinomial$id)
  expect_equal(nrow(mat), n_unique)
})

test_that("joint_expectation returns matrix for pps_chromy", {
  je <- joint_expectation(fix_pps_chromy, test_frame)
  mat <- je[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)
  n_unique <- dplyr::n_distinct(fix_pps_chromy$id)
  expect_equal(nrow(mat), n_unique)
})

test_that("joint_expectation accepts and validates Chromy nsim", {
  expect_no_error(
    je <- joint_expectation(fix_pps_chromy, test_frame, nsim = 25L)
  )
  expect_true(is.matrix(je[[1]]))

  for (bad in list(0, -1, 2.5, NA_real_, Inf, c(1, 2), "10")) {
    expect_error(
      joint_expectation(fix_pps_chromy, test_frame, nsim = bad),
      "single positive integer",
      class = "samplyr_error_joint_argument"
    )
  }
})

test_that("chromy joint expectations are exact and leave the random stream unchanged", {
  # sondage computes them in closed form (Chauvet 2021), so neither seed nor
  # nsim reaches them, and computing them draws nothing.
  set.seed(1)
  before <- .Random.seed
  a <- joint_expectation(fix_pps_chromy, test_frame)
  expect_identical(.Random.seed, before)

  expect_equal(joint_expectation(fix_pps_chromy, test_frame), a)

  # A later draw must be unaffected by whether a joint was computed first.
  set.seed(99)
  with_joint <- {
    invisible(joint_expectation(fix_pps_chromy, test_frame))
    stats::runif(3)
  }
  set.seed(99)
  expect_identical(stats::runif(3), with_joint)

  expect_equal(joint_expectation(fix_pps_chromy, test_frame, seed = 2L), a)
  expect_equal(joint_expectation(fix_pps_chromy, test_frame, nsim = 50L), a)

  # An analytic method draws nothing, so seed has no effect on it.
  expect_equal(
    joint_expectation(fix_pps_multinomial, test_frame, seed = 1L),
    joint_expectation(fix_pps_multinomial, test_frame, seed = 12345L)
  )
})

test_that("joint_expectation validates seed and stops with an error on it in activation mode", {
  for (bad in list(2.5, NA_integer_, Inf, c(1, 2), "10", numeric(0))) {
    expect_error(
      joint_expectation(fix_pps_chromy, test_frame, seed = bad),
      "single integer",
      class = "samplyr_error_joint_argument"
    )
  }
  # The error must name seed rather than report nsim, which was not given.
  err <- tryCatch(
    joint_expectation(fix_pps_chromy, period = c(1, 2), seed = 3L),
    error = function(e) e
  )
  expect_s3_class(err, "samplyr_error_joint_activation_arguments")
  expect_match(conditionMessage(err), "seed")
  expect_false(grepl("nsim", conditionMessage(err)))
})

test_that("joint_expectation for pps_multinomial diagonal matches E[n_i^2]", {
  frame <- data.frame(
    id = 1:20,
    size = c(50, 40, 30, rep(10, 17))
  )

  sample <- sampling_design() |>
    draw(n = 5, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 42)

  je <- joint_expectation(sample, frame)
  mat <- je[[1]]

  # The diagonal is E[n_i^2] = n * (n - 1) * p_i^2 + n * p_i, not E[n_i].
  mos_vals <- frame$size
  n <- 5
  p <- mos_vals / sum(mos_vals)
  eh_sq <- n * (n - 1) * p^2 + n * p

  unique_ids <- unique(sample$id)
  expect_equal(diag(mat), eh_sq[unique_ids], tolerance = 1e-10)
})

test_that("joint_expectation for pps_multinomial with n > N is not truncated", {
  frame <- data.frame(
    id = 1:5,
    mos = c(1, 2, 3, 4, 5)
  )
  n <- 10L

  sample <- sampling_design() |>
    draw(n = n, method = "pps_multinomial", mos = mos) |>
    execute(frame, seed = 1)

  je <- joint_expectation(sample, frame)
  mat <- je[[1]]

  p <- frame$mos / sum(frame$mos)
  eh_sq <- n * (n - 1) * p^2 + n * p

  unique_ids <- unique(sample$id)
  expect_equal(diag(mat), eh_sq[unique_ids], tolerance = 1e-10)
  expect_equal(sum(diag(mat)), sum(eh_sq[unique_ids]), tolerance = 1e-10)
})

test_that("joint_expectation for stratified pps_multinomial works", {
  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 5, method = "pps_multinomial", mos = mos) |>
    execute(test_frame, seed = 42)

  je <- joint_expectation(sample, test_frame)
  mat <- je[[1]]

  expect_true(is.matrix(mat))
  expect_equal(nrow(mat), ncol(mat))
  expect_equal(mat, t(mat), tolerance = 1e-10)
})

test_that("a frame column named .draw_ splits no pool below a stage drawn once", {
  # Below a without-replacement ancestor no hit column qualifies a pool, so a
  # user column of that empty name must change nothing.
  areas <- data.frame(ea = 1:4)
  households <- data.frame(
    ea = rep(1:4, each = 5L),
    hh = rep(1:5, 4L),
    mos = rep(1:5, 4L)
  )
  all_split <- households
  all_split$.draw_ <- all_split$hh
  some_split <- households
  some_split$.draw_ <- ifelse(some_split$ea == 2, 1L, some_split$hh)
  design <- sampling_design() |>
    add_stage(label = "Areas") |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage(label = "Households") |>
    cluster_by(hh) |>
    draw(n = 3, method = "pps_systematic", mos = mos)
  draw_with <- function(listing, digest = "full") {
    suppressMessages(execute(
      design,
      list(areas, listing),
      seed = 12,
      frame_digest = digest
    ))
  }
  base <- draw_with(households)
  split <- draw_with(all_split)
  expect_identical(split$hh, base$hh)
  expect_identical(split$.weight, base$.weight)

  from_frame <- function(s, listing) {
    joint_expectation(s, list(areas, listing), stages = 2)$stage_2
  }
  expect_equal(from_frame(split, all_split), from_frame(base, households))
  expect_equal(from_frame(base, households)[1, 2], 0.4)

  pools <- function(listing) {
    summary(draw_with(listing, "none"))$stages_summary[[2]]$realization$n_pools
  }
  expect_identical(pools(all_split), pools(households))
  expect_identical(pools(households), 3L)

  # The digest route matches its rows in any order.
  backwards <- function(s) dplyr::arrange(s, dplyr::desc(.sample_id))
  expect_equal(
    joint_expectation(backwards(draw_with(some_split)), stages = 2)$stage_2,
    joint_expectation(backwards(base), stages = 2)$stage_2
  )
})

## The solver of conditional Poisson sampling stops within a tolerance, so the
## diagonal it returns is the inclusion probabilities up to that tolerance. On
## this pool the gap was above the limit of the frame check, and the frame of
## the sample was rejected.

test_that("a conditional Poisson stage has its inclusion probabilities on the diagonal", {
  pool <- withr::with_seed(10627, {
    N <- sample(4:60, 1)
    n <- sample(2:min(N - 2, 20), 1)
    size <- exp(rnorm(N, 0, runif(1, 0.1, 1.2))) * 100
    list(n = n, frame = data.frame(id = seq_len(N), size = size))
  })
  frame <- pool$frame
  pik <- pool$n * frame$size / sum(frame$size)
  expect_lt(max(pik), 1)
  design <- sampling_design() |>
    draw(n = pool$n, method = "pps_cps", mos = size)
  for (seed in 1:5) {
    s <- execute(design, frame, seed = seed, frame_digest = "full")
    expect_no_error(with_frame <- joint_expectation(s, frame = frame)$stage_1)
    expect_equal(diag(with_frame), pik[s$id], tolerance = 1e-13)
    expect_equal(
      diag(joint_expectation(s)$stage_1),
      pik[s$id],
      tolerance = 1e-13
    )
  }
  # A frame with other sizes is still rejected.
  other <- frame
  other$size[s$id[1]] <- other$size[s$id[1]] * (1 + 1e-6)
  expect_error(
    joint_expectation(s, frame = other),
    class = "samplyr_error_joint_frame_mismatch"
  )
})
