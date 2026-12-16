## A sample drawn under another rule for its first-order values

## A sample recorded by another version of samplyr or sondage can have
## other probabilities when it is replayed or its frame is supplied. A value
## within rounding of one that became one crossed the certainty boundary
## inside the 1e-9 tolerance of the comparisons, so a receipt replayed to
## another sample without a warning, and the joint probabilities from the
## frame differed from those of the sample alone. The earlier rule is
## recreated here by drawing without rounding near-integer values.

drift_frame <- function() {
  # Six units and a sample size of five, four of them 5e-11 below 1.
  e <- 5e-11
  data.frame(
    id = 1:6,
    size = c(
      rep(1, 4),
      rep(
        (1 + 4 * e) /
          (2 * (1 - e)),
        2
      )
    ),
    y = c(3, 1, 4, 1, 5, 9)
  )
}

## Execute as a version that kept sondage's values would have
execute_unrounded <- function(design, frame, ...) {
  local_mocked_bindings(
    whole_chances_for = function(pik, method, call = NULL) pik
  )
  execute(design, frame, ...)
}

## T1. Replay

test_that("a replay that selects other units or other certainty units warns", {
  frame <- drift_frame()
  checked <- character(0)
  for (method in c("pps_cps", "pps_sampford", "pps_brewer")) {
    design <- sampling_design() |> draw(n = 5, method = method, mos = size)
    recorded <- execute_unrounded(
      design,
      frame,
      seed = 7,
      frame_digest = "full"
    )
    path <- withr::local_tempfile(fileext = ".json")
    suppressWarnings(
      write_design(recorded, path),
      classes = "samplyr_warning_no_fingerprint"
    )
    # Four units became certain, and under Sampford unit 6 took the place
    # of unit 5.
    expect_warning(
      suppressMessages(
        replay_design(read_design(path), frame),
        classes = "samplyr_message_certainty_selected"
      ),
      class = "samplyr_warning_replay_digest"
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("pps_cps", "pps_sampford", "pps_brewer"))
  # A summary digest keeps the selection.
  design <- sampling_design() |>
    draw(n = 5, method = "pps_sampford", mos = size)
  recorded <- execute_unrounded(design, frame, seed = 7)
  expect_identical(sort(recorded$id), 1:5)
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(
    write_design(recorded, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  expect_warning(
    replayed <- suppressMessages(
      replay_design(read_design(path), frame),
      classes = "samplyr_message_certainty_selected"
    ),
    class = "samplyr_warning_replay_digest"
  )
  expect_false(identical(sort(replayed$id), 1:5))
})

test_that("the digest comparison reads the selection and certainty exactly", {
  s <- suppressMessages(
    execute(
      sampling_design() |> draw(n = 5, method = "pps_cps", mos = size),
      drift_frame(),
      seed = 7,
      frame_digest = "full"
    ),
    classes = "samplyr_message_certainty_selected"
  )
  digest <- get_frame_digest(s)
  expect_no_warning(samplyr:::check_replay_digest(digest, digest))
  other <- digest
  sel <- other$stages[[1]]$selected
  sel$unit_id[nrow(sel)] <- setdiff(1:6, sel$unit_id)
  other$stages[[1]]$selected <- sel
  expect_warning(
    samplyr:::check_replay_digest(digest, other),
    "selected units",
    class = "samplyr_warning_replay_digest"
  )
  other <- digest
  other$stages[[1]]$units$is_certainty[5] <- TRUE
  expect_warning(
    samplyr:::check_replay_digest(digest, other),
    "certainty units",
    class = "samplyr_warning_replay_digest"
  )
  # The order the selection is listed in does not matter.
  other <- digest
  other$stages[[1]]$selected <- sel[rev(seq_len(nrow(sel))), ]
  other$stages[[1]]$selected$unit_id <- rev(digest$stages[[1]]$selected$unit_id)
  expect_no_warning(samplyr:::check_replay_digest(digest, other))
})

## T2. Joint probabilities from the frame

test_that("a frame that gives other probabilities than the draw used is an error", {
  frame <- drift_frame()
  checked <- character(0)
  for (method in c("pps_cps", "pps_sampford", "pps_brewer")) {
    s <- execute_unrounded(
      sampling_design() |> draw(n = 5, method = method, mos = size),
      frame,
      seed = 7,
      frame_digest = "full"
    )
    # The sample alone uses the probabilities it was drawn with.
    expect_no_error(joint_expectation(s))
    expect_error(
      joint_expectation(s, frame),
      class = "samplyr_error_joint_frame_mismatch",
      info = method
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("pps_cps", "pps_sampford", "pps_brewer"))
})

test_that("a frame that changes a whole number of expected hits is refused", {
  # Unit 1 has 2 - 5e-11 expected hits: one booked hit unrounded, two
  # under the current rule.
  frame <- data.frame(
    id = 1:5,
    size = c(2 - 5e-11, 0.75, 0.75, 0.5, 1 + 5e-11),
    y = 1:5
  )
  checked <- character(0)
  for (method in pmr_methods) {
    s <- execute_unrounded(
      sampling_design() |> draw(n = 5, method = method, mos = size),
      frame,
      seed = 1,
      frame_digest = "full"
    )
    expect_error(
      joint_expectation(s, frame),
      class = "samplyr_error_joint_frame_mismatch",
      info = method
    )
    current <- execute(
      sampling_design() |> draw(n = 5, method = method, mos = size),
      frame,
      seed = 1,
      frame_digest = "full"
    )
    expect_equal(
      joint_expectation(current, frame),
      joint_expectation(current),
      tolerance = 1e-12,
      info = method
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, pmr_methods)
})
