## A replicate extracted from a stack, then finalized, shared, continued or
## saved

extraction_frame <- function() data.frame(id = 1:20, y = 1:20)

listed_stack <- function() {
  sampling_design() |>
    draw(n = 3, reserve = 2) |>
    execute(extraction_frame(), seed = 1, reps = 2)
}

# The main sample responds, and the reserve is not released.
code_take <- function(sample, k = 1L) {
  sample$code <- ifelse(sample[[paste0(".reserve_", k)]] == 0L, 1, NA)
  sample
}

# The same list drawn alone, at the seed its replicate was drawn with.
listed_alone <- function(stack, r) {
  seed <- attr(stack, "metadata")$replicate_seeds[[r]]
  sampling_design() |>
    draw(n = 3, reserve = 2) |>
    execute(extraction_frame(), seed = seed)
}

total_se <- function(svy) {
  est <- survey::svytotal(~y, svy, na.rm = TRUE)
  c(total = unname(stats::coef(est)), se = unname(survey::SE(est)))
}

replay_both_ways <- function(sample, frame, ...) {
  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = frame)
  list(
    file = replay_design(read_design(path), frame, ...),
    memory = replay_design(sample, frame, ...)
  )
}

## One replicate after finalization or a weight share

test_that("a finalized replicate is one sample for both exports", {
  skip_if_not_installed("survey")
  stack <- listed_stack()
  for (r in 1:2) {
    settled <- execute(
      code_take(dplyr::filter(stack, .replicate == r)),
      response_status = code
    )
    alone <- execute(code_take(listed_alone(stack, r)), response_status = code)
    expect_identical(settled$id, alone$id)
    expect_identical(settled$.weight, alone$.weight)
    expect_identical(unique(settled$.replicate), r)
    expect_equal(total_se(as_svydesign(settled)), total_se(as_svydesign(alone)))
    expect_equal(
      total_se(as_svrepdesign(settled, type = "JK1")),
      total_se(as_svrepdesign(alone, type = "JK1"))
    )
  }
})

test_that("a finalized replicate keeps its stack ids, in any row order", {
  stack <- listed_stack()
  one <- dplyr::filter(stack, .replicate == 2)
  settled <- execute(code_take(one), response_status = code)
  # The finalized rows keep the positions they had in the stack.
  expect_identical(settled$.sample_id, one$.sample_id[one$.reserve_1 == 0L])

  reordered <- dplyr::arrange(one, dplyr::desc(id))
  settled_reordered <- execute(code_take(reordered), response_status = code)
  expect_identical(sort(settled_reordered$id), sort(settled$id))
  expect_identical(
    settled_reordered$.weight[order(settled_reordered$id)],
    settled$.weight[order(settled$id)]
  )
})

test_that("the nonempty replicate of a stack with empty replicates is finalized", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea = rep(1:20, each = 5), hh = 1:100, y = 1)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(frac = 0.06, method = "bernoulli", on_empty = "silent") |>
    add_stage() |>
    draw(n = 2, reserve = 1)
  stack <- execute(design, frame, seed = 5, reps = 3)
  # Replicates 2 and 3 are empty, and replicate 1 contains EAs 2 and 20.
  expect_identical(unique(stack$.replicate), 1L)
  expect_identical(sort(unique(stack$ea)), c(2L, 20L))
  # The stack itself stays a stack of three replicates.
  expect_error(
    execute(code_take(stack, 2L), response_status = code),
    class = "samplyr_error_replicated_sample_unsupported"
  )
  settled <- execute(
    code_take(dplyr::filter(stack, .replicate == 1), 2L),
    response_status = code
  )
  expect_identical(c(table(settled$ea)), c("2" = 2L, "20" = 2L))
  # The export reads one replicate, and is rejected for its Poisson stage.
  expect_error(
    as_svydesign(settled),
    class = "samplyr_error_multistage_poisson_stage1"
  )
})

test_that("a replicate shared to its targets exports like a lone sample", {
  skip_if_not_installed("survey")
  frame <- data.frame(unit = letters[1:8])
  targets <- data.frame(tid = paste0("t", 1:8), hh = paste0("H", 1:8), y = 1:8)
  links <- data.frame(unit = letters[1:8], tid = paste0("t", 1:8))
  design <- sampling_design() |> draw(n = 3)
  stack <- execute(design, frame, seed = 1, reps = 2)
  alone <- execute(
    design,
    frame,
    seed = attr(stack, "metadata")$replicate_seeds[[2]]
  )
  share <- function(x) {
    share_weights(
      x,
      targets = targets,
      links = links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    )
  }
  shared <- share(dplyr::filter(stack, .replicate == 2))
  reference <- share(alone)
  expect_identical(shared$tid, reference$tid)
  expect_identical(shared$.weight, reference$.weight)
  expect_equal(
    total_se(as_svydesign(shared)),
    total_se(as_svydesign(reference))
  )
  expect_equal(
    total_se(as_svrepdesign(shared, type = "JK1")),
    total_se(as_svrepdesign(reference, type = "JK1"))
  )
})

test_that("a replicate continued to stage 2 contains only its own digest", {
  frame <- data.frame(ea = rep(1:20, each = 5), hh = 1:100, y = (1:100) %% 7)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  stack <- execute(design, frame, stages = 1, seed = 1, reps = 2)
  one <- dplyr::filter(stack, .replicate == 2)
  continued <- execute(one, frame, seed = 2)
  digest <- get_frame_digest(continued)
  expect_identical(nrow(digest$stages[[1]]$selected), 4L)

  seed <- attr(stack, "metadata")$replicate_seeds[[2]]
  alone <- execute(design, frame, stages = 1, seed = seed)
  continued_alone <- execute(alone, frame, seed = 2)
  expect_identical(continued$hh, continued_alone$hh)
  expect_equal(frame_summary(continued), frame_summary(continued_alone))
})

test_that("extractions that are not a complete replicate are rejected", {
  skip_if_not_installed("survey")
  stack <- listed_stack()
  one <- dplyr::filter(stack, .replicate == 2)
  # A subset of a replicate.
  expect_error(
    execute(code_take(one[-1, ]), response_status = code),
    class = "samplyr_error_modified_sample"
  )
  # A duplicated row.
  expect_error(
    execute(code_take(one[c(1, seq_len(nrow(one))), ]), response_status = code),
    class = "samplyr_error_modified_sample"
  )
  # An edited release rank.
  edited <- one
  edited$.reserve_1[1] <- 4L
  expect_error(
    execute(code_take(edited), response_status = code),
    class = "samplyr_error_modified_sample"
  )
  # An edit after finalization.
  settled <- execute(code_take(one), response_status = code)
  settled$.weight[1] <- 2 * settled$.weight[1]
  expect_error(as_svydesign(settled), class = "samplyr_error_modified_sample")
})

## Receipts of one replicate

test_that("a receipt of one replicate replays that replicate", {
  frame <- extraction_frame()
  stack <- sampling_design() |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)
  expected <- list(c(20L, 12L, 5L), c(16L, 14L, 10L))
  for (r in 1:2) {
    one <- dplyr::filter(stack, .replicate == r)
    expect_identical(one$id, expected[[r]])
    replayed <- expect_no_warning(replay_both_ways(one, frame))
    for (z in replayed) {
      expect_identical(z$id, one$id)
      expect_identical(z$.replicate, one$.replicate)
      expect_identical(z$.sample_id, one$.sample_id)
      expect_identical(z$.weight, one$.weight)
    }
  }
  # The whole stack still replays as the whole stack.
  path <- withr::local_tempfile(fileext = ".json")
  write_design(stack, path, frame = frame)
  expect_identical(replay_design(read_design(path), frame)$id, stack$id)
})

test_that("a receipt of a reordered replicate replays its units", {
  frame <- extraction_frame()
  stack <- sampling_design() |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)
  one <- dplyr::arrange(dplyr::filter(stack, .replicate == 2), id)
  for (z in replay_both_ways(one, frame)) {
    expect_identical(sort(z$id), sort(one$id))
    expect_identical(z$.weight[order(z$id)], one$.weight[order(one$id)])
  }
})

test_that("a receipt of a finalized replicate replays the finalized sample", {
  skip_if_not_installed("survey")
  frame <- extraction_frame()
  stack <- listed_stack()
  for (r in 1:2) {
    one <- code_take(dplyr::filter(stack, .replicate == r))
    # One main unit is ineligible, so the reserve is released.
    one$code[which(one$.reserve_1 == 0L)[1]] <- 4
    one$code[one$.reserve_1 == 1L] <- 1
    settled <- execute(one, response_status = code)
    for (z in replay_both_ways(settled, frame)) {
      expect_identical(z$id, settled$id)
      expect_identical(z$.weight, settled$.weight)
      expect_equal(total_se(as_svydesign(z)), total_se(as_svydesign(settled)))
    }
  }
})

test_that("a receipt of a shared replicate replays the share", {
  frame <- data.frame(unit = letters[1:8])
  targets <- data.frame(tid = paste0("t", 1:8), hh = paste0("H", 1:8))
  links <- data.frame(unit = letters[1:8], tid = paste0("t", 1:8))
  stack <- sampling_design() |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)
  shared <- share_weights(
    dplyr::filter(stack, .replicate == 2),
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = complete_links()
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(shared, path, frame = frame)
  replayed <- replay_design(
    read_design(path),
    frame,
    links = links,
    targets = targets
  )
  expect_identical(replayed$tid, shared$tid)
  expect_identical(replayed$.weight, shared$.weight)
})

test_that("a receipt replays a continuation or a phase drawn from one replicate", {
  frame <- data.frame(ea = rep(1:20, each = 5), hh = 1:100, y = (1:100) %% 7)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  stack <- execute(design, frame, stages = 1, seed = 1, reps = 2)
  one <- dplyr::filter(stack, .replicate == 2)

  continued <- execute(one, frame, seed = 2)
  expect_identical(nrow(continued), 8L)
  for (z in expect_no_warning(replay_both_ways(continued, frame))) {
    expect_identical(z$hh, continued$hh)
    expect_identical(z$.weight, continued$.weight)
  }

  phase2 <- sampling_design() |> draw(n = 4) |> execute(one, seed = 3)
  expect_identical(nrow(phase2), 4L)
  for (z in expect_no_warning(replay_both_ways(phase2, frame))) {
    expect_identical(z$hh, phase2$hh)
    expect_identical(z$.weight, phase2$.weight)
  }
})

test_that("a replicate extracted after a replicated continuation replays", {
  frame <- data.frame(ea = rep(1:20, each = 5), hh = 1:100, y = (1:100) %% 7)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  stack <- execute(design, frame, stages = 1, seed = 1, reps = 2)
  continued <- execute(stack, frame, seed = 2)
  one <- dplyr::filter(continued, .replicate == 2)
  for (z in expect_no_warning(replay_both_ways(one, frame))) {
    expect_identical(z$hh, one$hh)
    expect_identical(z$.replicate, one$.replicate)
    expect_identical(z$.weight, one$.weight)
  }
})

test_that("a receipt of one replicate replays under every digest mode", {
  frame <- extraction_frame()
  for (mode in c("none", "summary", "full")) {
    stack <- sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = y) |>
      execute(frame, seed = 1, reps = 2, frame_digest = mode)
    one <- dplyr::filter(stack, .replicate == 2)
    for (z in expect_no_warning(replay_both_ways(one, frame))) {
      expect_identical(z$id, one$id, label = mode)
      expect_identical(z$.weight, one$.weight, label = mode)
    }
  }
})

test_that("a receipt of one replicate still reports a changed frame", {
  frame <- extraction_frame()
  stack <- sampling_design() |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(dplyr::filter(stack, .replicate == 2), path, frame = frame)
  changed <- frame[-1, ]
  expect_error(
    replay_design(read_design(path), changed),
    class = "samplyr_error_replay_frame_mismatch"
  )
})

test_that("a receipt that selects a replicate the call did not draw is rejected", {
  frame <- extraction_frame()
  stack <- sampling_design() |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(dplyr::filter(stack, .replicate == 2), path, frame = frame)
  text <- readLines(path)
  # The execution's own fields, at their indentation.
  at <- which(text == '    "replicate": 2,')
  expect_length(at, 1L)

  beyond <- text
  beyond[at] <- '    "replicate": 5,'
  writeLines(beyond, path)
  expect_error(
    replay_design(read_design(path), frame),
    class = "samplyr_error_replay_replicate"
  )

  writeLines(text[text != '    "reps": 2,'], path)
  expect_error(read_design(path), class = "samplyr_error_design_file_malformed")
})

test_that("replicates continued from one replicate replay that replicate", {
  skip_if_slow()
  frame <- expand.grid(hh = 1:12, ea = 1:15)
  frame$id <- seq_len(nrow(frame))
  frames <- list(frame, frame)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 4)
  stack <- execute(design, frame, stages = 1, seed = 1, reps = 3)
  for (parent in c(1L, 3L)) {
    one <- dplyr::filter(stack, .replicate == parent)
    continued <- execute(one, frame, seed = 2, reps = 2)
    expect_identical(sort(unique(continued$ea)), sort(unique(one$ea)))
    for (s in list(continued, dplyr::filter(continued, .replicate == 2))) {
      for (z in expect_no_warning(replay_both_ways(s, frames))) {
        expect_identical(z$id, s$id)
        expect_identical(z$ea, s$ea)
        expect_identical(z$.replicate, s$.replicate)
        expect_identical(z$.sample_id, s$.sample_id)
        expect_identical(z$.weight, s$.weight)
      }
    }
  }
})

test_that("the digest and summaries of one replicate describe that replicate", {
  frame <- data.frame(ea = rep(1:10, each = 4), hh = 1:40, y = 1:40)
  stack <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    execute(frame, seed = 1, reps = 2, frame_digest = "full")
  one <- dplyr::filter(stack, .replicate == 2)
  replayed <- replay_design(one, frame)
  expect_identical(nrow(get_frame_digest(one)$stages[[1]]$selected), 3L)
  for (detail in c("stage", "pool", "unit")) {
    expect_identical(
      frame_summary(one, detail = detail),
      frame_summary(replayed, detail = detail),
      label = detail
    )
  }
  expect_identical(sum(frame_summary(one, detail = "unit")$is_selected), 3L)

  # A random-size draw realizes its own count in each replicate.
  elements <- data.frame(id = 1:20, y = 1:20)
  stack <- sampling_design() |>
    draw(frac = 0.25, method = "bernoulli") |>
    execute(elements, seed = 1, reps = 2)
  one <- dplyr::filter(stack, .replicate == 2)
  expect_identical(frame_summary(one)$n_realized, as.double(nrow(one)))
  pools <- frame_summary(one, detail = "pool")
  expect_identical(nrow(pools), 1L)
  expect_identical(pools$n_realized, as.double(nrow(one)))
  for (detail in c("stage", "pool")) {
    expect_identical(
      frame_summary(one, detail = detail),
      frame_summary(replay_design(one, elements), detail = detail)
    )
  }

  # A receipt of the replicate is read back as one replicate too.
  path <- withr::local_tempfile(fileext = ".json")
  write_design(one, path, frame = elements)
  restored <- frame_summary(read_design(path), detail = "pool")
  expect_identical(nrow(restored), 1L)
  expect_identical(restored$n_realized, as.double(nrow(one)))
})

test_that("the certainty count of one replicate counts its own rows", {
  frame <- data.frame(id = 1:20, mos = c(100, 5, rep(1, 18)), y = 1:20)
  stack <- suppressMessages(
    sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = mos) |>
      execute(frame, seed = 1, reps = 2, frame_digest = "summary"),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(frame_summary(stack)$n_certainty, 1)
  for (r in 1:2) {
    one <- dplyr::filter(stack, .replicate == r)
    expect_identical(sum(one$.certainty_1), 1L)
    expect_identical(frame_summary(one)$n_certainty, 1, label = r)
    replayed <- suppressMessages(
      replay_design(one, frame),
      classes = "samplyr_message_certainty_selected"
    )
    expect_identical(frame_summary(replayed)$n_certainty, 1, label = r)
  }
})

test_that("a finalized replicate with no row left keeps its empty parents", {
  skip_if_not_installed("survey")
  primary <- data.frame(ea = 1:6)
  listing <- data.frame(ea = rep(5:6, each = 5), hh = 1:10, y = 1:10)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2, reserve = 1, on_empty = "silent")
  stack <- execute(design, list(primary, listing), seed = 2, reps = 2)
  seed <- attr(stack, "metadata")$replicate_seeds[[2]]
  alone <- execute(design, list(primary, listing), seed = seed)
  # Replicate 2 draws an EA with no households and EA 6, where nobody
  # responds.
  one <- dplyr::filter(stack, .replicate == 2)
  expect_identical(unique(one$ea), 6L)
  one$code <- 2
  alone$code <- 2
  settled <- execute(one, response_status = code)
  settled_alone <- execute(alone, response_status = code)
  expect_identical(nrow(settled), 0L)
  expect_length(sample_empty_parents(settled), 1L)
  svy <- suppressWarnings(
    as_svydesign(settled),
    classes = "samplyr_warning_reserve_no_respondent"
  )
  svy_alone <- suppressWarnings(
    as_svydesign(settled_alone),
    classes = "samplyr_warning_reserve_no_respondent"
  )
  expect_identical(nrow(svy$variables), nrow(svy_alone$variables))
  expect_equal(unname(weights(svy)), unname(weights(svy_alone)))
})

test_that("the header of one replicate flags only real edits", {
  frame <- extraction_frame()
  stack <- sampling_design() |>
    draw(n = 6) |>
    execute(frame, seed = 1, reps = 2)
  one <- dplyr::filter(stack, .replicate == 2)
  # The log keeps the row change the replicate counters read.
  expect_identical(sample_modifications(one), "rows")
  expect_false("Modified" %in% names(tbl_sum(one)))
  expect_identical(
    names(tbl_sum(one)),
    names(tbl_sum(replay_design(one, frame)))
  )
  expect_identical(tbl_sum(dplyr::filter(one, y > 5))[["Modified"]], "rows")
  expect_identical(
    tbl_sum(dplyr::select(one, -.weight_1))[["Modified"]],
    "rows, columns"
  )

  # After a replay or a finalization the replicate is a separate sample,
  # and a row dropped from it is flagged as from any sample.
  replayed <- replay_design(one, frame)
  expect_false("Modified" %in% names(tbl_sum(replayed)))
  expect_identical(tbl_sum(replayed[-1, ])[["Modified"]], "rows")
  settled <- execute(
    code_take(dplyr::filter(listed_stack(), .replicate == 2)),
    response_status = code
  )
  expect_false("Modified" %in% names(tbl_sum(settled)))
  expect_identical(tbl_sum(settled[-1, ])[["Modified"]], "rows")
})

test_that("a replicate replayed empty on another frame is an empty sample", {
  design <- sampling_design() |>
    draw(frac = 0.1, method = "bernoulli", on_empty = "silent")
  frame <- data.frame(id = 1:40, y = 1:40)
  smaller <- frame[1:5, ]
  stack <- execute(design, frame, seed = 1, reps = 3)
  one <- dplyr::filter(stack, .replicate == 2)
  expect_gt(nrow(one), 0L)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(one, path, frame = frame)
  expect_error(
    replay_design(read_design(path), smaller),
    class = "samplyr_error_replay_frame_mismatch"
  )

  # On the smaller frame replicate 2 draws nothing while replicate 3 draws.
  expect_identical(
    unname(
      attr(
        execute(design, smaller, seed = 1, reps = 3),
        "metadata"
      )$replicate_rows
    ),
    c(0L, 0L, 1L)
  )
  replayed <- suppressWarnings(
    replay_design(read_design(path), smaller, fingerprint = "warn"),
    classes = c(
      "samplyr_warning_replay_frame_mismatch",
      "samplyr_warning_replay_rows"
    )
  )
  seed <- attr(stack, "metadata")$replicate_seeds[[2]]
  alone <- execute(design, smaller, seed = seed)
  expect_identical(nrow(replayed), 0L)
  expect_null(attr(replayed, "metadata")$reps)
  expect_false("Modified" %in% names(tbl_sum(replayed)))
  expect_identical(frame_summary(replayed), frame_summary(alone))
})

# Each replicate of phase 2 was drawn from its own replicate of phase 1.
# Extracted, it exported against the whole stack of phase 1: a key
# error when replicates shared units, a total divided by the
# replicate count when they did not.
test_that("one replicate of a replicated second phase is linked to its own phase 1", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:100,
    stratum = rep(c("A", "B"), each = 50),
    x = (1:100 %% 9) + 1,
    y = 400 + (1:100 %% 13) * 10
  )
  big <- data.frame(
    id = 1:1000,
    x = (1:1000 %% 9) + 1,
    y = 400 + (1:1000 %% 13) * 10
  )
  # The variance, not its root: a two-phase linearization can be negative.
  fit <- function(s) {
    e <- survey::svytotal(~y, as_svydesign(s))
    c(unname(coef(e)), as.numeric(stats::vcov(e)))
  }
  pps <- sampling_design() |> draw(n = 6, method = "pps_brewer", mos = x)
  # A simple random phase 2 of an unstratified phase 1 composes with it.
  cases <- list(
    apart = list(frame = big, d1 = sampling_design() |> draw(n = 10), d2 = pps),
    composed = list(
      frame = big,
      d1 = sampling_design() |> draw(n = 15),
      d2 = sampling_design() |> draw(n = 6)
    ),
    shared = list(
      frame = frame,
      d2 = pps,
      d1 = sampling_design() |> stratify_by(stratum) |> draw(n = 15)
    )
  )
  seeds <- samplyr:::replicate_seed_values(2, 3)
  for (case in names(cases)) {
    d2 <- cases[[case]]$d2
    p1 <- execute(cases[[case]]$d1, cases[[case]]$frame, reps = 3, seed = 1)
    p2 <- execute(d2, p1, seed = 2)
    for (r in c(1L, 3L)) {
      alone <- dplyr::filter(p2, .replicate == r)
      # The same draw from that replicate of phase 1, as a separate phase.
      direct <- execute(d2, dplyr::filter(p1, .replicate == r), seed = seeds[r])
      expect_identical(alone$id, direct$id)
      info <- paste(case, r)
      expect_equal(fit(alone), fit(direct), info = info)
      expect_equal(fit(alone)[1], sum(alone$y * alone$.weight), info = info)
      phase1 <- samplyr:::get_prev_phase(alone)$sample
      expect_identical(unique(phase1$.replicate), r)
      expect_true(samplyr:::sample_realization_status(phase1)$ok)
      expect_identical(
        variance_estimators(alone)$status,
        variance_estimators(direct)$status,
        info = info
      )
    }
  }
  # Composed with phase 1, a replicate keeps the records of its empty
  # primary units only.
  psus <- data.frame(psu = 1:12)
  hh <- data.frame(
    psu = rep(1:9, each = 4),
    hh = 1:36,
    y = (1:36 %% 7) * 10 + 5
  )
  clustered <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 3, on_empty = "silent")
  within <- sampling_design() |> stratify_by(psu) |> draw(n = 2)
  stack1 <- execute(clustered, psus, hh, reps = 3, seed = 4)
  stack2 <- execute(within, stack1, seed = 2)
  fit_na <- function(s) {
    svy <- as_svydesign(s)
    e <- survey::svytotal(~y, svy, na.rm = TRUE)
    c(nrow(svy$variables), unname(coef(e)), unname(survey::SE(e)))
  }
  for (r in 1:3) {
    direct <- execute(
      within,
      dplyr::filter(stack1, .replicate == r),
      seed = seeds[r]
    )
    expect_equal(
      fit_na(dplyr::filter(stack2, .replicate == r)),
      fit_na(direct),
      info = paste("composed", r)
    )
  }

  # Its receipt and a saved copy read the same phase 1.
  alone <- dplyr::filter(p2, .replicate == 2L)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(alone, path, frame = frame)
  replayed <- replay_design(read_design(path), frame)
  expect_identical(replayed$id, alone$id)
  expect_equal(fit(replayed), fit(alone))
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(alone, rds)
  expect_equal(fit(readRDS(rds)), fit(alone))
  # A replicate of phase 1 changed after execution is still an error.
  cut <- dplyr::filter(p1, .replicate == 2L)[-1, ]
  expect_error(
    as_svydesign(suppressWarnings(
      execute(d2, cut, seed = 2),
      classes = "samplyr_warning_modified_sample"
    )),
    class = "samplyr_error_modified_sample"
  )
})

# Replicate 2 of phase 1, used as a separate sample, keeps
# `.replicate == 2` in its rows. Phase 2 drawn from it with `reps = 3`
# numbers its own replicates 1 to 3, and those labels do not name
# replicates of phase 1. Cutting phase 1 by them left replicates 1 and 3
# with no phase-1 row, an error as drawn from a modified phase 1.
test_that("new replicates drawn from one replicate keep all of it", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:100,
    x = (1:100 %% 9) + 1,
    y = 400 + (1:100 %% 13) * 10
  )
  srs <- sampling_design() |> draw(n = 6)
  pps <- sampling_design() |> draw(n = 6, method = "pps_brewer", mos = x)
  seeds <- samplyr:::replicate_seed_values(2, 3)
  checked <- character(0)
  for (digest in c("none", "summary", "full")) {
    p1 <- execute(
      sampling_design() |> draw(n = 20),
      frame,
      seed = 1,
      reps = 3,
      frame_digest = digest
    )
    parent <- dplyr::filter(p1, .replicate == 2L)
    for (d2 in list(srs, pps)) {
      method <- d2$stages[[1]]$draw_spec$method
      p2 <- execute(d2, parent, seed = 2, reps = 3, frame_digest = digest)
      for (r in 1:3) {
        info <- paste(digest, method, r)
        one <- dplyr::filter(p2, .replicate == r)
        prev <- samplyr:::get_prev_phase(one)$sample
        expect_identical(prev$id, parent$id, info = info)
        expect_true(samplyr:::sample_realization_status(prev)$ok, info = info)
        svy <- as_svydesign(one)
        total <- unname(coef(survey::svytotal(~y, svy)))
        if (method == "srswor") {
          # Closed form: 20 of 100, then 6 of those 20, so every weight is
          # 100 / 6.
          expect_equal(total, sum(one$y) * 100 / 6, info = info)
          expect_s3_class(
            withr::with_seed(
              1,
              as_svrepdesign(one, type = "rwyb", replicates = 20)
            ),
            "svyrep.design"
          )
          expect_identical(replay_design(one, frame)$id, one$id, info = info)
        }
        # The same draw from the same parent, as a separate phase.
        direct <- execute(d2, parent, seed = seeds[r], frame_digest = digest)
        expect_identical(one$id, direct$id, info = info)
        expect_equal(
          vcov(survey::svytotal(~y, svy)),
          vcov(survey::svytotal(~y, as_svydesign(direct))),
          info = info
        )
        checked <- c(checked, info)
      }
    }
  }
  expect_setequal(
    checked,
    as.vector(outer(
      paste(
        rep(c("none", "summary", "full"), each = 2),
        c("srswor", "pps_brewer")
      ),
      1:3,
      paste
    ))
  )
  # A replicate whose rows were edited before phase 2 is still an error.
  p1 <- execute(sampling_design() |> draw(n = 20), frame, seed = 1, reps = 3)
  two <- dplyr::filter(p1, .replicate == 2L)
  edited <- two[two$id != min(two$id), ]
  expect_identical(nrow(edited), nrow(two) - 1L)
  p2 <- suppressWarnings(
    execute(srs, edited, seed = 2, reps = 3),
    classes = "samplyr_warning_modified_sample"
  )
  for (r in 1:3) {
    expect_error(
      as_svydesign(dplyr::filter(p2, .replicate == r)),
      class = "samplyr_error_modified_sample",
      info = as.character(r)
    )
  }
})

## The variance of one replicate beyond the first

test_that("the rows of a replicate after the first are found in the digest", {
  skip_if_not_installed("survey")
  # The extracted replicate's digest numbers its rows from 1, and its
  # `.sample_id` continues the stack's numbering.
  vcov_total <- function(sample, options) {
    svy <- suppressWarnings(
      as_svrepdesign(
        sample,
        type = "fay_gen_rep",
        variance_options = options
      ),
      classes = "samplyr_warning_systematic_variance"
    )
    unname(stats::vcov(survey::svytotal(~y, svy))[1])
  }
  # Units 1 and 2 expect more than one hit, read through the digest.
  frame <- data.frame(id = 1:30, m = c(40, 25, rep(1:4, 7)), y = 1:30 %% 7)
  pmr <- sampling_design() |> draw(n = 8, method = "pps_chromy", mos = m)
  ordered <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 4, method = "systematic", control = m)
  frame$st <- rep(c("a", "b"), each = 15)
  cases <- list(
    list(pmr, list()),
    list(pmr, list(minimum_replacement = "syg")),
    list(ordered, list(systematic = "sd1"))
  )
  for (case in cases) {
    stack <- execute(
      case[[1]],
      frame,
      seed = 1,
      reps = 3,
      frame_digest = "full"
    )
    for (r in 2:3) {
      one <- dplyr::filter(stack, .replicate == r)
      expect_gt(min(one$.sample_id), 1L)
      alone <- execute(
        case[[1]],
        frame,
        seed = attr(stack, "metadata")$replicate_seeds[[r]],
        frame_digest = "full"
      )
      expect_identical(sort(one$id), sort(alone$id))
      info <- paste(case[[1]]$stages[[1]]$draw_spec$method, r)
      if (identical(case[[1]], pmr)) {
        expect_true(anyDuplicated(one$id) > 0L, info = info)
      }
      expect_equal(
        vcov_total(one, case[[2]]),
        vcov_total(alone, case[[2]]),
        info = info
      )
    }
  }
})
