## The summary as one string, wide enough that no line wraps
summary_text <- function(x) {
  lines <- withr::with_options(list(width = 200L), format(summary(x)))
  paste(lines, collapse = "\n")
}

test_that("summary distinguishes sample fractions from inclusion probabilities", {
  set.seed(42)
  frame <- data.frame(
    id = seq_len(100),
    size = runif(100, 1, 2),
    x = rnorm(100)
  )

  equal_sample <- sampling_design() |>
    draw(n = 20, method = "cube", aux = x) |>
    execute(frame, seed = 1)
  equal_txt <- summary_text(equal_sample)

  expect_match(equal_txt, "\n  20/100 units\n", fixed = TRUE)
  expect_false(grepl("mean f", equal_txt, fixed = TRUE))
  expect_false(grepl("unit-specific", equal_txt, fixed = TRUE))

  unequal_sample <- sampling_design() |>
    draw(n = 20, method = "cube", mos = size, aux = x) |>
    execute(frame, seed = 1)
  unequal_txt <- summary_text(unequal_sample)

  expect_match(unequal_txt, "\n  20/100 units\n", fixed = TRUE)
  expect_match(unequal_txt, "draw      cube, mos = size, aux = x", fixed = TRUE)
  expect_false(grepl("mean inclusion fraction", unequal_txt, fixed = TRUE))
})

test_that("summary marks a method with replacement in short form", {
  frame <- data.frame(id = seq_len(20))
  sample <- sampling_design() |>
    draw(n = 5, method = "srswr") |>
    execute(frame, seed = 1)

  txt <- summary_text(sample)
  expect_match(txt, "srswr (with replacement)", fixed = TRUE)
  expect_match(txt, "\n  5 draws (no FPC)", fixed = TRUE)
  expect_false(grepl(";", txt, fixed = TRUE))
})

test_that("summary marks minimum replacement without calling it with replacement", {
  frame <- data.frame(id = seq_len(20), size = seq_len(20))
  sample <- sampling_design() |>
    draw(n = 8, method = "pps_chromy", mos = size) |>
    execute(frame, seed = 3)

  txt <- summary_text(sample)
  expect_match(txt, "pps_chromy (minimum replacement)", fixed = TRUE)
  expect_match(txt, "\n  8 draws (no FPC)", fixed = TRUE)
  expect_false(grepl("pps_chromy (with replacement)", txt, fixed = TRUE))
})

test_that("summary omits fractions when pool N is unknown", {
  stage <- list(
    pools = data.frame(
      pool_id = 1L,
      parent_unit = NA_integer_,
      N = NA_integer_,
      n_target = 2,
      n_expected = 2,
      n_realized = 2L,
      scope = "universe",
      chance_status = "executed"
    ),
    selected = NULL,
    strata = NULL,
    chance_kind = "inclusion_probability",
    storage = "constant",
    scope = "universe",
    diagnostics = NULL
  )

  single <- summary_digest_realization(stage, FALSE)
  expect_identical(summary_count_line(single), "2 units")
  expect_null(single$f)

  stage$pools <- rbind(
    stage$pools,
    transform(stage$pools, pool_id = 2L, N = 10L)
  )
  multi <- summary_digest_realization(stage, FALSE)
  labels <- vapply(summary_figures(multi), `[[`, "", "label")
  expect_identical(labels, c("N_h", "n_h"))
})

test_that("a summary with replacement omits a universe denominator that does not apply", {
  frame <- data.frame(id = seq_len(44570))
  sample <- sampling_design() |>
    draw(n = 60000, method = "srswr") |>
    execute(frame, seed = 2)

  txt <- summary_text(sample)
  expect_match(txt, "\n60,000 rows, seed 2\n", fixed = TRUE)
  expect_match(txt, "\n  60,000 draws (no FPC)", fixed = TRUE)
  expect_false(grepl("44,570", txt, fixed = TRUE))
  expect_identical(
    unname(tbl_sum(sample)["Sampling"]),
    "1 stage | 60,000 draws"
  )
})

test_that("a summary without replacement keeps its universe denominator", {
  frame <- data.frame(id = seq_len(20))
  sample <- sampling_design() |>
    draw(n = 5) |>
    execute(frame, seed = 2)

  txt <- summary_text(sample)
  expect_match(txt, "\n5/20 rows, seed 2\n", fixed = TRUE)
  expect_identical(
    unname(tbl_sum(sample)["Sampling"]),
    "1 stage | 5/20 units"
  )
})

test_that("without a denominator, a stage with replacement counts the hits of clusters", {
  frame <- data.frame(
    cluster = rep(1:2, each = 4),
    unit = rep(1:4, 2)
  )
  sample <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 5, method = "srswr") |>
    execute(frame, seed = 4, frame_digest = "none")

  expect_identical(dplyr::n_distinct(sample$.draw_1), 5L)
  expect_gt(nrow(sample), 5L)
  expect_lt(dplyr::n_distinct(sample$cluster), 5L)
  txt <- summary_text(sample)
  expect_match(txt, "\n  5 draws (no FPC)", fixed = TRUE)
  expect_false(grepl(paste(nrow(sample), "draws"), txt, fixed = TRUE))

  sample$.draw_1 <- NULL
  fallback_txt <- summary_text(sample)
  n_clusters <- dplyr::n_distinct(sample$cluster)
  expect_match(
    fallback_txt,
    paste0("\n  ", n_clusters, " clusters (no FPC)"),
    fixed = TRUE
  )
  expect_false(grepl("5 draws", fallback_txt, fixed = TRUE))

  element_sample <- sampling_design() |>
    draw(n = 5, method = "srswr") |>
    execute(data.frame(id = seq_len(10)), seed = 6, frame_digest = "none")
  element_sample$.draw_1 <- NULL
  element_txt <- summary_text(element_sample)
  expect_match(element_txt, "\n  5 units (no FPC)", fixed = TRUE)
  expect_false(grepl("5 draws", element_txt, fixed = TRUE))
})

test_that("without a denominator, draw numbers restarted at each parent are counted by parent", {
  frame <- expand.grid(
    unit = 1:2,
    child = 1:2,
    parent = 1:2,
    KEEP.OUT.ATTRS = FALSE
  )
  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(parent) |>
    draw(n = 2) |>
    add_stage() |>
    cluster_by(child) |>
    draw(n = 3, method = "srswr") |>
    execute(frame, seed = 5, frame_digest = "none")

  occurrences <- dplyr::distinct(
    as.data.frame(sample),
    parent,
    .draw_2
  )
  expect_identical(nrow(occurrences), 6L)
  expect_gt(nrow(sample), nrow(occurrences))
  expect_match(summary_text(sample), "\n  6 draws (no FPC)", fixed = TRUE)
})

test_that("without a denominator, later stages without replacement are counted in pools of parent units", {
  skip_if_slow()
  # EA ids restart in each stratum, so a parent is a stratum and an EA.
  frame <- data.frame(
    h = rep(c("a", "b", "c"), each = 24),
    ea = rep(rep(1:4, each = 6), 3),
    sex = rep(c("m", "f"), 36),
    size = rep(c(1, 1, 2, 8), each = 6, times = 3)
  )
  realization <- function(design, digest) {
    sample <- suppressMessages(
      execute(design, frame, seed = 3, frame_digest = digest),
      classes = "samplyr_message_singleton_pool"
    )
    # Only a digest records the universe pools, so the counts are compared.
    lapply(summary(sample)$stages_summary, function(st) {
      r <- st$realization
      c(
        pools = r$n_pools,
        N = summary_range(r$N),
        n = summary_range(r$n),
        f = summary_range(r$f, fmt_rate)
      )
    })
  }

  stratified <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(sex) |>
    draw(n = 1)
  plain <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2)
  expect_identical(
    realization(stratified, "none")[[2]],
    c(pools = "12", N = "3", n = "1", f = "0.3333")
  )
  expect_identical(
    realization(plain, "none")[[2]],
    c(pools = "6", N = "6", n = "2", f = "0.3333")
  )
  expect_identical(
    realization(stratified, "none"),
    realization(stratified, "summary")
  )
  expect_identical(realization(plain, "none"), realization(plain, "summary"))

  # A with-replacement parent hit twice is two pools.
  repeated <- sampling_design() |>
    add_stage() |>
    cluster_by(h, ea) |>
    draw(n = 4, mos = size, method = "pps_multinomial") |>
    add_stage() |>
    draw(n = 2)
  sample <- execute(repeated, frame, seed = 3, frame_digest = "none")
  expect_lt(nrow(dplyr::distinct(as.data.frame(sample), h, ea)), 4L)
  expect_identical(
    realization(repeated, "none")[[2]],
    c(pools = "4", N = "6", n = "2", f = "0.3333")
  )
  expect_identical(
    realization(repeated, "none")[[2]],
    realization(repeated, "summary")[[2]]
  )
})

test_that("ranges of replicated draws with replacement give the draws before the qualifier", {
  stage <- list(
    pools = data.frame(
      pool_id = 1L,
      parent_unit = NA_integer_,
      N = 10L,
      n_target = NA_real_,
      n_expected = NA_real_,
      n_realized = NA_integer_,
      chance_status = "executed"
    ),
    selected = data.frame(
      pool_id = 1L,
      replicate = rep(1:2, c(5, 7))
    ),
    strata = NULL,
    chance_kind = "expected_hits",
    storage = "constant",
    scope = "universe",
    diagnostics = NULL
  )

  expect_identical(
    summary_count_line(summary_digest_realization(stage, TRUE)),
    "5 to 7 draws across replicates (no FPC)"
  )
})

test_that("realization ranges use fixed decimals for small fractions", {
  frame <- data.frame(
    id = seq_len(40000),
    stratum = rep(c("small", "large"), c(10000, 30000))
  )
  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 1) |>
    execute(frame, seed = 7)

  txt <- summary_text(sample)
  expect_match(txt, "N_h  10,000 to 30,000", fixed = TRUE)
  # 1 / 30,000 is positive, so it never prints as zero.
  expect_match(txt, "f_h  <0.0001 to 0.0001", fixed = TRUE)
  expect_false(grepl("e-", txt, fixed = TRUE))
})

test_that("large reached and universe pool counts use separators", {
  frame <- data.frame(parent = seq_len(2000), unit = 1L)
  # One unit per parent, so stage 2 takes them all.
  expect_warning(
    sample <- sampling_design() |>
      add_stage() |>
      cluster_by(parent) |>
      draw(n = 1200) |>
      add_stage() |>
      draw(n = 1) |>
      execute(frame, seed = 8),
    class = "samplyr_warning_census"
  )

  txt <- summary_text(sample)
  expect_match(txt, "1,200/2,000 pools", fixed = TRUE)
  expect_false(grepl("1200/2000 pools", txt, fixed = TRUE))
})

test_that("the missing-replicate warning renders its field markup", {
  sample <- sampling_design() |>
    draw(n = 5) |>
    execute(data.frame(id = seq_len(20)), seed = 9, reps = 2)
  sample$.replicate[[1]] <- NA_integer_

  txt <- summary_text(sample)
  expect_match(
    txt,
    ".replicate has missing values, so the rows are read as one sample",
    fixed = TRUE
  )
  expect_false(grepl("{.field .replicate}", txt, fixed = TRUE))
})

test_that("summary marks methods with approximate probabilities", {
  set.seed(7)
  frame <- data.frame(id = seq_len(40), size = runif(40, 1, 3))

  approx <- sampling_design() |>
    draw(n = 8, method = "pps_sps", mos = size) |>
    execute(frame, seed = 3)
  txt <- paste(capture.output(summary(approx)), collapse = "\n")
  expect_match(
    txt,
    "pps_sps (approximate probabilities)",
    fixed = TRUE
  )

  exact <- sampling_design() |>
    draw(n = 8, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 3)
  txt <- paste(capture.output(summary(exact)), collapse = "\n")
  expect_match(txt, "pps_brewer", fixed = TRUE)
  expect_false(grepl("approximate probabilities", txt, fixed = TRUE))
})

## Take-all pools of one unit

# Twelve EAs, all taken. EAs 1 to 8 are one segment, EAs 9 to 12 three
# segments of 20, 30 and 50 households.
segmented_eas <- function() {
  segments <- data.frame(
    ea = c(1:8, rep(9:12, each = 3)),
    segment = c(rep(1L, 8), rep(1:3, times = 4)),
    size = c(rep(40, 8), rep(c(20, 30, 50), times = 4))
  )
  frame <- segments[rep(seq_len(nrow(segments)), segments$size), ]
  frame$hh <- seq_len(nrow(frame))
  rownames(frame) <- NULL
  frame
}

segment_design <- function() {
  sampling_design() |>
    add_stage("EAs") |>
    cluster_by(ea) |>
    draw(n = 12) |>
    add_stage("Segments") |>
    cluster_by(segment) |>
    draw(n = 1, method = "pps_systematic", mos = size) |>
    add_stage("Households") |>
    draw(n = 2)
}

test_that("pools of one unit are counted separately from certainty selections", {
  s <- execute(segment_design(), segmented_eas(), seed = 1)
  x <- summary(s)

  # Every one-segment EA is certain at stage 2, and nothing else is.
  certain <- unique(as.data.frame(s)[s$.certainty_2, c("ea", "segment")])
  expect_identical(nrow(certain), 8L)
  expect_identical(x$certainty, c(stage_1 = 0L, stage_2 = 0L, stage_3 = 0L))
  expect_identical(
    x$single_unit_pools,
    c(stage_1 = 0L, stage_2 = 8L, stage_3 = 0L)
  )

  printed <- utils::capture.output(print(x))
  expect_true(any(grepl("^  single_unit_pools  8 pools$", printed)))
  expect_false(any(grepl("^  certainty ", printed)))
})

test_that("a stage with both reports both counts", {
  # Stratum A is one unit. In B, 2 * 100 / 130 exceeds one, so the large
  # unit is certain in a pool of four.
  frame <- data.frame(
    h = c("A", rep("B", 4)),
    id = 1:5,
    size = c(10, 100, 10, 10, 10)
  )
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = c(A = 1, B = 2), method = "pps_brewer", mos = size) |>
    execute(frame, seed = 1)
  x <- summary(s)

  expect_identical(sum(s$.certainty_1), 2L)
  expect_identical(x$certainty, c(stage_1 = 1L))
  expect_identical(x$single_unit_pools, c(stage_1 = 1L))
  printed <- utils::capture.output(print(x))
  expect_true("  certainty          1 unit" %in% printed)
  expect_true("  single_unit_pools  1 pool" %in% printed)
})

test_that("the summary prints the figures it computed", {
  sample <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 60) |>
    execute(bfa_eas, seed = 3)
  summarized <- summary(sample)
  # A changed field changes the print, so the print reads the fields.
  summarized$weights$cv <- 9.87
  summarized$effective_n <- 1234
  printed <- capture.output(print(summarized))
  row <- printed[which(printed == "Weights") + 2L]
  expect_match(row, " 9.87 ", fixed = TRUE)
  expect_match(row, " 1,234$")
})

test_that("the weights keep their labels on a narrow console", {
  sample <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 60) |>
    execute(bfa_eas, seed = 3)
  wide <- format(summary(sample))
  narrow <- withr::with_options(list(width = 36), format(summary(sample)))
  figures <- strsplit(trimws(wide[which(wide == "Weights") + 2L]), " +")[[1]]
  block <- narrow[which(narrow == "Weights") + seq_along(figures)]
  expect_identical(
    sub("^  (.*\\S)  +(\\S+)$", "\\1", block),
    c("mean", "min", "max", "CV", "Kish DEFF", "n_eff")
  )
  expect_identical(sub("^.* ", "", block), figures)
  expect_true(all(nchar(narrow) <= 36L))
})

test_that("summary stores the figures of each stage of the design", {
  frame <- data.frame(
    region = rep(c("north", "south"), each = 15),
    ea_id = rep(1:6, each = 5),
    id = 1:30
  )
  design <- sampling_design(title = "Rural household survey") |>
    add_stage(label = "Areas") |>
    stratify_by(region, alloc = "proportional") |>
    cluster_by(ea_id) |>
    draw(n = 4) |>
    add_stage(label = "Households") |>
    draw(n = 2)
  s <- summary(execute(design, frame, stages = 1, seed = 42))

  expect_identical(s$title, "Rural household survey")
  expect_identical(s$n_stages_total, 2L)
  expect_identical(s$weights_status, "available")
  expect_null(s$replicates)
  expect_false(s$replicate_ids_missing)
  expect_length(s$stages_summary, 2L)

  st <- s$stages_summary[[1L]]
  expect_identical(st$state, "drawn")
  expect_identical(st$label, "Areas")
  r <- st$realization
  expect_identical(r$source, "digest")
  # Two strata of three EAs each, two EAs drawn in each.
  expect_identical(r$n_pools, 2L)
  expect_identical(r$noun, "strata")
  expect_equal(r$N, c(3, 3))
  expect_equal(r$n, c(2, 2))
  expect_equal(r$f, c(2 / 3, 2 / 3))
  expect_null(r$n_reserve)
  expect_identical(
    s$stages_summary[[2L]],
    list(stage = 2L, label = "Households", state = "not_drawn")
  )
})

test_that("summary stores reserve counts on both realization routes", {
  design <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    draw(n = 200, reserve = 20)
  # Oracle: the frame's stratum sizes and the sample's own rows, as
  # (N, taken, reserve) triples per stratum.
  oracle <- function(sample) {
    reserve <- sample$.reserve_1 > 0L
    regions <- sort(unique(as.character(bfa_eas$region)))
    N <- as.vector(table(factor(bfa_eas$region, regions)))
    taken <- as.vector(table(factor(sample$region[!reserve], regions)))
    held <- as.vector(table(factor(sample$region[reserve], regions)))
    sort(paste(N, taken, held))
  }
  for (digest in c("summary", "none")) {
    sample <- execute(design, bfa_eas, seed = 2, frame_digest = digest)
    r <- summary(sample)$stages_summary[[1L]]$realization
    expect_identical(
      r$source,
      if (digest == "none") "fpc" else "digest",
      label = digest
    )
    expect_identical(sort(paste(r$N, r$n, r$n_reserve)), oracle(sample))
    expect_equal(r$f, (r$n + r$n_reserve) / r$N, label = digest)
  }
})

test_that("a random-size stage counts each replicate's total", {
  frame <- data.frame(id = 1:120, stratum = rep(letters[1:4], each = 30))
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = 0.1, method = "bernoulli", on_empty = "silent")
  r <- execute(design, frame, seed = 3, reps = 3)
  totals <- range(table(r$.replicate))
  expect_false(totals[1] == totals[2])
  # The range is over replicate totals, not over the strata of one replicate.
  expect_true(
    sprintf(
      "  %d to %d units across replicates in 4 strata",
      totals[1],
      totals[2]
    ) %in%
      format(summary(r))
  )
  # Without a digest the figures come from one replicate, which is named.
  none <- execute(design, frame, seed = 3, reps = 3, frame_digest = "none")
  first <- sum(none$.replicate == 1L)
  expect_true(
    sprintf("  %d/120 units in 4 strata (replicate 1)", first) %in%
      format(summary(none))
  )
  expect_false(any(grepl("per replicate", format(summary(none)), fixed = TRUE)))
})

## A replicate with no selection has no row and no digest selection, and
## its zero was omitted from the range.
test_that("an empty replicate counts zero in the range", {
  frame <- data.frame(id = 1:6)
  design <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli", on_empty = "silent")
  r <- execute(design, frame, seed = 3, reps = 4)
  rows <- attr(r, "metadata")$replicate_rows
  expect_identical(unname(rows), c(1L, 2L, 5L, 0L))
  expect_identical(
    summary(r)$stages_summary[[1L]]$realization$n_by_replicate,
    c(1L, 2L, 5L, 0L)
  )
  expect_true("  0 to 5 units across replicates" %in% format(summary(r)))
  # One replicate taken out of the stack counts its rows.
  one <- dplyr::filter(r, .replicate == 2)
  expect_true("  2/6 units" %in% format(summary(one)))
})

## A complete replicate kept with filter() is no edit. The header reported
## it, and the summary reported that its rows were edited.
test_that("one complete replicate is not an edited sample in the summary", {
  frame <- data.frame(id = 1:6)
  stack <- execute(sampling_design() |> draw(n = 2), frame, seed = 3, reps = 3)
  edited <- "rows were edited after selection"
  for (one in list(
    dplyr::filter(stack, .replicate == 2),
    stack[stack$.replicate == 2, ]
  )) {
    out <- format(summary(one))
    expect_false(edited %in% out)
    expect_false("Modified" %in% names(tbl_sum(one)))
    expect_true("  2/6 units" %in% out)
  }
  # Part of a replicate, or a replicate edited afterwards, is an edit.
  part <- dplyr::filter(stack, .replicate == 2, .sample_id == min(.sample_id))
  expect_true(edited %in% format(summary(part)))
  one <- dplyr::filter(stack, .replicate == 2)
  one <- one[1L, ]
  expect_true(edited %in% format(summary(one)))
})

## The header and the summary agree

test_that("the header and the summary give the same count", {
  frame <- data.frame(
    region = rep(c("north", "south"), each = 15),
    ea_id = rep(1:6, each = 5),
    id = 1:30
  )
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, alloc = "proportional") |>
    cluster_by(ea_id) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  monthly <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 24, method = "pps_systematic", mos = households) |>
    execute(bfa_eas, seed = 1, panels = subrounds(12))
  samples <- list(
    partial = execute(design, frame, stages = 1, seed = 42),
    full = execute(design, frame, seed = 42),
    wr = sampling_design() |>
      stratify_by(region) |>
      cluster_by(ea_id) |>
      draw(n = 8, method = "pps_multinomial", mos = households) |>
      execute(bfa_eas, seed = 1),
    reps = sampling_design() |>
      stratify_by(region) |>
      draw(n = 5) |>
      execute(bfa_eas, seed = 1, reps = 3),
    occasion = execute(monthly, period = 1, subround = 3)
  )
  count_of <- function(line) {
    sub("^([0-9,]+)(/[0-9,]+)? (\\w+).*$", "\\1 \\3", line)
  }
  for (nm in names(samples)) {
    s <- samples[[nm]]
    header <- unname(tbl_sum(s)["Sampling"])
    printed <- format(summary(s))
    counts <- printed[grepl(
      "^  [0-9,]+(/[0-9,]+)? (units|clusters|draws)",
      printed
    )]
    expect_identical(
      count_of(sub("^.* [|] ", "", header)),
      count_of(trimws(counts[length(counts)])),
      label = nm
    )
  }
})

test_that("format() is what print() shows, and printing draws nothing", {
  s <- sampling_design(title = "Survey {2024}") |>
    stratify_by(region) |>
    draw(n = 10, method = "pps_brewer", mos = households) |>
    execute(bfa_eas, seed = 5)
  x <- summary(s)
  set.seed(11)
  before <- .Random.seed
  first <- capture.output(shown <- withVisible(print(x)))
  expect_identical(.Random.seed, before)
  expect_identical(first, format(x))
  expect_identical(capture.output(print(x)), first)
  expect_false(shown$visible)
  expect_identical(shown$value, x)
  expect_identical(first[1], "Survey {2024}")
  # Every line fits the width it was formatted for.
  for (w in c(40L, 60L, 80L)) {
    lines <- withr::with_options(list(width = w), format(x))
    expect_true(all(nchar(lines) <= w), label = w)
  }
})

test_that("summary() of a sample of one row has no NA", {
  frame <- data.frame(id = 1:100)
  sample <- sampling_design() |>
    draw(n = 1) |>
    execute(frame, seed = 1)

  output <- capture.output(summary(sample))
  # One weight prints as its value, with no CV of NA.
  expect_identical(output[which(output == "Weights") + 1L], "  100")
  expect_false(any(grepl("NA", output, fixed = TRUE)))
})

test_that("summary.tbl_sample returns a summary that prints", {
  x <- summary(fix_strat_prop)
  expect_s3_class(x, "summary_tbl_sample")
  expect_output(print(x), "^Sample summary\n40/120 rows, seed 42\n")
  expect_output(print(x), "\nStage 1\n", fixed = TRUE)
  expect_output(print(x), "\nWeights\n", fixed = TRUE)
  expect_identical(capture.output(print(x)), format(x))
  utils::capture.output(shown <- withVisible(print(x)))
  expect_false(shown$visible)
  expect_identical(shown$value, x)
})

test_that("summary.tbl_sample shows stratum allocation ranges", {
  output <- capture.output(summary(fix_strat_prop))
  at <- which(output == "  40/120 units in 4 strata")
  expect_identical(
    output[at + 1:3],
    c("  N_h  30", "  n_h  10", "  f_h  0.3333")
  )
})

test_that("summary.tbl_sample shows allocation with stratum name", {
  output <- capture.output(summary(fix_strat_prop))
  expect_true("  stratify  stratum (proportional)" %in% output)
})

test_that("summary.tbl_sample summarizes a design without strata", {
  output <- capture.output(summary(fix_srs))
  expect_true(any(grepl("^  [0-9]+/[0-9]+ units$", output)))
  expect_false(any(grepl("N_h", output, fixed = TRUE)))
})

test_that("summary.tbl_sample shows weight diagnostics", {
  # Unequal weights print the full table.
  output <- capture.output(summary(fix_strat_pps))
  expect_identical(
    strsplit(trimws(output[which(output == "Weights") + 1L]), " +")[[1]],
    c("mean", "min", "max", "CV", "Kish", "DEFF", "n_eff")
  )
})

## Weights of a sample with stages still to draw

test_that("summary() omits the design effect until every stage is drawn", {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 4, method = "pps_brewer", mos = households) |>
    add_stage() |>
    draw(n = 10)
  frame <- bfa_eas[bfa_eas$households >= 10, ]
  partial <- format(summary(execute(design, frame, stages = 1, seed = 1)))
  block <- partial[seq(which(partial == "Weights"), length(partial))]
  expect_match(block[2], "mean +min +max +CV$")
  expect_false(any(grepl("n_eff", block[2:3])))
  expect_identical(block[4], "  Kish DEFF and n_eff once every stage is drawn")

  eas <- execute(design, frame, stages = 1, seed = 1)
  drawn <- frame[frame$ea_id %in% eas$ea_id, ]
  listing <- data.frame(ea_id = rep(drawn$ea_id, drawn$households))
  complete <- format(summary(execute(eas, listing, seed = 2)))
  block <- complete[seq(which(complete == "Weights"), length(complete))]
  expect_match(block[2], "Kish DEFF +n_eff$")
  expect_false(any(grepl("once every stage", complete)))

  # The two figures wait for the last stage, and the CV of the weights does not.
  held <- summary(eas)
  expect_identical(
    c(held$design_effect, held$effective_n),
    c(NA_real_, NA_real_)
  )
  w <- eas$.weight
  expect_equal(held$weights$cv, stats::sd(w) / mean(w))
  expect_error(
    design_effect(eas),
    "Stage 2 is still to draw",
    fixed = TRUE,
    class = "samplyr_error_sample_incomplete"
  )
  expect_error(
    effective_n(eas),
    "Stage 2 is still to draw",
    fixed = TRUE,
    class = "samplyr_error_sample_incomplete"
  )
  final <- execute(eas, listing, seed = 2)
  expect_equal(summary(final)$effective_n, effective_n(final))
  # Kish: n sum(w^2) / sum(w)^2 on the final weights.
  wf <- final$.weight
  expect_equal(
    as.double(design_effect(final)),
    length(wf) * sum(wf^2) / sum(wf)^2
  )
})

test_that("the weighting loss of a sample with no rows is rejected", {
  frame <- data.frame(id = 1:40)
  empty <- execute(
    sampling_design() |>
      draw(frac = 0.0001, method = "bernoulli", on_empty = "silent"),
    frame,
    seed = 1
  )
  expect_identical(nrow(empty), 0L)
  err <- expect_error(
    design_effect(empty),
    class = "samplyr_error_survey_empty_sample"
  )
  expect_identical(err$call[[1]], quote(design_effect))
  err <- expect_error(
    effective_n(empty),
    class = "samplyr_error_survey_empty_sample"
  )
  expect_match(conditionMessage(err), "requires a sample with at least one row")
  err <- expect_error(
    varcomp(empty, ~id),
    class = "samplyr_error_survey_empty_sample"
  )
  expect_identical(err$call[[1]], quote(varcomp))
})
