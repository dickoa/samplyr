## The printed comparison, wide enough that no line wraps
comparison_lines <- function(x) {
  withr::with_options(list(width = 200L), format(x))
}
comparison_text <- function(x) paste(comparison_lines(x), collapse = "\n")

## compare_designs(): allocations and probabilities of two designs on one frame

# Three regions of four districts. Each district has two PHC and two non-PHC
# villages of six compounds, except one village of five.
compare_frame <- function() {
  villages <- expand.grid(
    v = 1:4,
    district = sprintf("d%02d", 1:12),
    stringsAsFactors = FALSE
  )
  villages$region <- c("East", "Centre", "West")[
    (match(villages$district, sprintf("d%02d", 1:12)) - 1L) %/% 4L + 1L
  ]
  villages$village <- paste0(villages$district, "-v", villages$v)
  villages$phc <- ifelse(villages$v <= 2, "PHC", "non-PHC")
  villages$size <- 6L
  villages$size[villages$village == "d07-v3"] <- 5L
  frame <- villages[rep(seq_len(nrow(villages)), villages$size), ]
  frame$compound <- seq_len(nrow(frame))
  frame$district_pop <- 100 + 7 * match(frame$district, sprintf("d%02d", 1:12))
  frame$village_pop <- 20 + 3 * frame$v + nchar(frame$district)
  rownames(frame) <- NULL
  frame[c(
    "region",
    "district",
    "phc",
    "village",
    "compound",
    "district_pop",
    "village_pop"
  )]
}

# Two districts per region, one PHC and one non-PHC village per district,
# four compounds per village.
compare_reference <- function(district_method = "pps_brewer") {
  mos <- if (district_method == "srswor") NULL else quote(district_pop)
  sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(district) |>
    draw(n = 2, method = district_method, mos = !!mos) |>
    add_stage() |>
    stratify_by(phc) |>
    cluster_by(village) |>
    draw(n = 1, method = "pps_brewer", mos = village_pop) |>
    add_stage() |>
    draw(n = 4)
}

compare_requirement <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(district) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(phc) |>
    cluster_by(village) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 4)
}

test_that("a sketch requirement agrees with the design it describes", {
  result <- compare_designs(
    compare_requirement(),
    compare_reference(),
    compare_frame(),
    key = compound
  )
  expect_s3_class(result, "samplyr_design_comparison")
  expect_identical(result$verdict, "agree")
  expect_identical(result$level, "allocation")
  expect_identical(nrow(result$checks), 9L)
  expect_true(all(result$checks$status == "agree"))
  expect_identical(
    result$pools$n_target_x[result$pools$stage == 1L],
    c(2, 2, 2)
  )
})

test_that("units can be keyed by several columns", {
  frame <- data.frame(
    region = rep(c("N", "S"), each = 6),
    ea = rep(1:6, 2),
    size = rep(c(3, 5, 8), 4)
  )
  srs <- sampling_design() |> stratify_by(region) |> draw(n = 2)
  pps <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 2, method = "pps_brewer", mos = size)
  got <- compare_designs(
    srs,
    pps,
    frame,
    level = "expectations",
    key = c(region, ea)
  )
  expect_identical(names(got$units)[1:2], c("region", "ea"))
  frame$unit <- paste(frame$region, frame$ea)
  pasted <- compare_designs(
    srs,
    pps,
    frame,
    level = "expectations",
    key = unit
  )
  expect_identical(got$units$agree, pasted$units$agree)
  expect_identical(got$verdict, "differ")
  # The allocation level needs no key, and checks one it is given.
  expect_identical(compare_designs(srs, pps, frame)$verdict, "agree")
  expect_error(
    compare_designs(srs, pps, frame, key = ea),
    class = "samplyr_error_exante_key"
  )
})

test_that("a total read as a size per stratum is detected at the first stage", {
  shared <- compare_requirement()
  shared$stages[[1]]$strata$alloc <- "equal"
  shared$stages[[1]]$draw_spec$n <- 4
  result <- compare_designs(
    compare_requirement(),
    shared,
    compare_frame(),
    key = compound
  )
  expect_identical(result$verdict, "differ")
  stage1 <- result$checks[result$checks$stage == 1L, ]
  expect_identical(stage1$status, c("agree", "agree", "differ"))
  differing <- result$pools[result$pools$stage == 1L & !result$pools$agree, ]
  expect_setequal(differing$pool_key, c("East", "West"))
  expect_identical(sum(result$pools$n_target_y[result$pools$stage == 1L]), 4)
})

test_that("an intended total agrees with a requirement stated as a total", {
  shared <- function() {
    sampling_design() |>
      stratify_by(region, alloc = "equal") |>
      cluster_by(district) |>
      draw(n = 5)
  }
  pps <- sampling_design() |>
    stratify_by(region, alloc = "equal") |>
    cluster_by(district) |>
    draw(n = 5, method = "pps_brewer", mos = district_pop)
  result <- compare_designs(shared(), pps, compare_frame(), key = compound)
  expect_identical(result$verdict, "agree")
})

test_that("pools are matched by their rows, not by variable names", {
  by_pair <- compare_requirement()
  by_pair$stages[[2]]$strata$vars <- c("district", "phc")
  result <- compare_designs(
    compare_requirement(),
    by_pair,
    compare_frame(),
    key = compound
  )
  expect_identical(result$verdict, "agree")

  nested <- compare_requirement()
  nested$stages[[1]]$clusters$vars <- c("region", "district")
  result <- compare_designs(
    compare_requirement(),
    nested,
    compare_frame(),
    key = compound
  )
  expect_identical(result$verdict, "agree")
})

test_that("a different stratification names the pools that are split", {
  unstratified <- compare_requirement()
  unstratified$stages[[2]]$strata <- NULL
  unstratified$stages[[2]]$draw_spec$n <- 2
  result <- compare_designs(
    compare_requirement(),
    unstratified,
    compare_frame(),
    key = compound
  )
  expect_identical(result$verdict, "differ")
  stage2 <- result$checks[result$checks$stage == 2L, ]
  expect_identical(stage2$status, c("agree", "differ", "not_run"))
  expect_match(stage2$detail[[2]], "Split in x", fixed = TRUE)
})

test_that("probabilities agree with the design's own file", {
  design <- compare_reference()
  path <- withr::local_tempfile(fileext = ".json")
  write_design(design, path)
  result <- compare_designs(
    design,
    read_design(path),
    compare_frame(),
    key = compound,
    level = "expectations"
  )
  expect_identical(result$verdict, "agree")
  expect_identical(nrow(result$units), nrow(compare_frame()))
  expect_named(
    result$units,
    c(
      "compound",
      "expectation_x",
      "expectation_y",
      "abs_diff",
      "rel_diff",
      "agree"
    )
  )
  expect_identical(result$units$compound, compare_frame()$compound)
})

test_that("the expectation level detects a measure of size that changed", {
  frame <- compare_frame()
  changed <- frame
  changed$village_pop[changed$village == "d01-v1"] <- 999
  design <- compare_reference()
  other <- design
  other$stages[[2]]$draw_spec$mos <- "other_pop"
  frame$other_pop <- changed$village_pop
  result <- compare_designs(
    design,
    other,
    frame,
    key = compound,
    level = "expectations"
  )
  expect_identical(result$verdict, "differ")
  differing <- unique(frame$district[!result$units$agree])
  expect_identical(differing, "d01")

  # Allocations ignore the measure of size.
  expect_identical(
    compare_designs(design, other, frame, key = compound)$verdict,
    "agree"
  )
})

test_that("a permuted frame gives the same agreement", {
  frame <- compare_frame()
  set.seed(3)
  permuted <- frame[sample(nrow(frame)), ]
  result <- compare_designs(
    compare_requirement(),
    compare_reference(),
    permuted,
    key = compound
  )
  expect_identical(result$verdict, "agree")
  result <- compare_designs(
    compare_reference(),
    compare_reference(),
    permuted,
    key = compound,
    level = "expectations"
  )
  expect_identical(result$verdict, "agree")
})

test_that("probabilities are compared across different numbers of stages", {
  hierarchy <- data.frame(id = 1:80, ea = rep(1:8, each = 10))
  one <- sampling_design() |> draw(n = 8)
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  result <- compare_designs(
    one,
    two,
    hierarchy,
    key = id,
    level = "expectations"
  )
  expect_identical(result$verdict, "agree")
  expect_equal(result$units$expectation_x, rep(0.1, 80))
  expect_equal(result$units$expectation_y, rep(0.1, 80))

  allocation <- compare_designs(one, two, hierarchy, key = id)
  expect_identical(allocation$verdict, "unresolved")
  expect_identical(allocation$checks$check, "stages")
})

test_that("checks that cannot run are unresolved, not agreement", {
  frame <- compare_frame()
  two <- sampling_design() |>
    add_stage() |>
    cluster_by(district) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 4)
  result <- compare_designs(compare_requirement(), two, frame, key = compound)
  expect_identical(result$verdict, "unresolved")
  expect_identical(result$checks$check, "stages")

  with_replacement <- compare_requirement()
  with_replacement$stages[[1]]$draw_spec$method <- "srswr"
  result <- compare_designs(
    compare_requirement(),
    with_replacement,
    frame,
    key = compound
  )
  # A first stage drawn with replacement is resolved, and its sample sizes
  # agree.
  expect_identical(result$verdict, "agree")
  expect_identical(unique(result$checks$status), "agree")

  flat <- data.frame(id = 1:40, size = rep(1:4, 10))
  exact <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = size)
  approximate <- sampling_design() |>
    draw(n = 5, method = "pps_sps", mos = size)
  result <- compare_designs(
    exact,
    approximate,
    flat,
    key = id,
    level = "expectations",
    allow_approximate = TRUE
  )
  expect_identical(result$verdict, "unresolved")
  expect_match(result$checks$detail, "exact expectations and y approximate")
})

test_that("a stage with on_capped = 'error' and a pool smaller than its size is unresolved", {
  strict <- compare_requirement()
  strict$stages[[3]]$draw_spec$n <- 6
  strict$stages[[3]]$draw_spec$on_capped <- "error"
  result <- compare_designs(
    strict,
    strict,
    compare_frame(),
    key = compound
  )
  expect_identical(result$verdict, "unresolved")
  expect_match(result$checks$detail, "x: Stage 3", fixed = TRUE)
})

test_that("probability differences treat zeros and tolerances explicitly", {
  diff <- expectation_differences(
    c(0, 0, 0.5, 0.2),
    c(0, 0.1, 0.5, 0.2 + 5e-7),
    atol = 1e-6,
    rtol = 0
  )
  expect_identical(diff$agree, c(TRUE, FALSE, TRUE, TRUE))
  expect_identical(diff$uncovered, c(FALSE, TRUE, FALSE, FALSE))
  expect_identical(diff$n_coverage, 1L)
  expect_identical(diff$rel_diff[1:2], c(NA_real_, NA_real_))
  # The uncovered unit is left out of the tolerance summary.
  expect_match(diff$detail, "^3 units, 0 differ")

  # A zero against a value inside the tolerance is still uncovered.
  tiny <- expectation_differences(c(0, 1), c(1e-10, 1), atol = 1e-6, rtol = 0)
  expect_identical(tiny$agree, c(FALSE, TRUE))
  expect_identical(tiny$n_coverage, 1L)

  outside <- expectation_differences(0.2, 0.2 + 2e-6, atol = 1e-6, rtol = 0)
  expect_false(outside$agree)
  relative <- expectation_differences(0.2, 0.2 + 2e-6, atol = 0, rtol = 1e-5)
  expect_true(relative$agree)
})

test_that("compare_designs() rejects invalid inputs", {
  frame <- compare_frame()
  design <- compare_requirement()
  sample <- execute(design, frame, seed = 1)
  err <- expect_error(
    compare_designs(design, sample, frame, key = compound),
    class = "samplyr_error_compare_argument"
  )
  expect_identical(condition_header(err), "compare_designs")
  expect_error(
    compare_designs(design, design, frame, key = compound, atol = -1),
    class = "samplyr_error_compare_argument"
  )
  expect_error(
    compare_designs(design, design, frame, key = compound, level = "units"),
    class = "samplyr_error_compare_argument"
  )
  # Units need a key, and pools are matched by their rows.
  missing_key <- expect_error(
    compare_designs(design, design, frame, level = "expectations"),
    class = "samplyr_error_exante_key"
  )
  expect_match(
    conditionMessage(missing_key),
    "matched unit by unit",
    fixed = TRUE
  )
  expect_identical(compare_designs(design, design, frame)$verdict, "agree")
  expect_no_match(conditionMessage(missing_key), "two frames", fixed = TRUE)
  duplicated <- frame
  duplicated$compound[2] <- duplicated$compound[1]
  expect_error(
    compare_designs(design, design, duplicated, key = compound),
    class = "samplyr_error_exante_key"
  )
  missing <- frame
  missing$compound[3] <- NA
  expect_error(
    compare_designs(design, design, missing, key = compound),
    class = "samplyr_error_exante_key"
  )
})

test_that("compare_designs() rejects a key with the name of a unit-table column", {
  frame <- data.frame(id = 1:20)
  design <- sampling_design() |> draw(n = 5)
  for (name in c(
    "expectation_x",
    "expectation_y",
    "abs_diff",
    "rel_diff",
    "agree"
  )) {
    renamed <- stats::setNames(frame, name)
    expect_error(
      compare_designs(
        design,
        design,
        renamed,
        key = !!rlang::sym(name),
        level = "expectations"
      ),
      class = "samplyr_error_exante_key"
    )
  }
  units <- compare_designs(
    design,
    design,
    frame,
    key = id,
    level = "expectations"
  )$units
  expect_false(anyDuplicated(names(units)) > 0)
})

test_that("compare_designs() selects no unit", {
  frame <- compare_frame()
  set.seed(42)
  before <- .Random.seed
  compare_designs(
    compare_requirement(),
    compare_reference(),
    frame,
    key = compound
  )
  compare_designs(
    compare_reference(),
    compare_reference(),
    frame,
    key = compound,
    level = "expectations"
  )
  expect_identical(.Random.seed, before)

  withr::local_seed(1)
  rm(".Random.seed", envir = globalenv())
  compare_designs(
    compare_requirement(),
    compare_reference(),
    frame,
    key = compound
  )
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that("the comparison prints its verdict and each check", {
  result <- compare_designs(
    compare_requirement(),
    compare_reference(),
    compare_frame(),
    key = compound
  )
  lines <- comparison_lines(result)
  expect_identical(capture.output(print(result)), format(result))
  expect_identical(lines[2], "Allocations agree on this frame.")
  stage_3 <- lines[which(startsWith(lines, "Stage 3 ")) + 0:3]
  expect_match(stage_3[1], "^Stage 3 +x +y$")
  expect_match(stage_3[2:4], "  (units|pools|targets) .* agree$")
  outside <- lines[seq(
    which(lines == "Outside the verdict") + 1L,
    length(lines)
  )]
  expect_match(outside[1], "^  stage 1 method +srswor +pps_brewer$")
  expect_match(outside[2], "^  stage 1 mos +none +district_pop$")
  # Stage 3 has no measure of size in either design.
  expect_false(any(grepl("stage 3 mos", lines, fixed = TRUE)))
})

test_that("a stage of one pool and a reserve are named in plain words", {
  frame <- data.frame(id = 1:40, st = rep(c("a", "b"), each = 20))
  printed <- function(x, y) {
    paste(
      capture.output(print(
        compare_designs(x, y, frame, key = id)
      )),
      collapse = "\n"
    )
  }
  plain <- sampling_design() |> draw(n = 8)
  text <- printed(plain, sampling_design() |> draw(n = 8, reserve = 4))
  expect_match(text, "\nOutside the verdict\n  reserve  none  4$")
  expect_no_match(text, "mos", fixed = TRUE)
  # The reserve lengthens the list, so the targets differ although the sample
  # sizes agree, and the check reports which.
  expect_match(
    text,
    paste0(
      "\n  targets  8     8   differ\n",
      "           the sample sizes agree, but the lists have 8 units in x and 12 in y\n"
    ),
    fixed = TRUE
  )

  # One pool needs no line naming it: the sample sizes are in the columns.
  text <- printed(plain, sampling_design() |> draw(n = 6))
  expect_match(text, "\n  targets  8   6   differ$")
  # Both are srswor without a measure of size, so nothing differs outside.
  expect_no_match(text, "Outside the verdict", fixed = TRUE)

  text <- printed(plain, sampling_design() |> stratify_by(st) |> draw(n = 4))
  expect_match(
    text,
    "\n  pools    1   2   differ\n           the pool of x is split in y\n",
    fixed = TRUE
  )
  expect_match(text, "\n  targets  not_run$")
  expect_no_match(text, "NA", fixed = TRUE)
})

test_that("methods and measures of size are listed outside the verdict", {
  frame <- compare_frame()
  frame$district_hh <- frame$district_pop * 4
  brewer <- compare_reference()
  systematic <- compare_reference("pps_systematic")
  systematic$stages[[1]]$draw_spec$mos <- "district_hh"

  # Systematic PPS on a proportional size gives Brewer's probabilities.
  result <- compare_designs(
    brewer,
    systematic,
    frame,
    key = compound,
    level = "expectations"
  )
  expect_identical(result$verdict, "agree")
  spec <- result$specification
  expect_identical(spec$stage, rep(1:3, each = 2L))
  expect_identical(spec$aspect, rep(c("method", "mos"), 3L))
  expect_identical(
    spec$status,
    c("differ", "proportional", "same", "same", "same", "same")
  )
  expect_identical(spec$x[1:2], c("pps_brewer", "district_pop"))
  expect_identical(spec$y[1:2], c("pps_systematic", "district_hh"))
  expect_identical(spec$x[6], NA_character_)
  text <- comparison_text(result)
  expect_match(
    text,
    "\n  stage 1 method  pps_brewer    pps_systematic\n",
    fixed = TRUE
  )
  expect_match(
    text,
    paste0(
      "\n  stage 1 mos     district_pop  district_hh\n",
      "                  proportional on this frame"
    ),
    fixed = TRUE
  )

  # The same listing comes with the allocation level.
  allocation <- compare_designs(brewer, systematic, frame, key = compound)
  expect_identical(allocation$specification, spec)

  # A size that is not a multiple of the other differs.
  frame$district_hh[frame$district == "d01"] <- 1
  spec <- compare_designs(
    brewer,
    systematic,
    frame,
    key = compound
  )$specification
  expect_identical(spec$status[2], "differ")

  # Designs of different depths are listed on the stages they share.
  one <- sampling_design() |> draw(n = 2)
  spec <- compare_designs(one, brewer, frame, key = compound)$specification
  expect_identical(spec$stage, c(1L, 1L))
  expect_identical(spec$status, c("differ", "differ"))
})

test_that("proportional sizes whose sums overflow are compared", {
  frame <- data.frame(id = 1:4, a = rep(1e308, 4), b = rep(5e307, 4))
  x <- sampling_design() |> draw(n = 2, method = "pps_poisson", mos = a)
  y <- sampling_design() |> draw(n = 2, method = "pps_poisson", mos = b)
  for (level in c("allocation", "expectations")) {
    result <- compare_designs(x, y, frame, key = id, level = level)
    expect_identical(result$verdict, "agree")
    expect_identical(result$specification$status, c("same", "proportional"))
  }
  frame$b[1] <- 1e307
  spec <- compare_designs(x, y, frame, key = id)$specification
  expect_identical(spec$status, c("same", "differ"))
})

test_that("a unit that only one design can select is a coverage difference", {
  # Rung 1: one draw by size from (0, 1, 1) and (1e-10, 1, 1). Unit 1 has 0
  # and 5e-11, within tolerance, and the others 0.5 in both up to 2.5e-11.
  frame <- data.frame(id = 1:3, m = c(0, 1, 1), m2 = c(1e-10, 1, 1))
  x <- sampling_design() |> draw(n = 1, method = "pps_brewer", mos = m)
  y <- sampling_design() |> draw(n = 1, method = "pps_brewer", mos = m2)
  result <- suppressWarnings(
    compare_designs(x, y, frame, key = id, level = "expectations"),
    classes = "samplyr_warning_mos_zero"
  )
  expect_identical(result$verdict, "differ")
  expect_identical(result$checks$check, c("expectations", "coverage"))
  expect_identical(result$checks$status, c("agree", "differ"))
  expect_match(result$checks$detail[[2]], "1 unit with value zero")
  expect_match(result$checks$detail[[2]], "1 in x and 0 in y", fixed = TRUE)
  expect_match(result$checks$detail[[2]], "\"1\"", fixed = TRUE)
  expect_identical(result$units$agree, c(FALSE, TRUE, TRUE))
  expect_identical(result$units$rel_diff[[1]], NA_real_)
  expect_identical(
    result$specification$status[result$specification$aspect == "mos"],
    "differ"
  )

  # Equal zeros cover the same units.
  frame$m2 <- frame$m
  same <- suppressWarnings(
    compare_designs(x, y, frame, key = id, level = "expectations"),
    classes = "samplyr_warning_mos_zero"
  )
  expect_identical(same$verdict, "agree")
  expect_identical(same$checks$status, c("agree", "agree"))
  expect_identical(
    same$specification$status[same$specification$aspect == "mos"],
    "proportional"
  )
})

test_that("approximate probabilities are compared as targets", {
  flat <- data.frame(id = 1:20, size = rep(1:4, 5))
  sps <- sampling_design() |> draw(n = 4, method = "pps_sps", mos = size)
  result <- compare_designs(
    sps,
    sps,
    flat,
    key = id,
    level = "expectations",
    allow_approximate = TRUE
  )
  expect_identical(result$verdict, "agree")
  expect_identical(result$expectation_quality, "approximate")
  expect_identical(result$checks$check, c("expectations", "target_coverage"))
  text <- comparison_text(result)
  expect_match(text, "\n  target_coverage  agree", fixed = TRUE)
  expect_match(
    text,
    "First-order inclusion probability targets agree on this frame.",
    fixed = TRUE
  )
  expect_match(text, "only approximately", fixed = TRUE)

  brewer <- sampling_design() |> draw(n = 4, method = "pps_brewer", mos = size)
  exact <- compare_designs(
    brewer,
    brewer,
    flat,
    key = id,
    level = "expectations"
  )
  expect_identical(exact$expectation_quality, "exact")
  expect_identical(exact$checks$check, c("expectations", "coverage"))
  expect_no_match(
    paste(capture.output(print(exact)), collapse = "\n"),
    "targets",
    fixed = TRUE
  )
  allocation <- compare_designs(brewer, brewer, flat, key = id)
  expect_identical(allocation$expectation_quality, NA_character_)
})

## Aspects the probabilities cannot see

test_that("a control sort is listed although the probabilities agree", {
  sorted <- sampling_design() |>
    stratify_by(region) |>
    draw(
      n = 3,
      method = "pps_systematic",
      mos = households,
      control = c(province, commune)
    )
  unsorted <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 3, method = "pps_systematic", mos = households)
  result <- compare_designs(
    sorted,
    unsorted,
    bfa_eas,
    key = ea_id,
    level = "expectations"
  )
  expect_identical(result$verdict, "agree")
  spec <- result$specification
  expect_identical(spec$aspect, c("method", "mos", "control"))
  expect_identical(spec$x[[3]], "c(province, commune)")
  expect_identical(spec$y[[3]], NA_character_)
  expect_identical(spec$status[[3]], "differ")
  text <- comparison_text(result)
  expect_match(
    text,
    "\nOutside the verdict\n  control  province, commune  none$"
  )
  expect_no_match(text, "does not spread", fixed = TRUE)
})

test_that("the order and the kind of a sort are compared as written", {
  sort_by <- function(control) {
    sampling_design() |>
      draw(
        n = 3,
        method = "pps_systematic",
        mos = households,
        control = {{ control }}
      )
  }
  nested <- sort_by(c(province, commune))
  spec <- compare_specifications(nested, sort_by(c(commune, province)), bfa_eas)
  expect_identical(spec$y[[3]], "c(commune, province)")
  expect_identical(spec$status[[3]], "differ")
  spec <- compare_specifications(
    nested,
    sort_by(serp(province, commune)),
    bfa_eas
  )
  expect_identical(spec$y[[3]], "serp(province, commune)")
  expect_identical(spec$status[[3]], "differ")
  spec <- compare_specifications(nested, nested, bfa_eas)
  expect_identical(spec$status[[3]], "same")
})

test_that("a sort that cannot spread the sample is named in print", {
  brewer <- sampling_design() |>
    draw(
      n = 3,
      method = "pps_brewer",
      mos = households,
      control = c(province, commune)
    )
  plain <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = households)
  result <- compare_designs(brewer, plain, bfa_eas, key = ea_id)
  expect_identical(
    result$specification$status,
    c("same", "same", "differ")
  )
  text <- comparison_text(result)
  expect_match(
    text,
    paste0(
      "\n  control  province, commune  none\n",
      "           the sort does not spread a pps_brewer sample$"
    )
  )
})

test_that("balancing, spatial spread and permanent random numbers are listed", {
  cube <- function(aux) {
    sampling_design() |>
      draw(n = 20, method = "cube", mos = households, aux = {{ aux }})
  }
  spec <- compare_specifications(
    cube(c(population, bound(region))),
    cube(population),
    bfa_eas
  )
  expect_identical(spec$aspect, c("method", "mos", "aux"))
  expect_identical(spec$x[[3]], "c(population, bound(region))")
  expect_identical(spec$y[[3]], "population")
  expect_identical(spec$status[[3]], "differ")

  spatial <- sampling_design() |>
    draw(n = 20, method = "lpm2", spread = c(longitude, latitude))
  spec <- compare_specifications(spatial, spatial, bfa_eas)
  expect_identical(spec$aspect, c("method", "mos", "spread"))
  expect_identical(spec$x[[3]], "c(longitude, latitude)")
  expect_identical(spec$status[[3]], "same")

  coordinated <- sampling_design() |>
    draw(n = 20, method = "bernoulli", prn = u)
  independent <- sampling_design() |> draw(n = 20, method = "bernoulli")
  spec <- compare_specifications(coordinated, independent, bfa_eas)
  expect_identical(spec$aspect, c("method", "mos", "prn"))
  expect_identical(spec$x[[3]], "u")
  expect_identical(spec$y[[3]], NA_character_)
})

test_that("a stage with none of these aspects lists method and size only", {
  plain <- sampling_design() |>
    draw(n = 3, method = "pps_brewer", mos = households)
  expect_identical(
    compare_specifications(plain, plain, bfa_eas)$aspect,
    c("method", "mos")
  )
})

## Designs that can select a unit more than once

compare_hits_frame <- function() {
  data.frame(id = 1:6, size = c(1, 1, 2, 4, 8, 16))
}

test_that("two designs with repeated hits are compared on expected hits", {
  frame <- compare_hits_frame()
  expect_identical(sum(frame$size), 32)
  multinomial <- sampling_design() |>
    draw(n = 4, method = "pps_multinomial", mos = size)
  chromy <- sampling_design() |>
    draw(n = 4, method = "pps_chromy", mos = size)
  same <- compare_designs(
    multinomial,
    chromy,
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(same$verdict, "agree")
  expect_identical(
    same$expectation_kind,
    c(x = "expected_hits", y = "expected_hits")
  )
  # Oracle: closed form, n * size / total with a unit at two hits.
  expect_identical(same$units$expectation_x, 4 * frame$size / 32)
  expect_identical(same$units$expectation_y, 4 * frame$size / 32)
  expect_identical(max(same$units$expectation_x), 2)
  text <- comparison_text(same)
  expect_match(text, "Expected hits agree on this frame.", fixed = TRUE)
  # A shared kind is named by the heading alone.
  expect_no_match(text, "kind", fixed = TRUE)
  expect_match(
    text,
    "\nOutside the verdict\n  method  pps_multinomial  pps_chromy$"
  )

  # Half the sample size halves every value.
  half <- sampling_design() |>
    draw(n = 2, method = "pps_chromy", mos = size)
  less <- compare_designs(
    multinomial,
    half,
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(less$verdict, "differ")
  expect_identical(less$units$agree, rep(FALSE, 6))
  expect_identical(less$units$abs_diff, 2 * frame$size / 32)
  expect_identical(less$units$rel_diff, rep(0.5, 6))
  expect_identical(
    less$checks$detail[less$checks$check == "expectations"],
    "6 units, 6 differ. Largest absolute difference 1, largest relative difference 0.5."
  )
  expect_match(
    comparison_text(less),
    "Expected hits differ on this frame.",
    fixed = TRUE
  )
})

test_that("the kind of expectation stays outside the verdict", {
  # Equal units: 3 draws from 6 give 0.5 with and without replacement.
  frame <- compare_hits_frame()
  with <- sampling_design() |> draw(n = 3, method = "srswr")
  without <- sampling_design() |> draw(n = 3)
  result <- compare_designs(
    with,
    without,
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(
    as.list(result$checks),
    list(
      stage = c(NA_integer_, NA_integer_),
      check = c("expectations", "coverage"),
      status = c("agree", "agree"),
      x = c(NA_character_, NA_character_),
      y = c(NA_character_, NA_character_),
      detail = c(
        paste(
          "6 units, 0 differ. Largest absolute difference 0,",
          "largest relative difference 0."
        ),
        "No unit has a positive value in one design only."
      )
    )
  )
  expect_identical(result$verdict, "agree")
  expect_identical(
    result$expectation_kind,
    c(x = "expected_hits", y = "inclusion_probability")
  )
  expect_identical(result$units$expectation_x, rep(0.5, 6))
  expect_identical(result$units$expectation_y, rep(0.5, 6))
  text <- comparison_text(result)
  expect_match(
    text,
    "First-order expectations agree on this frame.",
    fixed = TRUE
  )
  expect_match(
    text,
    "\n  kind    expected_hits  inclusion_probability$"
  )

  swapped <- compare_designs(
    without,
    with,
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(
    swapped$expectation_kind,
    c(x = "inclusion_probability", y = "expected_hits")
  )
  expect_match(
    comparison_text(swapped),
    "\n  kind    inclusion_probability  expected_hits$"
  )

  # Two designs without replacement keep their heading, which names the kind.
  plain <- compare_designs(
    without,
    without,
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(
    plain$expectation_kind,
    c(x = "inclusion_probability", y = "inclusion_probability")
  )
  text <- comparison_text(plain)
  expect_match(
    text,
    "First-order inclusion probabilities agree on this frame.",
    fixed = TRUE
  )
  expect_no_match(text, "Kind of expectation", fixed = TRUE)

  # The allocation level does not look at the kind.
  allocation <- compare_designs(with, without, frame)
  expect_identical(allocation$verdict, "agree")
  expect_identical(
    allocation$expectation_kind,
    c(x = NA_character_, y = NA_character_)
  )
  expect_no_match(comparison_text(allocation), "Kind of expectation")
})

# Oracle: closed form. Three multinomial draws give 3 * size / 32, so the
# unit of size 16 expects 1.5 hits. Without replacement, the units of size
# 8 and 16 are certain and one draw is left for the four others, of total
# size 8.
test_that("designs of two kinds differ where their values differ", {
  frame <- compare_hits_frame()
  x <- 3 * frame$size / 32
  y <- c(frame$size[1:4] / 8, 1, 1)
  result <- compare_designs(
    sampling_design() |> draw(n = 3, method = "pps_multinomial", mos = size),
    sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = size, certainty_size = 8),
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(result$verdict, "differ")
  expect_identical(result$units$expectation_x, x)
  expect_identical(result$units$expectation_y, y)
  expect_identical(result$units$abs_diff, abs(x - y))
  expect_identical(result$units$rel_diff, abs(x - y) / pmax(x, y))
  expect_identical(result$units$agree, rep(FALSE, 6))
  expect_identical(max(result$units$abs_diff), 0.5)
  expect_identical(
    result$expectation_kind,
    c(x = "expected_hits", y = "inclusion_probability")
  )
  expect_match(
    comparison_text(result),
    "First-order expectations differ on this frame.",
    fixed = TRUE
  )
})

test_that("expectation differences are kept above one", {
  diff <- expectation_differences(
    c(2, 1.5, 0),
    c(2, 1, 0.5),
    atol = 1e-8,
    rtol = 0
  )
  expect_identical(diff$agree, c(TRUE, FALSE, FALSE))
  expect_identical(diff$abs_diff, c(0, 0.5, 0.5))
  expect_identical(diff$rel_diff, c(0, 0.5 / 1.5, NA))
  expect_identical(diff$n_coverage, 1L)
})

test_that("different tiers are unresolved for every kind", {
  on.exit(sondage::unregister_method("compare_hits_approx"), add = TRUE)
  sondage::register_method(
    "compare_hits_approx",
    type = "wr",
    sample_fn = function(pik, n = NULL, prn = NULL, ...) {
      n <- as.integer(round(sum(pik)))
      sample.int(length(pik), n, replace = TRUE, prob = pik)
    },
    probabilities = "approximate"
  )
  frame <- compare_hits_frame()
  exact_hits <- sampling_design() |>
    draw(n = 4, method = "pps_multinomial", mos = size)
  approximate_hits <- sampling_design() |>
    draw(n = 4, method = "pps_compare_hits_approx", mos = size)
  sps <- sampling_design() |> draw(n = 2, method = "pps_sps", mos = size)
  compare <- function(x, y) {
    compare_designs(
      x,
      y,
      frame,
      key = id,
      level = "expectations",
      allow_approximate = TRUE
    )
  }

  for (pair in list(
    list(exact_hits, sps),
    list(exact_hits, approximate_hits)
  )) {
    mixed <- compare(pair[[1]], pair[[2]])
    expect_identical(mixed$verdict, "unresolved")
    expect_identical(mixed$checks$status, "unresolved")
    expect_match(
      mixed$checks$detail,
      "x has exact expectations and y approximate",
      fixed = TRUE
    )
  }
  expect_identical(
    compare(exact_hits, sps)$expectation_kind,
    c(x = "expected_hits", y = "inclusion_probability")
  )

  # Both approximate: the heading names targets, by kind.
  hits <- compare(approximate_hits, approximate_hits)
  expect_identical(hits$verdict, "agree")
  expect_identical(hits$expectation_quality, "approximate")
  expect_match(
    comparison_text(hits),
    "Expected hit targets agree on this frame.",
    fixed = TRUE
  )
  two_kinds <- compare(approximate_hits, sps)
  expect_identical(two_kinds$expectation_quality, "approximate")
  expect_identical(two_kinds$verdict, "differ")
  expect_match(
    comparison_text(two_kinds),
    "First-order expectation targets differ on this frame.",
    fixed = TRUE
  )
})

## Stages below a stage that can select a unit more than once

# Two blocks of four units, of sizes 8 and 56.
compare_blocks_frame <- function() {
  data.frame(
    id = 1:8,
    block = rep(c("p", "q"), each = 4),
    block_size = rep(c(8, 56), each = 4)
  )
}

compare_blocks_design <- function(method, n_blocks = 4, n_units = 2) {
  sampling_design() |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = n_blocks, method = method, mos = block_size) |>
    add_stage() |>
    draw(n = n_units)
}

test_that("expectations are compared below a stage with repeated hits", {
  frame <- compare_blocks_frame()
  # Oracle: closed form, (4 * block size / 64) hits times 2 of 4 units.
  expected <- 4 * frame$block_size / 64 * 2 / 4
  same <- compare_designs(
    compare_blocks_design("pps_multinomial"),
    compare_blocks_design("pps_chromy"),
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(same$verdict, "agree")
  expect_identical(same$units$expectation_x, expected)
  expect_identical(same$units$expectation_y, expected)
  expect_identical(max(same$units$expectation_x), 1.75)
  expect_identical(
    same$expectation_kind,
    c(x = "expected_hits", y = "expected_hits")
  )

  # One unit per hit in place of two halves every value.
  less <- compare_designs(
    compare_blocks_design("pps_multinomial"),
    compare_blocks_design("pps_chromy", n_units = 1),
    frame,
    key = id,
    level = "expectations"
  )
  expect_identical(less$verdict, "differ")
  expect_identical(less$units$agree, rep(FALSE, 8))
  expect_identical(less$units$abs_diff, expected / 2)
  expect_identical(less$units$rel_diff, rep(0.5, 8))
})

test_that("pools below repeated hits are described for one hit", {
  frame <- compare_blocks_frame()
  same <- compare_designs(
    compare_blocks_design("pps_multinomial"),
    compare_blocks_design("pps_chromy"),
    frame
  )
  expect_identical(same$verdict, "agree")
  expect_identical(same$checks$stage, c(1L, 1L, 1L, 2L, 2L, 2L))
  expect_identical(same$checks$check, rep(c("units", "pools", "targets"), 2))
  expect_identical(same$checks$status, rep("agree", 6))
  # One pool for the blocks, then one per candidate block, with the sample size
  # and the expected size of a single hit of that block.
  expect_identical(
    as.list(same$pools),
    list(
      stage = c(1L, 2L, 2L),
      pool_key = c(NA, "p", "q"),
      N = c(2, 4, 4),
      n_target_x = c(4, 2, 2),
      n_target_y = c(4, 2, 2),
      n_expected_x = c(4, 2, 2),
      n_expected_y = c(4, 2, 2),
      agree = c(TRUE, TRUE, TRUE)
    )
  )

  # A different second-stage sample size is reported on every pool of stage 2.
  second <- compare_designs(
    compare_blocks_design("pps_multinomial"),
    compare_blocks_design("pps_multinomial", n_units = 1),
    frame
  )
  expect_identical(second$verdict, "differ")
  expect_identical(
    second$checks$status,
    c("agree", "agree", "agree", "agree", "agree", "differ")
  )
  expect_identical(second$pools$agree, c(TRUE, FALSE, FALSE))
  expect_identical(second$pools$n_target_y, c(4, 1, 1))

  # A different first-stage sample size is reported on the pool of stage 1 only.
  first <- compare_designs(
    compare_blocks_design("pps_multinomial"),
    compare_blocks_design("pps_systematic_mr", n_blocks = 2),
    frame
  )
  expect_identical(first$verdict, "differ")
  expect_identical(
    first$checks$status,
    c("agree", "agree", "differ", "agree", "agree", "agree")
  )
  expect_identical(first$pools$agree, c(FALSE, TRUE, TRUE))
  expect_identical(first$pools$n_expected_y, c(2, 2, 2))
})

test_that("both levels are unresolved for a register with no units", {
  design <- sampling_design() |> draw(n = 2)
  empty <- data.frame(id = integer())
  for (level in c("allocation", "expectations")) {
    result <- compare_designs(design, design, empty, key = id, level = level)
    expect_identical(result$verdict, "unresolved", info = level)
    expect_identical(result$checks$detail, "The register has no units.")
  }
  expect_identical(
    nrow(compare_designs(design, design, empty, key = id)$pools),
    0L
  )
  # A sample size named by stratum has no stratum to be checked against.
  named <- sampling_design() |> stratify_by(h) |> draw(n = c(a = 1, b = 1))
  empty_strata <- data.frame(id = integer(), h = character())
  for (level in c("allocation", "expectations")) {
    result <- compare_designs(
      named,
      named,
      empty_strata,
      key = id,
      level = level
    )
    expect_identical(result$verdict, "unresolved", info = level)
  }
  expect_identical(
    nrow(exante_expectation(named, empty_strata, key = id)),
    0L
  )
  # The expectations themselves stay a typed empty table.
  resolved <- exante_expectation(design, empty, key = id)
  expect_identical(nrow(resolved), 0L)
  expect_type(resolved$expectation, "double")
})

test_that("a comparison is unresolved for rejections that depend on the frame", {
  # Each error is raised the same way by execute() on this frame, so the
  # comparison reports it and does not fail.
  e <- 5e-11
  cases <- list(
    samplyr_error_certainty_zero_probability = list(
      design = sampling_design() |>
        draw(n = 2, method = "pps_brewer", mos = size, certainty_size = 50),
      frame = data.frame(id = 1:4, size = c(100, 100, 1, 1))
    ),
    samplyr_error_alloc_min_infeasible = list(
      design = sampling_design() |>
        stratify_by(s, alloc = "proportional") |>
        draw(n = 4, min_n = 2),
      frame = data.frame(id = 1:30, s = rep(c("a", "b", "c"), each = 10))
    ),
    samplyr_error_alloc_max_infeasible = list(
      design = sampling_design() |>
        stratify_by(s, alloc = "proportional") |>
        draw(n = 5, max_n = 1),
      frame = data.frame(id = 1:30, s = rep(c("a", "b", "c"), each = 10))
    ),
    samplyr_error_chance_rounding = list(
      design = sampling_design() |>
        draw(n = 5, method = "cube", mos = size, aux = x1),
      frame = data.frame(
        id = 1:6,
        size = c(rep(1, 5), 5 * e / (1 - 5 * e)),
        x1 = c(0.2, 0.5, 0.9, 0.1, 0.7, 0.4)
      )
    )
  )
  reached <- character(0)
  for (class in names(cases)) {
    case <- cases[[class]]
    expect_error(
      execute(case$design, case$frame, seed = 1),
      class = class
    )
    for (level in c("allocation", "expectations")) {
      result <- compare_designs(
        case$design,
        case$design,
        case$frame,
        key = id,
        level = level
      )
      expect_identical(result$verdict, "unresolved")
      expect_match(result$checks$detail, "^x: .+ y: ")
      reached <- c(reached, paste(class, level))
    }
  }
  expect_setequal(
    reached,
    paste(rep(names(cases), each = 2), c("allocation", "expectations"))
  )
  expect_setequal(
    comparison_unresolved_classes,
    c(
      "samplyr_error_exante_unsupported",
      "samplyr_error_exante_approximate",
      "samplyr_error_size_capped",
      "samplyr_error_stage_parent_id",
      "samplyr_error_prn_shared",
      "samplyr_error_mos_zero_sum",
      "samplyr_error_mos_too_few_positive",
      "samplyr_error_reserve_unsettled",
      names(cases)
    )
  )

  # Certainty units that fill a pool stop execution with an error unless
  # allowed, and the preview gives the same requirement.
  full <- data.frame(id = 1:2, size = c(100, 100))
  over <- sampling_design() |>
    draw(n = 1, method = "pps_brewer", mos = size, certainty_size = 50)
  expect_error(
    execute(over, full, seed = 1),
    class = "samplyr_error_certainty_overflow"
  )
  expect_error(
    exante_expectation(over, full, key = id),
    "Execution also stops with an error",
    class = "samplyr_error_exante_unsupported"
  )
})

## The checks store each design's figures, and the print shows them

test_that("each check contains the counts and sample sizes of both designs", {
  frame <- compare_frame()
  two_stage <- function(n1, n2, reserve = NULL) {
    sampling_design() |>
      add_stage() |>
      stratify_by(region) |>
      cluster_by(district) |>
      draw(n = n1) |>
      add_stage() |>
      draw(n = n2, reserve = reserve)
  }
  result <- compare_designs(
    two_stage(2, 3),
    two_stage(2, 4),
    frame,
    key = compound
  )
  checks <- result$checks
  n_districts <- as.character(dplyr::n_distinct(frame$district))
  n_regions <- as.character(dplyr::n_distinct(frame$region))
  expect_identical(
    checks$x[checks$stage == 1L],
    c(
      n_districts,
      n_regions,
      as.character(2L * dplyr::n_distinct(frame$region))
    )
  )
  expect_identical(checks$y[checks$stage == 1L], checks$x[checks$stage == 1L])
  # A later stage gives its sample size per pool, as in the pools table.
  pools_2 <- result$pools[result$pools$stage == 2L, ]
  expect_identical(
    checks[checks$stage == 2L & checks$check == "targets", c("x", "y")],
    tibble::tibble(
      x = format(unique(pools_2$n_target_x)),
      y = format(unique(pools_2$n_target_y))
    )
  )
  expect_identical(
    checks$status[checks$check == "targets"],
    c("agree", "differ")
  )
})

test_that("format() is what print() shows, at every width", {
  result <- compare_designs(
    sampling_design() |> stratify_by(region) |> draw(n = 20),
    sampling_design() |>
      stratify_by(region) |>
      draw(
        n = 20,
        method = "lpm2",
        mos = households,
        spread = c(longitude, latitude)
      ),
    bfa_eas,
    key = ea_id
  )
  set.seed(3)
  before <- .Random.seed
  shown <- withVisible(printed <- capture.output(print(result)))
  expect_identical(.Random.seed, before)
  expect_identical(printed, format(result))
  for (w in c(40L, 60L, 80L)) {
    lines <- withr::with_options(list(width = w), format(result))
    expect_true(all(nchar(lines) <= w), label = w)
    # Narrow or wide, both designs' values reach the print.
    expect_true(any(grepl("longitude, latitude", lines, fixed = TRUE)))
  }
  expect_identical(
    withr::with_options(list(width = 60L), format(result))[9:12],
    c(
      "Outside the verdict",
      "  method   srswor  lpm2",
      "  mos      none    households",
      "  spread   none    longitude, latitude"
    )
  )
})
