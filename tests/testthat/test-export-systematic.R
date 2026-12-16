## Systematic stages

test_that("a systematic stage is reported as an approximated variance", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    region = rep(c("North", "South"), each = 200),
    mos = 1 + seq_len(400) %% 9
  )
  systematic <- sampling_design() |>
    add_stage("Households") |>
    stratify_by(region) |>
    draw(n = 50, method = "systematic") |>
    execute(frame, seed = 1)

  expect_warning(
    result <- as_svydesign(systematic),
    class = "samplyr_warning_systematic_variance"
  )
  # The stage is named, and the approximated estimator is linearization.
  svy_warning <- conditionMessage(
    tryCatch(as_svydesign(systematic), warning = function(w) w)
  )
  expect_match(svy_warning, "Households")
  expect_match(svy_warning, "simple random sampling")
  expect_match(svy_warning, "period that matches the sampling interval")
  expect_false(grepl("[0-9]%", svy_warning))

  # Acknowledged, and an error.
  expect_no_warning(
    as_svydesign(systematic, systematic_variance = "approximate")
  )
  expect_error(
    as_svydesign(systematic, systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )

  # The decision is inspectable afterwards.
  recorded <- attr(result, "samplyr_systematic_variance")
  expect_identical(recorded$approximation, "srswor")
  expect_identical(recorded$acknowledged, "warn")
  expect_match(recorded$stages, "Households")
})

test_that("replicate weights are reported not to reproduce a systematic stage", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    region = rep(c("North", "South"), each = 200),
    mos = 1 + seq_len(400) %% 9
  )
  systematic <- sampling_design() |>
    add_stage("Households") |>
    stratify_by(region) |>
    draw(n = 50, method = "systematic") |>
    execute(frame, seed = 1)

  expect_warning(
    result <- as_svrepdesign(systematic, type = "JKn"),
    class = "samplyr_warning_systematic_variance"
  )
  # The condition describes the replicate estimator, not the linearization one.
  rep_warning <- conditionMessage(
    tryCatch(as_svrepdesign(systematic, type = "JKn"), warning = function(w) w)
  )
  expect_match(rep_warning, "Households")
  expect_match(rep_warning, "replicate weights")
  expect_false(grepl("simple random sampling", rep_warning, fixed = TRUE))
  expect_match(rep_warning, "period that matches the sampling interval")

  # Naming a type is not an acknowledgement, whichever type it is.
  for (type in c("auto", "bootstrap", "subbootstrap", "mrbbootstrap")) {
    expect_warning(
      suppressWarnings(
        as_svrepdesign(systematic, type = type),
        classes = "samplyr_warning_replicate_wr_first_stage"
      ),
      class = "samplyr_warning_systematic_variance"
    )
  }

  # Only the acknowledgement silences it, and "error" stops with an error.
  expect_no_warning(
    as_svrepdesign(
      systematic,
      type = "JKn",
      systematic_variance = "approximate"
    )
  )
  expect_error(
    as_svrepdesign(systematic, type = "JKn", systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )

  # The decision is inspectable afterwards, and names this export's estimator.
  recorded <- attr(result, "samplyr_systematic_variance")
  expect_identical(recorded$approximation, "generic_replicates")
  expect_identical(recorded$acknowledged, "warn")
  expect_match(recorded$stages, "Households")
})

test_that("the replicate warning is confined to what it approximates", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    region = rep(c("North", "South"), each = 200),
    mos = 1 + seq_len(400) %% 9
  )

  # Equal probability but not systematic.
  expect_no_warning(as_svrepdesign(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 50) |>
      execute(frame, seed = 1),
    type = "JKn"
  ))

  # A census stage has nothing to misstate. Its PSUs are strata of their
  # stage-2 units, which JKn resamples.
  clustered <- data.frame(
    id = seq_len(400),
    psu = rep(seq_len(40), each = 10)
  )
  census_stage <- sampling_design() |>
    add_stage("PSUs") |>
    cluster_by(psu) |>
    draw(n = 40, method = "systematic") |>
    add_stage("Elements") |>
    draw(n = 5) |>
    execute(clustered, seed = 1)
  # Only survey's own warnings are muffled, so the class under test surfaces.
  without_survey_warnings <- function(expr) {
    withCallingHandlers(expr, warning = function(w) {
      if (!inherits(w, "samplyr_warning_systematic_variance")) {
        invokeRestart("muffleWarning")
      }
    })
  }
  expect_no_warning(
    without_survey_warnings(as_svrepdesign(census_stage, type = "JKn")),
    class = "samplyr_warning_systematic_variance"
  )
  # The muffler is not what makes that pass: it lets the class through.
  expect_warning(
    without_survey_warnings(as_svrepdesign(
      sampling_design() |>
        cluster_by(psu) |>
        draw(n = 20, method = "systematic") |>
        execute(clustered, seed = 1),
      type = "JK1"
    )),
    class = "samplyr_warning_systematic_variance"
  )

  # An export with no systematic stage records no approximation.
  plain <- as_svrepdesign(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 50) |>
      execute(frame, seed = 1),
    type = "JKn"
  )
  expect_null(attr(plain, "samplyr_systematic_variance")$approximation)
})

test_that("the replicate error comes before the conversion", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    region = rep(c("North", "South"), each = 200)
  )
  # survey also stops with an error on unstratified JKn. The error shows which
  # check ran first.
  unstratified <- sampling_design() |>
    draw(n = 50, method = "systematic") |>
    execute(frame, seed = 1)
  # The default warns on the way past, which is not what this asserts.
  cnd <- expect_error(
    as_svrepdesign(unstratified, type = "JKn"),
    class = "samplyr_error_svrep_conversion_failed"
  )
  expect_identical(condition_header(cnd), "as_svrepdesign")
  expect_error(
    as_svrepdesign(unstratified, type = "JKn", systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )

  # A near miss is a stray argument, not partial-matched or sent to survey.
  systematic <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 50, method = "systematic") |>
    execute(frame, seed = 1)
  expect_error(
    as_svrepdesign(systematic, type = "JKn", systematic_varianc = "error"),
    class = "samplyr_error_unknown_argument"
  )
  expect_error(
    as_svrepdesign(systematic, type = "JKn", systematic_variance = "nonsense"),
    class = "samplyr_error_survey_argument"
  )
})

test_that("the systematic warning is confined to what it approximates", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    region = rep(c("North", "South"), each = 200),
    mos = 1 + seq_len(400) %% 9
  )

  # An equal-probability design that is not systematic.
  expect_no_warning(as_svydesign(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 50) |>
      execute(frame, seed = 1)
  ))

  # pps_systematic is approximated by Brewer's formula, named in the condition.
  pps_sys <- sampling_design() |>
    draw(n = 50, method = "pps_systematic", mos = mos) |>
    execute(frame, seed = 1)
  w <- tryCatch(as_svydesign(pps_sys), warning = identity)
  expect_s3_class(w, "samplyr_warning_systematic_variance")
  expect_match(conditionMessage(w), "Brewer", fixed = TRUE)
  expect_identical(
    attr(
      as_svydesign(pps_sys, systematic_variance = "approximate"),
      "samplyr_systematic_variance"
    )$approximation,
    "brewer"
  )

  # A census pps_systematic stage has nothing to approximate.
  expect_no_warning(as_svydesign(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 200, method = "pps_systematic", mos = mos) |>
      execute(frame, seed = 1)
  ))

  # A census stage contributes no variance for the approximation to misstate.
  expect_no_warning(as_svydesign(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 200, method = "systematic") |>
      execute(frame, seed = 1)
  ))
})

test_that("a systematic phase one is named even though the sample is not", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    psu = rep(seq_len(40), each = 10),
    region = rep(c("North", "South"), each = 200)
  )
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 20, method = "systematic") |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(psu) |>
    cluster_by(id) |>
    draw(n = 2) |>
    execute(phase1, seed = 2)

  # The approximation enters through a design that the sample does not contain.
  warning_text <- conditionMessage(
    tryCatch(as_svydesign(phase2), warning = function(w) w)
  )
  expect_match(warning_text, "phase 1")
  expect_no_warning(
    as_svydesign(phase2, systematic_variance = "approximate")
  )
})

test_that("single-stage pps export skips systematic check on dropped later stages", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(paste0("p", 1:10), each = 4),
    ssu = seq_len(40),
    mos = rep(seq(10, 100, by = 10), each = 4),
    y = seq_len(40) * 3
  )
  two_stage <- function(n2) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 4, method = "pps_sampford", mos = mos) |>
      add_stage() |>
      draw(n = n2, method = "systematic") |>
      execute(frame, seed = 12)
  }
  # A pps matrix needs one row per PSU, so stage 2 selects one unit per PSU,
  # which is also a draw that does not depend on the frame order.
  s <- two_stage(1)
  jip <- joint_expectation(s, frame, stages = 1)[[1L]]

  classes <- character()
  svy <- withCallingHandlers(
    as_svydesign(s, pps = survey::ppsmat(jip), systematic_variance = "error"),
    warning = function(w) {
      classes <<- c(classes, class(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_s3_class(svy, "survey.design")
  expect_true("samplyr_warning_pps_single_stage" %in% classes)
  expect_false("samplyr_warning_systematic_variance" %in% classes)

  # Keeping all stages with pps = "brewer" still checks a systematic stage 2
  # that draws two units per PSU.
  s <- two_stage(2)
  brewer_classes <- character()
  withCallingHandlers(
    as_svydesign(s, pps = "brewer"),
    warning = function(w) {
      brewer_classes <<- c(brewer_classes, class(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_true("samplyr_warning_systematic_variance" %in% brewer_classes)
  expect_error(
    as_svydesign(s, pps = "brewer", systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )

  # A systematic stage 1 still warns under pps = "overton".
  s_sys1 <- sampling_design() |>
    draw(n = 4, method = "pps_systematic", mos = mos) |>
    execute(unique(frame[c("psu", "mos")]), seed = 12)
  expect_warning(
    as_svydesign(s_sys1, pps = "overton"),
    class = "samplyr_warning_systematic_variance"
  )
})

test_that("a systematic stage counts the drawn units left empty below", {
  skip_if_not_installed("survey")
  # A selects its one EA in full, B and C draw four each systematically. With
  # empty listings, the drawn EAs are the zero rows of the export.
  frame <- data.frame(ea = 1:17, h = c("A", rep(c("B", "C"), each = 8L)))
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85)
  layout <- function(n) {
    sampling_design() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = n, method = "systematic") |>
      add_stage() |>
      draw(n = 3, on_empty = "silent")
  }
  design <- layout(c(A = Inf, B = 4, C = 4))
  drawn <- execute(design, frame, stages = 1, seed = 12)
  one_each <- c(1L, drawn$ea[drawn$h == "B"][1], drawn$ea[drawn$h == "C"][1])
  listings <- list(
    all_drawn_empty = subset(listing, ea == 1L),
    one_kept_per_stratum = subset(listing, ea %in% one_each)
  )
  export <- function(s, type, policy) {
    if (identical(type, "linearization")) {
      as_svydesign(s, systematic_variance = policy)
    } else {
      as_svrepdesign(
        s,
        type = type,
        replicates = 10,
        systematic_variance = policy
      )
    }
  }
  types <- c("linearization", "JKn", "bootstrap", "rwyb", "gen_boot")
  for (layout_name in names(listings)) {
    for (digest in c("none", "summary")) {
      s <- suppressWarnings(execute(
        design,
        list(frame, listings[[layout_name]]),
        seed = 12,
        frame_digest = digest
      ))
      report <- variance_estimators(s)
      expect_match(
        report$class[report$estimator == "Taylor linearization"],
        "samplyr_warning_systematic_variance",
        fixed = TRUE
      )
      for (type in types) {
        label <- paste(layout_name, digest, type)
        warned <- withr::with_seed(1, ve_capture(export(s, type, "warn")))
        expect_true(
          "samplyr_warning_systematic_variance" %in% warned$warnings,
          info = label
        )
        refused <- withr::with_seed(1, ve_capture(export(s, type, "error")))
        expect_identical(
          refused$error,
          "samplyr_error_systematic_variance",
          info = label
        )
        quiet <- withr::with_seed(1, ve_capture(export(s, type, "approximate")))
        expect_identical(quiet$error, NA_character_, info = label)
        expect_false(
          "samplyr_warning_systematic_variance" %in% quiet$warnings,
          info = label
        )
      }
    }
  }
  # A phase 1 whose drawn EAs are empty is named by the two-phase export.
  phase1 <- suppressWarnings(execute(
    design,
    list(frame, listings$all_drawn_empty),
    seed = 12
  ))
  phase2 <- execute(sampling_design() |> draw(n = 2), phase1, seed = 3)
  outcome <- ve_capture(as_svydesign(phase2))
  expect_true("samplyr_warning_systematic_variance" %in% outcome$warnings)
  # Controls: a census and one EA per stratum have nothing to approximate.
  controls <- list(
    census = list(
      layout(c(A = Inf, B = Inf, C = Inf)),
      subset(listing, ea %in% c(1L, 2L, 10L))
    ),
    one_per_stratum = list(
      layout(c(A = 1, B = 1, C = 1)),
      subset(listing, ea <= 3L | ea == 10L)
    )
  )
  for (name in names(controls)) {
    s <- suppressWarnings(execute(
      controls[[name]][[1]],
      list(frame, controls[[name]][[2]]),
      seed = 12
    ))
    outcome <- ve_capture(as_svydesign(s, systematic_variance = "error"))
    expect_identical(outcome$error, NA_character_, info = name)
  }
})

test_that("a generalized two-phase export checks phase 1 at every level", {
  skip_if_not_installed("svrep")
  # Three blocks are drawn systematically in each EA, and one block per EA
  # has people. The variance input keeps the empty blocks.
  areas <- data.frame(ea = 1:8)
  blocks <- data.frame(ea = rep(areas$ea, each = 5L), block = 1:40)
  people <- blocks[rep(seq_len(nrow(blocks)), each = 4L), ]
  people$id <- seq_len(nrow(people))
  design <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(block) |>
    draw(n = 3, method = "systematic") |>
    add_stage() |>
    draw(n = 2, on_empty = "silent")
  first_two <- execute(design, list(areas, blocks), stages = 1:2, seed = 12)
  kept <- first_two$block[!duplicated(first_two$ea)]
  phase1 <- execute(
    design,
    list(areas, blocks, subset(people, block %in% kept)),
    seed = 12
  )
  phase2 <- execute(sampling_design() |> draw(n = 5), phase1, seed = 3)
  for (type in c("gen_boot", "fay_gen_rep")) {
    export <- function(policy) {
      withr::with_seed(
        1,
        ve_capture(as_svrepdesign(
          phase2,
          type = type,
          systematic_variance = policy
        ))
      )
    }
    expect_identical(
      export("error")$error,
      "samplyr_error_systematic_variance",
      info = type
    )
    expect_true(
      "samplyr_warning_systematic_variance" %in% export("warn")$warnings,
      info = type
    )
    quiet <- export("approximate")
    expect_identical(quiet$error, NA_character_, info = type)
    expect_false(
      "samplyr_warning_systematic_variance" %in% quiet$warnings,
      info = type
    )
  }
  cnd <- expect_warning(
    withr::with_seed(1, as_svrepdesign(phase2, type = "gen_boot")),
    class = "samplyr_warning_systematic_variance"
  )
  expect_match(conditionMessage(cnd), "stage 2, phase\\s+1")
})

test_that("an occasion judges a systematic stage on the units it keeps", {
  skip_if_not_installed("survey")
  # The master draws four of six areas systematically, and area 1 has no
  # roster. Each occasion keeps the areas of its panel, area 1 included.
  areas <- data.frame(psu = 1:6)
  roster <- data.frame(psu = rep(2:6, each = 5L), id = 1:25, y = 1:25)
  schedule <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  master <- suppressWarnings(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 4, method = "systematic") |>
      add_stage() |>
      cluster_by(id) |>
      draw(frac = 1, on_empty = "silent") |>
      execute(list(areas, roster), seed = 1, panels = schedule)
  )
  expect_length(attr(master, "metadata")$empty_parents, 1L)
  for (period in 1:2) {
    occasion <- execute(master, period = period)
    for (type in c("linearization", "JK1", "bootstrap", "gen_boot")) {
      export <- function(policy) {
        withr::with_seed(
          1,
          ve_capture(switch(
            type,
            linearization = as_svydesign(
              occasion,
              systematic_variance = policy
            ),
            JK1 = as_svrepdesign(
              occasion,
              type = type,
              systematic_variance = policy
            ),
            as_svrepdesign(
              occasion,
              type = type,
              replicates = 10,
              systematic_variance = policy
            )
          ))
        )
      }
      label <- paste(period, type)
      expect_true(
        "samplyr_warning_systematic_variance" %in% export("warn")$warnings,
        info = label
      )
      expect_identical(
        export("error")$error,
        "samplyr_error_systematic_variance",
        info = label
      )
    }
  }
})
