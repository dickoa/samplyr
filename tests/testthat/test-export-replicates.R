## Replicate designs

test_that("as_svrepdesign produces valid replicate survey object", {
  skip_if_not_installed("survey")

  rep_svy <- as_svrepdesign(fix_strat_prop, type = "auto")
  expect_s3_class(rep_svy, "svyrep.design")

  est <- survey::svymean(~mos, rep_svy)
  expect_true(all(is.finite(coef(est))))
  expect_true(all(is.finite(survey::SE(est))))
})

test_that("as_svrepdesign works for multi-stage non-PPS design", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    district_id = rep(seq_len(12), each = 40),
    ea_id = rep(seq_len(120), each = 4),
    student_id = seq_len(480),
    y = rnorm(480)
  )

  sample <- sampling_design() |>
    add_stage(label = "Districts") |>
    cluster_by(district_id) |>
    draw(n = 6) |>
    add_stage(label = "Schools") |>
    cluster_by(ea_id) |>
    draw(n = 3) |>
    add_stage(label = "Students") |>
    draw(n = 2) |>
    execute(frame, seed = 42)

  expect_warning(
    expect_warning(
      rep_svy <- as_svrepdesign(sample, type = "auto"),
      "Finite population corrections after first stage have been dropped"
    ),
    class = "samplyr_warning_replicate_first_stage_fpc"
  )
  expect_s3_class(rep_svy, "svyrep.design")
})

test_that("as_svrepdesign rejects two-phase samples", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:200,
    region = rep(letters[1:4], each = 50),
    x = rnorm(200)
  )

  design <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 80)

  phase1 <- execute(design, frame, seed = 1)
  phase2 <- execute(design, phase1, seed = 2)

  expect_error(
    as_svrepdesign(phase2),
    class = "samplyr_error_svrep_twophase_unsupported"
  )
})

test_that("subbootstrap reads a PPS first stage as drawn with replacement", {
  skip_if_not_installed("survey")

  warning <- expect_warning(
    rep_svy <- as_svrepdesign(fix_pps_brewer, type = "subbootstrap"),
    class = "samplyr_warning_replicate_wr_first_stage"
  )
  expect_s3_class(rep_svy, "svyrep.design")
  # mrbbootstrap does not support this design, so the advice does not name it.
  expect_no_match(conditionMessage(warning), "mrbbootstrap", fixed = TRUE)
})

test_that("mrbbootstrap is an error for a stage drawn with unequal probabilities", {
  skip_if_not_installed("survey")
  # The method has one fraction per stratum, and the fractions of this stage
  # differ within a stratum.
  expect_error(
    as_svrepdesign(fix_pps_brewer, type = "mrbbootstrap"),
    class = "samplyr_error_svrep_conversion_failed"
  )
  rows <- variance_estimators(fix_pps_brewer)
  expect_identical(
    rows$status[rows$estimator == "Multistage rescaled bootstrap"],
    "unsupported"
  )
})

# Stratum A has one EA, selected in full, whose households are drawn.
# The multistage bootstrap does not resample a stratum of one or the stage
# below it, so its replicates would give that EA a standard error of 0.
test_that("mrbbootstrap is an error for a take-all unit alone in its stratum", {
  skip_if_not_installed("survey")
  eas <- data.frame(
    ea = 1:21,
    st = c("A", rep("B", 20)),
    size = c(40, rep(10, 20))
  )
  frame <- eas[rep(1:21, eas$size), ]
  frame$hh <- seq_len(nrow(frame))
  frame$y <- frame$hh %% 7
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(ea) |>
    draw(n = c(A = 1, B = 5)) |>
    add_stage() |>
    draw(n = 5)
  sample <- execute(design, frame, seed = 3)
  expect_error(
    as_svrepdesign(sample, type = "mrbbootstrap", replicates = 20),
    class = "samplyr_error_svrep_conversion_failed"
  )
  rows <- variance_estimators(design, frame)
  expect_identical(
    rows$status[rows$estimator == "Multistage rescaled bootstrap"],
    "unsupported"
  )
  # Two EAs in every stratum are resampled as before.
  design2 <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 5)
  frame2 <- rbind(
    frame,
    transform(frame[frame$ea == 1, ], ea = 22, hh = hh + 1000)
  )
  sample2 <- execute(design2, frame2, seed = 3)
  expect_no_error(
    as_svrepdesign(sample2, type = "mrbbootstrap", replicates = 20)
  )
})

test_that("replicate warnings name mrbbootstrap only when it replicates", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # The warning names mrbbootstrap exactly when the export succeeds. Stratum
  # A's EAs are certain alone, certain in pairs, or drawn.
  frame <- expand.grid(person = 1:4, hh = 1:4, ea = 1:6)
  three_stage <- function(n) {
    sampling_design() |>
      stratify_by(st) |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 2)
  }
  cases <- list(
    alone = list(a = 1, n = c(A = 1, B = 2), replicates = FALSE),
    pair = list(a = 1:2, n = c(A = 2, B = 2), replicates = TRUE),
    drawn = list(a = 1:3, n = c(A = 2, B = 2), replicates = TRUE)
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    frame$st <- ifelse(frame$ea %in% case$a, "A", "B")
    sample <- execute(three_stage(case$n), frame, seed = 3)
    mrb <- tryCatch(
      as_svrepdesign(sample, type = "mrbbootstrap", replicates = 20),
      samplyr_error_svrep_conversion_failed = function(e) NULL
    )
    expect_identical(!is_null(mrb), case$replicates, info = nm)

    messages <- character()
    for (type in c("JKn", "bootstrap", "subbootstrap", "auto")) {
      withCallingHandlers(
        as_svrepdesign(sample, type = type, replicates = 20),
        warning = function(w) {
          messages <<- c(messages, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
    }
    advice <- grepl("rwyb", messages, fixed = TRUE)
    expect_true(any(advice), info = nm)
    expect_identical(
      unique(grepl("mrbbootstrap", messages[advice], fixed = TRUE)),
      case$replicates,
      info = nm
    )
  }
})

test_that("as_svrepdesign reports that a PPS first stage is treated as with replacement", {
  skip_if_not_installed("survey")

  for (type in c("bootstrap", "JKn")) {
    expect_warning(
      rep <- as_svrepdesign(fix_pps_brewer, type = type),
      "first stage, drawn with \"pps_brewer\", as drawn with replacement",
      class = "samplyr_warning_replicate_wr_first_stage"
    )
    expect_s3_class(rep, "svyrep.design")
  }
})

test_that("unequal probabilities below stage 1 draw no first-stage warning", {
  skip_if_not_installed("survey")
  frame <- test_frame
  frame$unit_mos <- rep(c(3, 9, 5, 12, 7), 24)
  later_pps <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2, method = "pps_brewer", mos = unit_mos) |>
    execute(frame, seed = 1)
  wr_first <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 3, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  for (sample in list(later_pps, wr_first)) {
    expect_no_warning(
      suppressWarnings(
        as_svrepdesign(sample, type = "JKn"),
        classes = c(
          "simpleWarning",
          "samplyr_warning_replicate_first_stage_fpc"
        )
      ),
      class = "samplyr_warning_replicate_wr_first_stage"
    )
  }
})

test_that("a first-stage correction scaling later-stage variance warns", {
  skip_if_not_installed("survey")
  # Every PSU has total 4, so all of the variance comes from stage 2.
  frame <- data.frame(
    psu = rep(1:8, each = 4),
    id = 1:32,
    y = rep(c(0, 0, 2, 2), 8)
  )
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 2)
  sample <- execute(design, frame, seed = 3)
  raised <- function(type) {
    classes <- character(0)
    withCallingHandlers(
      as_svrepdesign(
        sample,
        type = type,
        replicates = replicates_for(type, 20)
      ),
      warning = function(w) {
        classes <<- c(
          classes,
          grep("^samplyr_warning_", class(w), value = TRUE)
        )
        invokeRestart("muffleWarning")
      }
    )
    classes
  }
  for (type in c("auto", "JK1")) {
    expect_identical(raised(type), "samplyr_warning_replicate_first_stage_fpc")
  }
  # A population of 8 units also changes the scale of the bootstrap.
  expect_setequal(
    raised("bootstrap"),
    c(
      "samplyr_warning_replicate_first_stage_fpc",
      "samplyr_warning_bootstrap_scale"
    )
  )
  # The rescaled bootstrap drops the correction instead, reading the first
  # stage as drawn with replacement.
  expect_identical(
    raised("subbootstrap"),
    "samplyr_warning_replicate_wr_first_stage"
  )
  expect_identical(raised("mrbbootstrap"), character(0))

  # The jackknife is the uncorrected one times 1 - 6/8, stage 2 included.
  rep_jk1 <- suppressWarnings(
    as_svrepdesign(sample, type = "JK1"),
    classes = c("samplyr_warning_replicate_first_stage_fpc", "simpleWarning")
  )
  uncorrected <- survey::as.svrepdesign(
    survey::svydesign(
      ids = ~psu,
      weights = ~.weight,
      data = as.data.frame(sample)
    ),
    type = "JK1"
  )
  v_jk1 <- as.numeric(vcov(survey::svytotal(~y, rep_jk1)))
  v_uncorrected <- as.numeric(vcov(survey::svytotal(~y, uncorrected)))
  expect_gt(v_uncorrected, 0)
  expect_equal(v_jk1, v_uncorrected * (1 - 6 / 8))

  report <- variance_estimators(design, frame)
  expect_identical(
    report$status[report$estimator %in% c("Jackknife (JK1)", "Bootstrap")],
    c("approximate", "approximate")
  )

  # A later stage that takes every unit adds no variance.
  census <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 4)
  expect_no_warning(
    suppressWarnings(
      as_svrepdesign(execute(census, frame, seed = 3), type = "JK1"),
      classes = "simpleWarning"
    ),
    class = "samplyr_warning_replicate_first_stage_fpc"
  )
  expect_identical(variance_estimators(census, frame)$status[3], "supported")

  # Four draws with replacement from four units are no census.
  redrawn <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 4, method = "srswr")
  expect_warning(
    suppressWarnings(
      as_svrepdesign(execute(redrawn, frame, seed = 3), type = "JK1"),
      classes = "simpleWarning"
    ),
    class = "samplyr_warning_replicate_first_stage_fpc"
  )
})

test_that("as_survey_rep.tbl_sample returns srvyr replicate object", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")

  rep_tbl <- srvyr::as_survey_rep(fix_strat_prop, type = "auto")
  expect_s3_class(rep_tbl, "tbl_svy")
})

test_that("the replicate warning for a PMR first stage names routes that exist", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:40,
    size = c(rep(5, 30), 40, 60, rep(8, 8)),
    y = 1:40
  )
  design <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size)
  result <- execute(design, frame, seed = 1)

  w <- expect_warning(
    as_svrepdesign(result, type = "bootstrap", replicates = 10),
    class = "samplyr_warning_replicate_wr_first_stage"
  )
  # RWYB does not support minimum replacement: the warning states this and
  # does not offer it as a route.
  expect_match(conditionMessage(w), "\"rwyb\" does not support", fixed = TRUE)
  expect_no_match(conditionMessage(w), "probabilities of every stage")
  expect_match(conditionMessage(w), "random_groups", fixed = TRUE)
  expect_error(
    as_svrepdesign(result, type = "rwyb"),
    class = "samplyr_error_rwyb_method"
  )

  repeated <- execute(design, frame, seed = 1, reps = 5)
  rg <- expect_no_warning(as_svrepdesign(repeated, type = "random_groups"))
  expect_identical(ncol(rg$repweights), 5L)

  ve <- variance_estimators(result)
  note <- ve$note[ve$call == "as_svrepdesign(x, type = \"bootstrap\")"]
  expect_match(note, "dependence between hits", fixed = TRUE)
})

## Replicate types that drop an equal-probability first-stage correction

test_that("BRR, Fay and the rescaled bootstrap disclose a dropped correction", {
  skip_if_slow()
  skip_if_not_installed("survey")
  warned <- function(sample, type, ...) {
    classes <- character(0)
    rep <- withCallingHandlers(
      as_svrepdesign(sample, type = type, ...),
      warning = function(w) {
        classes <<- c(
          classes,
          if (any(grepl("^samplyr_warning_", class(w)))) {
            grep("^samplyr_warning_", class(w), value = TRUE)
          } else {
            conditionMessage(w)
          }
        )
        invokeRestart("muffleWarning")
      }
    )
    list(rep = rep, classes = classes)
  }

  # 60 of 80 units: dropping 1 - 60/80 multiplies the variance by four.
  frame <- data.frame(id = 1:80, y = 1:80)
  design <- sampling_design() |> draw(n = 60)
  sample <- execute(design, frame, seed = 1)
  report <- variance_estimators(design, frame)
  row <- report$estimator == "Rescaled bootstrap"
  expect_identical(report$status[row], "approximate")
  expect_identical(
    report$class[row],
    "samplyr_warning_replicate_wr_first_stage"
  )
  set.seed(5)
  sub <- warned(sample, "subbootstrap", replicates = 4000)
  expect_identical(sub$classes, "samplyr_warning_replicate_wr_first_stage")
  ratio <- as.numeric(vcov(survey::svytotal(~y, sub$rep))) /
    as.numeric(vcov(survey::svytotal(~y, as_svydesign(sample))))
  expect_gt(ratio, 3.5)
  expect_lt(ratio, 4.5)
  for (type in c("bootstrap", "JK1")) {
    expect_identical(
      warned(sample, type, replicates = replicates_for(type, 50))$classes,
      character(0)
    )
  }

  # Two per stratum: survey's own warning is muted behind the classed one.
  frame <- data.frame(st = rep(1:10, each = 3), id = 1:30, y = 1:30)
  design <- sampling_design() |> stratify_by(st) |> draw(n = 2)
  sample <- execute(design, frame, seed = 1)
  report <- variance_estimators(design, frame)
  for (estimator in c(
    "Balanced repeated replication",
    "Fay's balanced repeated replication"
  )) {
    expect_identical(
      report$status[report$estimator == estimator],
      "approximate"
    )
  }
  for (type in c("BRR", "Fay")) {
    expect_identical(
      warned(sample, type)$classes,
      "samplyr_warning_replicate_wr_first_stage"
    )
  }
  expect_identical(warned(sample, "JKn")$classes, character(0))
})

test_that("an explicit compress = FALSE keeps the replicate weights a matrix", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    ea = 1:17,
    h = c("A", rep("B", 8L), rep("C", 8L)),
    size = 5L
  )
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85, y = 1:85)
  design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    draw(n = 3)
  ordinary <- execute(design, list(frame, listing), seed = 12)
  areas <- execute(design, frame, stages = 1, seed = 12)
  areas$status <- ifelse(areas$h == "A", "noninterview", "interview")
  recorded <- execute(
    execute(areas, response_status = status, unit_size = size),
    listing,
    seed = 13
  )
  for (s in list(ordinary, recorded)) {
    for (type in c("JKn", "bootstrap")) {
      export <- function(...) {
        withr::with_seed(
          7,
          suppressWarnings(as_svrepdesign(s, type = type, ...))
        )
      }
      plain <- export(compress = FALSE)
      default <- export()
      expect_true(is.matrix(plain$repweights), info = type)
      expect_s3_class(default$repweights, "repweights_compressed")
      expect_equal(
        unname(weights(plain, "analysis")),
        unname(weights(default, "analysis")),
        info = type
      )
    }
  }
})

test_that("every replicate design can be calibrated", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  # Calibration by default expects compressed replicate weights.
  calibrates <- function(rep, label) {
    total <- sum(weights(rep, type = "sampling"))
    calibrated <- survey::calibrate(
      rep,
      ~g,
      c(`(Intercept)` = total, gv = total / 2)
    )
    expect_s3_class(rep$repweights, "repweights_compressed")
    expect_equal(
      unname(coef(survey::svytotal(~g, calibrated))),
      c(total / 2, total / 2),
      info = label
    )
  }
  frame <- data.frame(
    id = 1:200,
    st = rep(c("a", "b"), each = 100),
    psu = rep(1:40, each = 5),
    y = (1:200) %% 13,
    g = rep(c("u", "v"), 100)
  )
  sample <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  calibrates(
    as_svrepdesign(sample, type = "mrbbootstrap"),
    "mrbbootstrap"
  )
  groups <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 10) |>
    execute(frame, seed = 1, reps = 10)
  calibrates(as_svrepdesign(groups, type = "random_groups"), "random groups")

  population <- data.frame(
    id = 1:120,
    y = (1:120) %% 7,
    g = rep(c("u", "v"), 60),
    in_a = rep(c(TRUE, FALSE), c(80, 40)),
    in_b = rep(c(FALSE, TRUE), c(40, 80))
  )
  stack <- stack_frames(
    a = sampling_design() |>
      draw(n = 20) |>
      execute(population[population$in_a, ], seed = 1),
    b = sampling_design() |>
      draw(n = 20) |>
      execute(population[population$in_b, ], seed = 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  calibrates(
    as_svrepdesign(
      stack,
      type = "bootstrap",
      replicates = 50
    ),
    "frame stack"
  )

  dwellings <- data.frame(dw_id = 1:45, region = rep(c("n", "s"), c(25, 20)))
  targets <- data.frame(
    person_id = 1:90,
    hh = rep(1:45, each = 2),
    g = rep(c("u", "v"), 45)
  )
  shared <- share_weights(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = 10) |>
      execute(dwellings, seed = 2),
    targets = targets,
    links = data.frame(dw_id = rep(1:45, each = 2), person_id = 1:90),
    by = c(dw_id = "dw_id"),
    to = c(person_id = "person_id"),
    within = hh,
    multiplicity = complete_links()
  )
  calibrates(
    as_svrepdesign(shared, type = "JKn"),
    "shared weights"
  )
})

# A stage drawn with replacement has an infinite correction, which the
# export leaves out for JK1, JKn and the bootstrap. "auto" chooses between
# these types, so it requires the same treatment.
test_that("the default replicate type exports a stage drawn with replacement", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:30, m = rep(1:5, 6) + 2, y = (1:30) %% 7 + 1)
  designs <- list(
    srswr = sampling_design() |> draw(n = 8, method = "srswr"),
    pps_multinomial = sampling_design() |>
      draw(n = 8, method = "pps_multinomial", mos = m),
    pps_chromy = sampling_design() |>
      draw(n = 8, method = "pps_chromy", mos = m)
  )
  checked <- character(0)
  for (method in names(designs)) {
    s <- execute(designs[[method]], frame, seed = 1)
    replicate <- suppressWarnings(
      as_svrepdesign(s),
      classes = "samplyr_warning_replicate_wr_first_stage"
    )
    expect_identical(replicate$type, "JK1", info = method)
    se <- unname(survey::SE(survey::svytotal(~y, replicate)))
    # Closed form: the with-replacement variance of the weighted hits.
    z <- s$.weight * s$y
    n <- length(z)
    expect_equal(se, sqrt(n / (n - 1) * sum((z - mean(z))^2)), info = method)
    expect_equal(
      se,
      unname(survey::SE(survey::svytotal(
        ~y,
        suppressWarnings(
          as_svrepdesign(s, type = "JK1"),
          classes = "samplyr_warning_replicate_wr_first_stage"
        )
      ))),
      info = method
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, names(designs))
})

## Certainty PSUs and a PPS first stage
#
# A certainty PSU is a separate stratum whose stage-two units are
# resampled. A certainty unit with no stage below keeps its weight. JKn
# replicates are deterministic, so a hand-written design is an exact oracle.

certainty_rep_fixture <- function(stages = 2L) {
  set.seed(20260925)
  psu <- data.frame(
    str = rep(1:3, each = 15),
    psu = 1:45,
    M = sample(20:60, 45, TRUE)
  )
  frame <- psu[rep(seq_len(nrow(psu)), psu$M), ]
  frame$eid <- seq_len(nrow(frame))
  frame$y <- 20 + 0.3 * frame$M + stats::rnorm(nrow(frame), 0, 15)
  design <- if (stages == 2L) {
    sampling_design() |>
      add_stage() |>
      stratify_by(str) |>
      cluster_by(psu) |>
      draw(n = 5, method = "pps_brewer", mos = M, certainty_size = 56) |>
      add_stage() |>
      draw(n = 4)
  } else {
    sampling_design() |>
      stratify_by(str) |>
      draw(n = 8, method = "pps_brewer", mos = M, certainty_size = 58)
  }
  frame <- if (stages == 2L) frame else psu_frame_one_stage(psu)
  list(frame = frame, design = design)
}

psu_frame_one_stage <- function(psu) {
  set.seed(3)
  psu$y <- 5 * psu$M + stats::rnorm(nrow(psu), 0, 20)
  psu
}

# The approximation warning has its own test in this file.
quiet_rep <- function(expr) {
  withCallingHandlers(
    expr,
    samplyr_warning_replicate_wr_first_stage = function(w) {
      invokeRestart("muffleWarning")
    }
  )
}

jkn_se <- function(design) {
  as.numeric(survey::SE(survey::svytotal(
    ~y,
    survey::as.svrepdesign(design, type = "JKn")
  )))
}

test_that("certainty PSUs' stage-two units are resampled as PSUs", {
  skip_if_not_installed("survey")
  fx <- certainty_rep_fixture(2L)
  s <- execute(fx$design, fx$frame, seed = 11)
  df <- as.data.frame(s)
  expect_gt(sum(df$.certainty_1[!duplicated(df$psu)]), 1L)

  cert <- df$.certainty_1
  df$u <- ifelse(cert, paste("c", df$psu, df$eid), paste("p", df$psu))
  df$h <- ifelse(cert, paste("c", df$psu), paste("s", df$str))
  # Stage 2 keeps its correction inside a certainty PSU. A count of 1e300
  # leaves a factor of 1 in double precision elsewhere.
  df$count <- ifelse(cert, df$.fpc_2, 1e300)
  hand <- survey::svydesign(
    ids = ~u,
    strata = ~h,
    weights = ~.weight,
    fpc = ~count,
    data = df,
    nest = TRUE
  )
  ours <- quiet_rep(as_svrepdesign(s, type = "JKn"))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, ours))),
    jkn_se(hand),
    tolerance = 1e-8
  )

  for (type in c("bootstrap", "subbootstrap")) {
    se <- as.numeric(survey::SE(survey::svytotal(
      ~y,
      quiet_rep(as_svrepdesign(s, type = type, replicates = 50))
    )))
    expect_true(is.finite(se) && se > 0, label = type)
  }
})

test_that("a certainty unit with no stage below keeps its weight", {
  skip_if_not_installed("survey")
  fx <- certainty_rep_fixture(1L)
  s <- execute(fx$design, fx$frame, seed = 1)
  df <- as.data.frame(s)
  cert <- df$.certainty_1
  expect_true(any(cert))
  expect_true(all(tapply(!cert, df$str, sum) >= 2L))

  hand <- survey::svydesign(
    ids = ~1,
    strata = ~str,
    weights = ~.weight,
    data = df[!cert, ]
  )
  ours <- quiet_rep(as_svrepdesign(s, type = "JKn"))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, ours))),
    jkn_se(hand),
    tolerance = 1e-8
  )

  for (type in c("JKn", "bootstrap", "subbootstrap")) {
    rep <- quiet_rep(as_svrepdesign(
      s,
      type = type,
      replicates = replicates_for(type, 30)
    ))
    w <- stats::weights(rep, type = "analysis")
    expect_true(
      all(abs(w[cert, , drop = FALSE] - df$.weight[cert]) < 1e-12),
      label = type
    )
  }
})

test_that("certainty PSUs' units are resampled within their stage-two strata", {
  skip_if_not_installed("survey")
  fx <- certainty_rep_fixture(2L)
  frame <- fx$frame
  frame$g <- ifelse(frame$eid %% 2 == 0, "even", "odd")
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(str) |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_brewer", mos = M, certainty_size = 56) |>
    add_stage() |>
    stratify_by(g) |>
    draw(n = 2)
  s <- execute(design, frame, seed = 11)
  df <- as.data.frame(s)
  cert <- df$.certainty_1
  expect_gt(sum(cert[!duplicated(df$psu)]), 1L)

  df$u <- ifelse(cert, paste("c", df$psu, df$eid), paste("p", df$psu))
  df$h <- ifelse(cert, paste("c", df$psu, df$g), paste("s", df$str))
  df$count <- ifelse(cert, df$.fpc_2, 1e300)
  hand <- survey::svydesign(
    ids = ~u,
    strata = ~h,
    weights = ~.weight,
    fpc = ~count,
    data = df,
    nest = TRUE
  )
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(
      ~y,
      quiet_rep(as_svrepdesign(s, type = "JKn"))
    ))),
    jkn_se(hand),
    tolerance = 1e-8
  )
})

test_that("a spatial first stage's certainty units keep their weight", {
  skip_if_not_installed("survey")
  # Not a PPS family, so only the certainty flag sends it to this route.
  set.seed(8)
  frame <- data.frame(
    id = 1:120,
    x = c(900, 800, stats::runif(118, 5, 40)),
    lon = stats::runif(120),
    lat = stats::runif(120),
    y = stats::rnorm(120)
  )
  s <- sampling_design() |>
    draw(n = 20, method = "lpm2", mos = x, spread = c(lon, lat)) |>
    execute(frame, seed = 1)
  df <- as.data.frame(s)
  cert <- df$.certainty_1
  expect_identical(sum(cert), 2L)

  rep <- quiet_rep(as_svrepdesign(s, type = "subbootstrap", replicates = 30))
  w <- stats::weights(rep, type = "analysis")
  expect_true(all(abs(w[cert, , drop = FALSE] - df$.weight[cert]) < 1e-12))
  expect_false(all(abs(w[!cert, , drop = FALSE] - df$.weight[!cert]) < 1e-12))
})

test_that("JKn of a PPS first stage is the with-replacement jackknife", {
  skip_if_not_installed("survey")
  fx <- certainty_rep_fixture(2L)
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(str) |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_brewer", mos = M) |>
    add_stage() |>
    draw(n = 4)
  s <- execute(design, fx$frame, seed = 11)
  df <- as.data.frame(s)
  expect_false(any(df$.certainty_1))
  hand <- survey::svydesign(
    ids = ~psu,
    strata = ~str,
    weights = ~.weight,
    data = df,
    nest = TRUE
  )
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(
      ~y,
      quiet_rep(as_svrepdesign(s, type = "JKn"))
    ))),
    jkn_se(hand),
    tolerance = 1e-8
  )
})

test_that("BRR of a PPS first stage is BRR of the with-replacement design", {
  skip_if_not_installed("survey")
  # survey pairs strata with Hadamard rows in the sorted order of their
  # labels, so the strata appear here in an order that is not sorted.
  set.seed(6)
  psu <- data.frame(
    st = rep(c("b", "a", "c"), each = 12),
    psu = 1:36,
    M = sample(20:40, 36, TRUE)
  )
  frame <- psu[rep(seq_len(nrow(psu)), each = 6), ]
  frame$y <- stats::rnorm(nrow(frame), frame$M)
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 2, method = "pps_brewer", mos = M) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 2)
  df <- as.data.frame(s)
  hand <- survey::svydesign(
    ids = ~psu,
    strata = ~st,
    weights = ~.weight,
    data = df,
    nest = TRUE
  )

  for (type in c("BRR", "Fay")) {
    ours <- quiet_rep(as_svrepdesign(s, type = type))
    theirs <- survey::as.svrepdesign(hand, type = type)
    expect_identical(
      unname(stats::weights(ours, type = "analysis")),
      unname(stats::weights(theirs, type = "analysis")),
      label = type
    )
  }
})

test_that("RWYB takes a final-stage singleton as certainty on request", {
  skip_if_not_installed("svrep")
  fx <- certainty_rep_fixture(2L)
  one_each <- sampling_design() |>
    add_stage() |>
    stratify_by(str) |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 1)
  s <- execute(one_each, fx$frame, seed = 1)
  expect_error(
    as_svrepdesign(s, type = "rwyb", replicates = 20),
    class = "samplyr_error_rwyb_singleton"
  )
  rep <- as_svrepdesign(
    s,
    type = "rwyb",
    replicates = 20,
    lonely.psu = "certainty"
  )
  # One unit per PSU at the final stage, so its replicate factor is the PSU's.
  w <- stats::weights(rep, type = "analysis")
  factors <- w / as.data.frame(s)$.weight
  expect_equal(
    unname(factors),
    unname(factors[match(s$psu, s$psu), , drop = FALSE])
  )
  expect_error(
    as_svrepdesign(s, type = "rwyb", replicates = 20, lonely.psu = "adjust"),
    class = "samplyr_error_rwyb_input"
  )

  # A singleton above the final stage has a stage below it and is an error.
  top <- sampling_design() |>
    add_stage() |>
    stratify_by(str) |>
    cluster_by(psu) |>
    draw(n = c(`1` = 1, `2` = 3, `3` = 3)) |>
    add_stage() |>
    draw(n = 4)
  s_top <- suppressMessages(
    execute(top, fx$frame, seed = 1),
    classes = "samplyr_message_singleton_pool"
  )
  expect_error(
    as_svrepdesign(
      s_top,
      type = "rwyb",
      replicates = 20,
      lonely.psu = "certainty"
    ),
    class = "samplyr_error_rwyb_singleton"
  )
})

## Replicates of a with-replacement first stage
#
# A with-replacement first stage has no fpc. For a total under WR sampling
# of the first stage, the jackknife equals the linearized ultimate-cluster
# variance, an exact oracle.

wr_first_designs <- function() {
  set.seed(2)
  frame <- data.frame(
    psu = rep(1:40, each = 6),
    st = rep(c("A", "B"), each = 120)
  )
  frame$eid <- seq_len(nrow(frame))
  frame$y <- stats::rnorm(nrow(frame), 10) + frame$psu / 5
  frame$x <- rep(round(stats::runif(40, 5, 50)), each = 6)
  list(
    frame = frame,
    designs = list(
      srswr_psus = list(
        sampling_design() |>
          add_stage() |>
          cluster_by(psu) |>
          draw(n = 8, method = "srswr") |>
          add_stage() |>
          draw(n = 2),
        "JK1"
      ),
      stratified_srswr_psus = list(
        sampling_design() |>
          add_stage() |>
          stratify_by(st) |>
          cluster_by(psu) |>
          draw(n = 5, method = "srswr") |>
          add_stage() |>
          draw(n = 2),
        "JKn"
      ),
      multinomial_psus = list(
        sampling_design() |>
          add_stage() |>
          cluster_by(psu) |>
          draw(n = 8, method = "pps_multinomial", mos = x) |>
          add_stage() |>
          draw(n = 2),
        "JK1"
      ),
      # A later PPS stage makes "no correction" a zero fraction.
      multinomial_then_pps = list(
        sampling_design() |>
          add_stage() |>
          cluster_by(psu) |>
          draw(n = 8, method = "pps_multinomial", mos = x) |>
          add_stage() |>
          draw(n = 2, method = "pps_brewer", mos = y),
        "JK1"
      ),
      single_stage_srswr = list(
        sampling_design() |> draw(n = 20, method = "srswr"),
        "JK1"
      )
    )
  )
}

test_that("the jackknife of a WR first stage equals linearization", {
  skip_if_not_installed("survey")
  cases <- wr_first_designs()
  for (nm in names(cases$designs)) {
    design <- cases$designs[[nm]][[1]]
    type <- cases$designs[[nm]][[2]]
    sample <- execute(design, cases$frame, seed = 1)
    linearized <- as.numeric(
      survey::SE(survey::svytotal(~y, as_svydesign(sample)))
    )
    jackknife <- as_svrepdesign(sample, type = type)
    expect_equal(
      as.numeric(survey::SE(survey::svytotal(~y, jackknife))),
      linearized,
      info = nm
    )
  }
})

test_that("the bootstrap of a WR first stage is not zero", {
  skip_if_slow()
  skip_if_not_installed("survey")
  cases <- wr_first_designs()
  for (nm in names(cases$designs)) {
    sample <- execute(cases$designs[[nm]][[1]], cases$frame, seed = 1)
    linearized <- as.numeric(
      survey::SE(survey::svytotal(~y, as_svydesign(sample)))
    )
    set.seed(15)
    boot <- as_svrepdesign(sample, type = "bootstrap", replicates = 2000)
    # Band fixed before the run. The bootstrap SE's relative error is ~1.6%.
    ratio <- as.numeric(survey::SE(survey::svytotal(~y, boot))) / linearized
    expect_gt(ratio, 0.85, label = nm)
    expect_lt(ratio, 1.15, label = nm)
  }
})

test_that("mrbbootstrap still receives every stage's correction", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # mrbbootstrap reads the later stages' corrections too.
  cases <- wr_first_designs()
  sample <- execute(cases$designs$srswr_psus[[1]], cases$frame, seed = 1)
  set.seed(15)
  ours <- as_svrepdesign(sample, type = "mrbbootstrap", replicates = 200)
  set.seed(15)
  theirs <- survey::as.svrepdesign(
    as_svydesign(sample),
    type = "mrbbootstrap",
    replicates = 200
  )
  expect_equal(
    survey::SE(survey::svytotal(~y, ours)),
    survey::SE(survey::svytotal(~y, theirs))
  )
})
