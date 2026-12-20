## Two-phase designs

test_that("a partial sample of the same design as frame warns and starts a valid phase", {
  skip_if_not_installed("survey")
  skip_if_not_installed("tidyr")

  frame <- data.frame(site = seq_len(40))
  design <- sampling_design() |>
    add_stage("Sites") |>
    cluster_by(site) |>
    draw(frac = 0.5) |>
    add_stage("People") |>
    cluster_by(person) |>
    draw(n = 2)

  stage1 <- execute(design, frame, stages = 1, seed = 1)
  listing <- tidyr::expand_grid(
    site = stage1$site,
    person = seq_len(5)
  )
  expect_warning(
    phase2 <- execute(design, stage1, listing, seed = 2),
    "partial result of the same design",
    class = "samplyr_warning_same_design_frame"
  )

  meta <- attr(phase2, "metadata")
  expect_false(is.null(meta$prev_phase))
  expect_true(samplyr:::survey_phase_info(phase2)$is_twophase)
  expect_equal(unique(stage1$.weight), 2)
  expect_equal(unique(phase2$.weight_1), 2)
  expect_equal(unique(phase2$.weight_2), 2.5)
  expect_equal(unique(phase2$.weight), 10)

  svy <- as_svydesign(phase2, method = "simple")
  expect_s3_class(svy, "twophase")
})

test_that("continuing the stages of a second phase keeps its link to phase 1", {
  skip_if_not_installed("survey")
  skip_if_not_installed("tidyr")

  frame <- data.frame(unit = seq_len(60), y = rnorm(60))
  phase1_design <- sampling_design() |>
    cluster_by(unit) |>
    draw(n = 30)
  phase1 <- execute(phase1_design, frame, seed = 1)

  phase2_design <- sampling_design() |>
    add_stage("Units") |>
    cluster_by(unit) |>
    draw(n = 20) |>
    add_stage("Subunits") |>
    cluster_by(subunit) |>
    draw(n = 2)
  phase2_stage1 <- execute(
    phase2_design,
    phase1,
    stages = 1,
    seed = 2
  )
  listing <- tidyr::expand_grid(
    unit = phase2_stage1$unit,
    subunit = seq_len(4)
  )
  phase2 <- execute(phase2_stage1, listing, seed = 3)
  meta <- attr(phase2, "metadata")

  expect_false(is.null(meta$continued_from))
  expect_false(is.null(meta$prev_phase))
  expect_true(samplyr:::survey_phase_info(phase2)$is_twophase)

  svy <- as_svydesign(phase2, method = "simple")
  expect_s3_class(svy, "twophase")
})

test_that("a two-phase sample is exported with survey::twophase() and method", {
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
  phase1$y <- phase1$x + rnorm(nrow(phase1))

  phase2 <- execute(design, phase1, seed = 2)

  svy_auto <- as_svydesign(phase2)
  expect_s3_class(svy_auto, c("twophase", "twophase2"))

  svy_simple <- as_svydesign(phase2, method = "simple")
  expect_s3_class(svy_simple, "twophase")
})

test_that("method = NULL gives the full two-phase method", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:120,
    region = rep(letters[1:3], each = 40),
    x = rnorm(120)
  )

  design <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 60)

  phase1 <- execute(design, frame, seed = 1)
  phase1$y <- phase1$x + rnorm(nrow(phase1))

  phase2 <- execute(design, phase1, seed = 2)

  svy_default <- as_svydesign(phase2)
  expect_s3_class(svy_default, "twophase2")
})

test_that("as_svydesign() exports at most two phases", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:150,
    region = rep(letters[1:3], each = 50),
    x = rnorm(150)
  )

  design <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 60)

  phase1 <- execute(design, frame, seed = 1)
  phase1$y <- phase1$x + rnorm(nrow(phase1))

  phase2 <- execute(design, phase1, seed = 2)
  phase2$z <- phase2$y + rnorm(nrow(phase2))

  phase3 <- execute(design, phase2, seed = 3)

  expect_error(
    as_svydesign(phase3),
    "at most two phases",
    class = "samplyr_error_survey_multiphase_unsupported"
  )
})

test_that("a phase 1 drawn with unequal probabilities WOR cannot be exported as two phases", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:200,
    size = runif(200, 1, 10),
    y = rnorm(200)
  )

  d1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 80, method = "pps_brewer", mos = size)

  d2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 40)

  p1 <- execute(d1, frame, seed = 1)
  p2 <- execute(d2, p1, seed = 2)

  err <- tryCatch(as_svydesign(p2), error = identity)
  expect_s3_class(err, "samplyr_error_twophase_phase1_pps")
  expect_match(conditionMessage(err), "pps_brewer", fixed = TRUE)
  expect_false(grepl("separately", conditionMessage(err), fixed = TRUE))
})

## A subsample within the final-stage pools is exported as the design of phase 1

# 40 EAs in two regions, each listing 25 to 60 households. EAs are drawn by
# PPS, 12 households in each, and half of them are drawn in phase 2.
subsample_frame <- function() {
  eas <- data.frame(
    ea = sprintf("e%02d", 1:40),
    region = rep(c("North", "South"), each = 20),
    size = 25 + (seq_len(40) * 7) %% 36
  )
  hh <- eas[rep(seq_len(nrow(eas)), eas$size), ]
  hh$hh <- seq_len(nrow(hh))
  hh$y <- (hh$hh %% 11) + (hh$region == "South") * 3
  rownames(hh) <- NULL
  hh
}

subsample_phase1 <- function(method = "pps_systematic", take = 12) {
  design <- sampling_design() |>
    add_stage("EAs") |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 5, method = method, mos = size) |>
    add_stage("Households") |>
    draw(n = take, method = "systematic")
  execute(design, subsample_frame(), seed = 1)
}

half_by_ea <- function(frac = 0.5) {
  sampling_design() |>
    stratify_by(ea) |>
    draw(frac = frac, method = "systematic")
}

test_that("half of the households of each EA are exported as a multi-stage design", {
  skip_if_not_installed("survey")
  phase1 <- subsample_phase1()
  # The EA id repeats over households, and the phases are linked by pool.
  expect_no_warning(validate_frame(half_by_ea(), phase1))
  phase2 <- execute(half_by_ea(), phase1, seed = 2)

  svy <- as_svydesign(phase2, systematic_variance = "approximate")
  expect_s3_class(svy, "survey.design2")
  expect_false(inherits(svy, "twophase2"))
  expect_equal(unname(weights(svy)), phase2$.weight)

  # The household stage now has 6 households per EA.
  per_ea <- table(phase2$ea)
  expect_true(all(per_ea == 6L))
  listed <- table(subsample_frame()$ea)
  expect_equal(
    unname(svy$fpc$sampsize[, 2]),
    rep(6, nrow(phase2))
  )
  expect_equal(
    unname(svy$fpc$popsize[, 2]),
    as.numeric(listed[phase2$ea])
  )

  # Analysis columns added to phase 2 are kept.
  phase2$male <- phase2$y > 5
  expect_true(
    "male" %in%
      names(
        as_svydesign(
          phase2,
          systematic_variance = "approximate"
        )$variables
      )
  )
})

test_that("a subsample of every household is exported as phase 1 itself", {
  skip_if_not_installed("survey")
  phase1 <- subsample_phase1(method = "pps_brewer")
  everything <- execute(half_by_ea(frac = 1), phase1, seed = 2)

  se <- function(x) {
    unname(survey::SE(survey::svytotal(
      ~y,
      as_svydesign(x, systematic_variance = "approximate")
    )))
  }
  expect_equal(se(everything), se(phase1))
  half <- execute(half_by_ea(), phase1, seed = 2)
  expect_false(isTRUE(all.equal(se(half), se(phase1))))
})

test_that("the subsample has a replicate export", {
  skip_if_not_installed("survey")
  phase2 <- execute(half_by_ea(), subsample_phase1(), seed = 2)
  # JKn treats the PPS first stage as drawn with replacement, with a warning.
  expect_warning(
    rep <- as_svrepdesign(
      phase2,
      type = "JKn",
      systematic_variance = "approximate"
    ),
    class = "samplyr_warning_replicate_wr_first_stage"
  )
  expect_s3_class(rep, "svyrep.design")
  expect_equal(unname(weights(rep, type = "sampling")), phase2$.weight)
})

test_that("a systematic subsample is approximated in every export", {
  skip_if_not_installed("survey")
  # The final stage of phase 1 is srswor, so only phase 2 is systematic.
  frame <- data.frame(id = 1:100, y = rep(c(1, 0, 0, 0, 0), 20))
  phase1 <- sampling_design() |> draw(n = 80) |> execute(frame, seed = 1)
  systematic <- sampling_design() |>
    draw(n = 20, method = "systematic", control = id)
  phase2 <- execute(systematic, phase1, seed = 2)

  expect_error(
    as_svydesign(phase2, systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )
  for (type in c("JK1", "rwyb")) {
    expect_error(
      as_svrepdesign(phase2, type = type, systematic_variance = "error"),
      class = "samplyr_error_systematic_variance"
    )
  }
  svy <- as_svydesign(phase2, systematic_variance = "approximate")
  expect_identical(
    attr(svy, "samplyr_systematic_variance")$stages,
    "stage 1"
  )
  expect_identical(
    variance_estimators(systematic, phase1)$status[1],
    "approximate"
  )

  # An srswor phase 2 is not approximated.
  srs <- sampling_design() |> draw(n = 20)
  expect_no_warning(as_svydesign(execute(srs, phase1, seed = 2)))
  expect_identical(variance_estimators(srs, phase1)$status[1], "supported")
})

test_that("a systematic phase 2 of every unit is not approximated", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:100, y = 1:100, s = rep(1:4, 25))
  phase1 <- sampling_design() |>
    stratify_by(s) |>
    draw(n = 20) |>
    execute(frame, seed = 1)
  by_s <- function(n) {
    sampling_design() |>
      stratify_by(s) |>
      draw(n = n, method = "systematic")
  }
  # Every unit of every pool, by fraction or by a size capped at the pool.
  for (design in list(
    sampling_design() |>
      stratify_by(s) |>
      draw(frac = 1, method = "systematic"),
    by_s(25)
  )) {
    phase2 <- suppressWarnings(
      execute(design, phase1, seed = 2),
      classes = "samplyr_warning_census"
    )
    expect_s3_class(
      as_svydesign(phase2, systematic_variance = "error"),
      "survey.design2"
    )
    expect_s3_class(
      as_svrepdesign(phase2, type = "JKn", systematic_variance = "error"),
      "svyrep.design"
    )
    expect_identical(variance_estimators(design, phase1)$status[1], "supported")
  }

  # With one pool subsampled, the stage is approximated.
  partial <- by_s(c("1" = 20, "2" = 20, "3" = 20, "4" = 5))
  phase2 <- execute(partial, phase1, seed = 2)
  expect_error(
    as_svydesign(phase2, systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )
  expect_identical(
    variance_estimators(partial, phase1)$status[1],
    "approximate"
  )
})

test_that("method does not apply to a subsample exported as a multi-stage design", {
  skip_if_not_installed("survey")
  phase2 <- execute(half_by_ea(), subsample_phase1(), seed = 2)
  err <- expect_error(
    as_svydesign(phase2, method = "full", systematic_variance = "approximate"),
    class = "samplyr_error_survey_argument"
  )
  expect_match(conditionMessage(err), "multi-stage", fixed = TRUE)
})

test_that("other second phases are exported as two phases", {
  skip_if_not_installed("survey")
  phase1 <- subsample_phase1()
  refused <- function(design2) {
    phase2 <- execute(design2, phase1, seed = 2)
    expect_error(
      as_svydesign(phase2, systematic_variance = "approximate"),
      class = "samplyr_error_twophase_phase1_pps"
    )
  }
  # Coarser than the pools: one stratum has several EAs.
  refused(sampling_design() |> stratify_by(region) |> draw(n = 20))
  # Finer than the pools: a pool split in two.
  phase1$half <- phase1$hh %% 2
  refused(sampling_design() |> stratify_by(ea, half) |> draw(n = 2))
  # As many strata as pools, cutting across them: ten teams, ten EAs.
  phase1$team <- seq_len(nrow(phase1)) %% 10
  expect_identical(length(unique(phase1$ea)), 10L)
  refused(sampling_design() |> stratify_by(team) |> draw(n = 4))
  # Unequal probabilities at phase 2.
  refused(
    sampling_design() |>
      stratify_by(ea) |>
      draw(n = 4, method = "pps_brewer", mos = hh)
  )
  # Clustered phase 2.
  refused(sampling_design() |> stratify_by(ea) |> cluster_by(hh) |> draw(n = 4))

  # A PPS final stage at phase 1.
  pps_last <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 5, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 12, method = "pps_brewer", mos = hh) |>
    execute(subsample_frame(), seed = 1)
  expect_error(
    as_svydesign(
      execute(half_by_ea(), pps_last, seed = 2),
      systematic_variance = "approximate"
    ),
    class = "samplyr_error_twophase_phase1_pps"
  )
})

test_that("a PPS phase 1 is reported before a linkage problem", {
  skip_if_not_installed("survey")
  # The EA key does not identify phase-1 rows, and a PPS phase 1 has no export.
  pop <- expand.grid(k = 1:10, ea = 1:30)
  pop$mos <- (pop$ea %% 6) + 1
  p1 <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 8, method = "pps_brewer", mos = mos) |>
    execute(pop, seed = 1)
  p2 <- sampling_design() |> draw(n = 30) |> execute(p1, seed = 2)
  expect_error(as_svydesign(p2), class = "samplyr_error_twophase_phase1_pps")
})

test_that("a spatial or bounded phase 1 is rejected before the phases are linked", {
  skip_if_not_installed("survey")
  # As on the occasion route: these methods have no variance at either phase.
  pop <- expand.grid(k = 1:10, ea = 1:30)
  pop$mos <- (pop$ea %% 6) + 1
  pop$lon <- (pop$ea * 7) %% 11
  pop$lat <- (pop$ea * 5) %% 13
  pop$band <- pop$ea %% 2
  second <- sampling_design() |> draw(n = 30)
  phase1s <- list(
    lpm2 = sampling_design() |>
      cluster_by(ea) |>
      draw(n = 8, method = "lpm2", mos = mos, spread = c(lon, lat)),
    scps = sampling_design() |>
      cluster_by(ea) |>
      draw(n = 8, method = "scps", spread = c(lon, lat)),
    bounded = sampling_design() |>
      cluster_by(ea) |>
      draw(n = 8, method = "cube", aux = c(bound(band)))
  )
  for (nm in names(phase1s)) {
    p2 <- execute(second, execute(phase1s[[nm]], pop, seed = 1), seed = 2)
    err <- tryCatch(as_svydesign(p2), error = identity)
    expect_s3_class(err, "samplyr_error_variance_method_unsupported")
    expect_match(
      conditionMessage(err),
      phase1s[[nm]]$stages[[1]]$draw_spec$method,
      fixed = TRUE,
      info = nm
    )
    err <- tryCatch(as_svrepdesign(p2), error = identity)
    expect_match(
      conditionMessage(err),
      "cannot export this sample either",
      fixed = TRUE,
      info = nm
    )
  }
})

test_that("the replicate error for two phases names an export that exists", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:200, size = runif(200, 1, 10), y = rnorm(200))
  second <- sampling_design() |> cluster_by(id) |> draw(n = 40)

  pps1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 80, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 1)
  err <- tryCatch(
    as_svrepdesign(execute(second, pps1, seed = 2)),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_svrep_twophase_unsupported")
  expect_match(
    conditionMessage(err),
    "cannot export this sample either",
    fixed = TRUE
  )

  srs1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 80) |>
    execute(frame, seed = 1)
  err <- tryCatch(
    as_svrepdesign(execute(second, srs1, seed = 2)),
    error = identity
  )
  expect_match(
    conditionMessage(err),
    "as two phases by linearization",
    fixed = TRUE
  )
  expect_s3_class(as_svydesign(execute(second, srs1, seed = 2)), "twophase2")
})

test_that("as_svydesign() rejects method for a single-phase sample", {
  skip_if_not_installed("survey")

  expect_error(
    as_svydesign(fix_srs, method = "simple"),
    "must be given only for a two-phase sample",
    class = "samplyr_error_survey_argument"
  )
})

test_that("a two-phase export represents every phase-1 stage", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = seq_len(400),
    psu = rep(seq_len(40), each = 10),
    value = seq_len(400) / 400
  )

  # The element stage without clusters requires a generated identifier and fpc.
  phase1 <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 16) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, seed = 7)

  phase2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 20) |>
    execute(phase1, seed = 8)

  svy <- quiet_across(as_svydesign(phase2))
  total <- survey::svytotal(~value, svy)

  expect_equal(
    unname(stats::weights(svy)),
    unname(as.data.frame(phase2)$.weight)
  )
  expect_equal(
    unname(coef(total)),
    sum(as.data.frame(phase2)$.weight * as.data.frame(phase2)$value)
  )

  # A missing stage leaves the weights unchanged, so SEs are compared.
  reference_data <- as.data.frame(phase1)
  reference_data$.elem <- seq_len(nrow(reference_data))
  reference_data$.in_phase2 <- reference_data$id %in% as.data.frame(phase2)$id
  reference_data$.p2_fpc <- nrow(reference_data)
  reference <- survey::twophase(
    id = list(~ psu + .elem, ~id),
    strata = list(NULL, NULL),
    fpc = list(~ .fpc_1 + .fpc_2, ~.p2_fpc),
    subset = ~.in_phase2,
    data = reference_data,
    method = "full"
  )
  reference_total <- survey::svytotal(~value, reference)

  expect_equal(unname(coef(total)), unname(coef(reference_total)))
  expect_equal(unname(survey::SE(total)), unname(survey::SE(reference_total)))

  # The phase-1 design has one identifier stage per executed stage.
  expect_equal(ncol(svy$phase1$full$cluster), 2L)
})

test_that("one-unit phase-2 strata of a PPS phase 2 follow survey.lonely.psu", {
  skip_if_slow()
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:24,
    str = rep(c("A", "B"), c(8, 16)),
    mos = c(10, 12, 14, 16, 18, 20, 22, 24, seq(10, 40, length.out = 16)),
    y = c(12, 15, 19, 21, 26, 29, 31, 35, seq(15, 60, length.out = 16))
  )
  p1 <- sampling_design() |>
    stratify_by(str) |>
    cluster_by(id) |>
    draw(n = c(A = 4, B = 8)) |>
    execute(frame, seed = 101)
  p2 <- suppressMessages(
    sampling_design() |>
      stratify_by(str) |>
      cluster_by(id) |>
      draw(n = c(A = 1, B = 2), method = "pps_sampford", mos = mos) |>
      execute(p1, seed = 202),
    classes = "samplyr_message_singleton_pool"
  )

  withr::with_options(list(survey.lonely.psu = "fail"), {
    expect_error(as_svydesign(p2), class = "samplyr_error_lonely_psu")
  })
  withr::with_options(list(survey.lonely.psu = "average"), {
    expect_error(as_svydesign(p2), class = "samplyr_error_lonely_psu")
  })

  d_cert <- withr::with_options(
    list(survey.lonely.psu = "certainty"),
    as_svydesign(p2)
  )
  d_rem <- withr::with_options(
    list(survey.lonely.psu = "remove"),
    as_svydesign(p2)
  )
  d_adj <- withr::with_options(
    list(survey.lonely.psu = "adjust"),
    as_svydesign(p2)
  )

  tot_cert <- survey::svytotal(~y, d_cert)
  tot_rem <- survey::svytotal(~y, d_rem)
  tot_adj <- survey::svytotal(~y, d_adj)
  expect_equal(as.numeric(vcov(tot_cert)), as.numeric(vcov(tot_rem)))
  expect_equal(
    as.numeric(attr(vcov(tot_adj), "phases")$phase1),
    as.numeric(attr(vcov(tot_cert), "phases")$phase1)
  )

  sub_cert_a <- survey::svytotal(
    ~y,
    suppressWarnings(subset(d_cert, str == "A"), classes = "simpleWarning")
  )
  sub_adj_a <- survey::svytotal(
    ~y,
    suppressWarnings(subset(d_adj, str == "A"), classes = "simpleWarning")
  )
  expect_equal(as.numeric(attr(vcov(sub_cert_a), "phases")$phase2), 0)
  expect_gt(as.numeric(attr(vcov(sub_adj_a), "phases")$phase2), 0)
  expect_gt(
    as.numeric(survey::SE(sub_adj_a)),
    as.numeric(survey::SE(sub_cert_a))
  )

  # A true 1-unit census stratum at phase 2 (pi_{2|1} == 1) is exempt.
  frame_cen <- data.frame(
    id = 1:14,
    str = c("A", rep("B", 13)),
    mos = seq(15, 28, length.out = 14),
    y = seq(30, 56, length.out = 14)
  )
  p1_cen <- sampling_design() |>
    stratify_by(str) |>
    cluster_by(id) |>
    draw(n = c(A = 1, B = 8)) |>
    execute(frame_cen, seed = 11)
  p2_cen <- sampling_design() |>
    stratify_by(str) |>
    cluster_by(id) |>
    draw(n = c(A = 1, B = 4), method = "pps_sampford", mos = mos) |>
    execute(p1_cen, seed = 22)
  withr::with_options(list(survey.lonely.psu = "fail"), {
    d_cen <- expect_no_error(as_svydesign(p2_cen))
    expect_gt(as.numeric(survey::SE(survey::svytotal(~y, d_cen))), 0)
  })
})

test_that("the full method rejects a phase-1 stratum of one drawn unit", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:20, g = rep(1:2, each = 10), y = (1:20)^2)
  for (method in c("srswr", "srswor")) {
    phase1 <- sampling_design() |>
      stratify_by(g) |>
      draw(n = c(`1` = 1, `2` = 4), method = method) |>
      execute(frame, seed = 2)
    phase2 <- sampling_design() |> draw(frac = 1) |> execute(phase1, seed = 3)
    expect_error(
      as_svydesign(phase2),
      class = "samplyr_error_lonely_psu",
      info = method
    )
    row <- variance_estimators(phase2)[1L, ]
    expect_identical(row$status, "unsupported", info = method)
    expect_identical(row$class, "samplyr_error_lonely_psu", info = method)
    # survey.lonely.psu applies to the approximate export, with a warning.
    expect_warning(
      as_svydesign(phase2, method = "approx"),
      class = "samplyr_warning_lonely_psu"
    )
    # With the lonely stratum removed, phase 2 is all of phase 1, and the
    # variance is that of stratum 2 alone.
    z <- with(as.data.frame(phase1), (.weight * y)[g == 2])
    f <- if (method == "srswr") 0 else 4 / 10
    withr::with_options(list(survey.lonely.psu = "remove"), {
      svy <- expect_no_warning(as_svydesign(phase2, method = "approx"))
      expect_equal(
        as.numeric(vcov(survey::svytotal(~y, svy))),
        (1 - f) * length(z) * var(z),
        info = method
      )
    })
  }
})

test_that("the approximate methods warn when phase 2 has one unit of a phase-1 stratum", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  frame <- data.frame(
    id = 1:300,
    h = rep(c("a", "b"), c(30, 270)),
    y = rep(c(1, 2), 150)
  )
  phase1 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = c(a = 5, b = 45)) |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |> draw(n = 12) |> execute(phase1, seed = 2)
  # Stratum a has five units in phase 1 and one of them in phase 2.
  expect_identical(sum(phase1$h == "a"), 5L)
  expect_identical(sum(phase2$h == "a"), 1L)
  for (method in c("approx", "simple")) {
    expect_warning(
      design <- as_svydesign(phase2, method = method),
      "Phase 2 has a single unit in 1 phase-1 stratum of stage 1",
      class = "samplyr_warning_lonely_psu"
    )
    expect_error(survey::svytotal(~y, design), "only one PSU")
  }
  # The full method computes phase 1 on its own rows.
  expect_no_warning(
    full <- as_svydesign(phase2, method = "full"),
    class = "samplyr_warning_lonely_psu"
  )
  expect_true(is.finite(survey::SE(survey::svytotal(~y, full))))
  # Two units of the stratum in phase 2 give no warning.
  two <- execute(sampling_design() |> draw(n = 12), phase1, seed = 5)
  expect_identical(sum(two$h == "a"), 2L)
  expect_no_warning(
    as_svydesign(two, method = "approx"),
    class = "samplyr_warning_lonely_psu"
  )
})

test_that("later-stage strata of phase 1 are in the two-phase export", {
  skip_if_not_installed("survey")
  pop <- twophase_strata_population()
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(id) |>
    draw(n = 8) |>
    execute(pop, seed = 8)
  phase2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 80) |>
    execute(phase1, seed = 9)

  df <- as.data.frame(phase1)
  df$all <- 1
  df$in2 <- df$id %in% phase2$id
  df$N2 <- nrow(df)
  by_hand <- survey::twophase(
    id = list(~ psu + id, ~id),
    strata = list(~ all + h, NULL),
    fpc = list(~ .fpc_1 + .fpc_2, ~N2),
    subset = ~in2,
    data = df
  )

  expect_export_invariants(
    quiet_across(as_svydesign(phase2)),
    phase2,
    "y",
    reference = by_hand,
    stages = c(2, 1)
  )
})

test_that("the probabilities of a phase 1 with replacement are passed to survey", {
  skip_if_not_installed("survey")
  # Its correction is infinite, so survey cannot derive the phase-1 weights
  # from it, and they are passed in the export.
  pop <- twophase_strata_population()
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4, method = "srswr") |>
    execute(pop, seed = 1)
  draws <- unique(as.data.frame(phase1)[c("psu", ".draw_1")])
  expect_false(anyDuplicated(draws$psu) > 0)
  phase2 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    execute(phase1, seed = 9)

  svy <- as_svydesign(phase2)
  expect_s3_class(svy, "twophase2")
  expect_export_invariants(svy, phase2, "y", stages = c(1, 1))

  # Within clusters drawn with replacement, the full covariance omits part of
  # the variance, so the full method is rejected.
  across <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 40) |>
    execute(phase1, seed = 9)
  expect_error(
    as_svydesign(across),
    class = "samplyr_error_twophase_wr_subsample"
  )
})

test_that("a phase 2 drawn across the phase-1 units warns at export", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # Across the units, the variance of a total by survey can be negative in
  # one sample. Within each unit, or with whole units, it is stable.
  pop <- expand.grid(person = 1:20, psu = 1:60)
  pop$id <- seq_len(nrow(pop))
  pop$y <- stats::rnorm(nrow(pop))
  by_psu <- sampling_design() |> cluster_by(psu) |> draw(n = 12)
  two_stage <- by_psu |> add_stage() |> cluster_by(id) |> draw(n = 8)
  by_element <- sampling_design() |> cluster_by(id) |> draw(n = 240)
  across <- sampling_design() |> cluster_by(id) |> draw(n = 40)
  within <- sampling_design() |>
    stratify_by(psu) |>
    cluster_by(id) |>
    draw(n = 3)
  whole <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 10)
  export <- function(phase1, phase2) {
    as_svydesign(execute(phase2, execute(phase1, pop, seed = 1), seed = 2))
  }

  for (phase1 in list(by_psu, two_stage)) {
    expect_warning(
      export(phase1, across),
      "stratify_by(psu)",
      fixed = TRUE,
      class = "samplyr_warning_twophase_across_units"
    )
    expect_no_warning(
      export(phase1, within),
      class = "samplyr_warning_twophase_across_units"
    )
  }
  expect_no_warning(
    export(by_psu, whole),
    class = "samplyr_warning_twophase_across_units"
  )
  expect_no_warning(
    export(by_element, across),
    class = "samplyr_warning_twophase_across_units"
  )
})

test_that("across the phase-1 units, the level of the outcome enters only the variance of a total", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # Oracle: invariance. With equal PSUs, a shift of y leaves the true variance
  # unchanged, and an estimator free of the level too.
  pop <- expand.grid(person = 1:20, psu = 1:60)
  pop$id <- seq_len(nrow(pop))
  set.seed(5)
  pop$y <- stats::rnorm(60, 0, 3)[pop$psu] + stats::rnorm(nrow(pop))
  pop$y100 <- pop$y + 100
  phase1 <- execute(
    sampling_design() |> cluster_by(psu) |> draw(n = 12),
    pop,
    seed = 1
  )
  routes <- list(
    across = sampling_design() |> cluster_by(id) |> draw(n = 40),
    within = sampling_design() |>
      stratify_by(psu) |>
      cluster_by(id) |>
      draw(n = 3)
  )
  checked <- character()
  for (route in names(routes)) {
    for (seed in 2:4) {
      des <- suppressWarnings(
        as_svydesign(
          execute(routes[[route]], phase1, seed = seed)
        ),
        classes = "samplyr_warning_twophase_across_units"
      )
      v_mean <- diag(vcov(survey::svymean(~ y + y100, des)))
      v_total <- diag(vcov(survey::svytotal(~ y + y100, des)))
      expect_equal(v_mean[[2]], v_mean[[1]], tolerance = 1e-9)
      if (route == "within") {
        expect_equal(v_total[[2]], v_total[[1]], tolerance = 1e-9)
      } else {
        expect_gt(abs(v_total[[2]] / v_total[[1]] - 1), 1)
      }
      checked <- c(checked, paste(route, seed))
    }
  }
  expect_setequal(checked, paste(rep(names(routes), each = 3), 2:4))
})

test_that("phase-1 values are passed to survey on the phase-1 rows outside phase 2", {
  skip_if_not_installed("survey")
  # Oracle: the phase-1 sample itself, its totals by hand, and raking of the
  # phase-2 weights to those totals on a one-phase design.
  pop <- data.frame(id = 1:400, ea = rep(1:40, each = 10))
  pop$g <- ifelse(pop$id %% 3 == 0, "b", "a")
  pop$x <- (pop$id * 7) %% 13 + 1
  pop$y <- 2 * pop$x + pop$id %% 5
  shapes <- list(
    element = list(
      sampling_design() |> cluster_by(id) |> draw(n = 120),
      sampling_design() |>
        stratify_by(g) |>
        cluster_by(id) |>
        draw(n = c(a = 12, b = 10))
    ),
    clustered = list(
      sampling_design() |> cluster_by(ea) |> draw(n = 12),
      sampling_design() |> stratify_by(ea) |> cluster_by(id) |> draw(n = 3)
    )
  )
  checked <- character()
  for (shape in names(shapes)) {
    phase1 <- execute(shapes[[shape]][[1]], pop, seed = 1)
    # A column added after execution, such as a classification.
    phase1$z <- phase1$x^2
    phase2 <- execute(shapes[[shape]][[2]], phase1, seed = 2)
    df1 <- as.data.frame(phase1)
    df2 <- as.data.frame(phase2)
    totals <- c(
      `(Intercept)` = sum(df1$.weight),
      x = sum(df1$.weight * df1$x),
      gb = sum(df1$.weight[df1$g == "b"])
    )
    reference <- survey::calibrate(
      survey::svydesign(ids = ~1, weights = ~.weight, data = df2),
      ~ x + g,
      population = totals,
      calfun = "raking"
    )
    for (method in c("full", "approx", "simple")) {
      des <- suppressWarnings(
        as_svydesign(phase2, method = method),
        classes = "samplyr_warning_twophase_approximation"
      )
      p1 <- des$phase1$full
      at <- match(df1$id, p1$variables$id)
      expect_identical(p1$variables$x[at], df1$x)
      expect_identical(p1$variables$z[at], df1$z)
      expect_equal(
        unname(coef(survey::svytotal(~x, p1))),
        sum(df1$.weight * df1$x),
        tolerance = 1e-12
      )
      raked <- survey::calibrate(des, ~ x + g, phase = 2, calfun = "raking")
      expect_equal(
        coef(survey::svymean(~y, raked)),
        coef(survey::svymean(~y, reference)),
        tolerance = 1e-10
      )
      checked <- c(checked, paste(shape, method))
    }
  }
  expect_setequal(
    checked,
    paste(rep(names(shapes), each = 3), c("full", "approx", "simple"))
  )

  # A value changed on a phase-2 row is the value used by survey.
  phase2$x[1] <- -1
  p1 <- as_svydesign(phase2)$phase1$full$variables
  expect_identical(p1$x[p1$id == phase2$id[1]], -1)
  expect_false(anyNA(p1$x))
})

test_that("a phase-2 stratum of one unit drawn among several warns, as in the preview", {
  skip_if_slow()
  skip_if_not_installed("survey")
  pop <- data.frame(id = 1:40)
  pop$y <- 10 + pop$id %% 7
  phase1 <- execute(
    sampling_design() |> cluster_by(id) |> draw(n = 20),
    pop,
    seed = 3
  )
  # Phase-2 pools of 1 to 5 units, classified on the phase-1 sample.
  phase1$g <- rep(1:6, times = c(1, 2, 3, 4, 5, 5))
  pools <- table(phase1$g)
  design2 <- function(n) {
    sampling_design() |> stratify_by(g) |> cluster_by(id) |> draw(n = n)
  }
  n_one <- stats::setNames(rep(1, length(pools)), names(pools))
  n_two <- stats::setNames(pmin(2, as.vector(pools)), names(pools))
  one <- execute(design2(n_one), phase1, seed = 4)
  two <- execute(design2(n_two), phase1, seed = 4)

  w <- tryCatch(as_svydesign(one), samplyr_warning_lonely_psu = function(w) w)
  expect_s3_class(w, "samplyr_warning_lonely_psu")
  expect_identical(w$phase, 2L)
  expect_identical(w$n_strata, sum(pools >= 2))
  expect_no_warning(as_svydesign(two), class = "samplyr_warning_lonely_psu")

  # Under the approximate methods, survey.lonely.psu applies.
  expect_warning(
    suppressWarnings(
      as_svydesign(one, method = "approx"),
      classes = "samplyr_warning_twophase_approximation"
    ),
    class = "samplyr_warning_lonely_psu"
  )
  withr::local_options(survey.lonely.psu = "adjust")
  expect_no_warning(
    suppressWarnings(
      as_svydesign(one, method = "approx"),
      classes = "samplyr_warning_twophase_approximation"
    ),
    class = "samplyr_warning_lonely_psu"
  )
  withr::local_options(survey.lonely.psu = "fail")

  lin <- function(x) {
    ve <- variance_estimators(x)
    ve$class[ve$estimator == "Taylor linearization"]
  }
  expect_true(grepl("samplyr_warning_lonely_psu", lin(one), fixed = TRUE))
  expect_false(grepl("samplyr_warning_lonely_psu", lin(two), fixed = TRUE))
  # Before phase 2 is drawn, its design on the phase-1 rows reports it.
  planned <- function(n) {
    ve <- variance_estimators(design2(n), phase1)
    row <- ve[ve$estimator == "Taylor linearization", ]
    paste(row$class, row$sample_risk)
  }
  expect_true(grepl("samplyr_warning_lonely_psu", planned(n_one), fixed = TRUE))
  expect_false(grepl(
    "samplyr_warning_lonely_psu",
    planned(n_two),
    fixed = TRUE
  ))
})

test_that("the preview rejects a PPS phase 2 with a one-unit stratum, as the export does", {
  skip_if_slow()
  skip_if_not_installed("survey")
  pop <- data.frame(id = 1:40, size = rep(1:4, 10))
  pop$y <- 10 + pop$id %% 7
  phase1 <- execute(
    sampling_design() |> cluster_by(id) |> draw(n = 20),
    pop,
    seed = 3
  )
  phase1$g <- rep(1:4, times = c(2, 4, 6, 8))
  phase2 <- function(n) {
    suppressMessages(
      execute(
        sampling_design() |>
          stratify_by(g) |>
          cluster_by(id) |>
          draw(n = n, method = "pps_brewer", mos = size),
        phase1,
        seed = 4
      ),
      classes = "samplyr_message_singleton_pool"
    )
  }
  one <- phase2(c(`1` = 1, `2` = 2, `3` = 2, `4` = 2))
  two <- phase2(c(`1` = 2, `2` = 2, `3` = 2, `4` = 2))
  lin <- function(x) {
    ve <- variance_estimators(x)
    ve[ve$estimator == "Taylor linearization", c("status", "class")]
  }

  expect_error(as_svydesign(one), class = "samplyr_error_lonely_psu")
  expect_identical(
    unlist(lin(one), use.names = FALSE),
    c("unsupported", "samplyr_error_lonely_psu")
  )
  expect_no_error(as_svydesign(two))
  expect_false(identical(lin(two)$status, "unsupported"))
  withr::local_options(survey.lonely.psu = "adjust")
  expect_no_error(as_svydesign(one))
  expect_false(identical(lin(one)$status, "unsupported"))
})

test_that("a phase-2 stratum of one unit drawn among several overstates the variance", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # Oracle: enumeration of every phase-2 sample given phase 1. The target is
  # the phase-1 variance estimate plus the phase-2 variance, when pairs exist.
  pop <- data.frame(id = 1:12, g = rep(c("a", "b"), each = 6))
  pop$y <- c(3, 7, 4, 9, 5, 8, 2, 6, 11, 4, 9, 7)
  pop$y100 <- pop$y + 100
  phase1 <- execute(
    sampling_design() |> cluster_by(id) |> draw(n = 8),
    pop,
    seed = 2
  )
  pools <- table(phase1$g)
  expect_true(all(pools >= 3))
  v1 <- diag(vcov(survey::svytotal(~ y + y100, as_svydesign(phase1))))
  t1 <- colSums(as.data.frame(phase1)[c("y", "y100")] * phase1$.weight)

  enumerate <- function(n_h) {
    design <- sampling_design() |>
      stratify_by(g) |>
      cluster_by(id) |>
      draw(n = c(a = n_h, b = n_h))
    needed <- prod(choose(as.vector(pools), n_h))
    seen <- list()
    for (seed in 101:2100) {
      if (length(seen) == needed) {
        break
      }
      s <- execute(design, phase1, seed = seed)
      key <- paste(sort(s$id), collapse = " ")
      if (!is_null(seen[[key]])) {
        next
      }
      des <- suppressWarnings(
        as_svydesign(s),
        classes = "samplyr_warning_lonely_psu"
      )
      t <- survey::svytotal(~ y + y100, des)
      seen[[key]] <- c(coef(t), diag(vcov(t)))
    }
    expect_length(seen, needed)
    do.call(rbind, seen)
  }
  for (n_h in 1:2) {
    r <- enumerate(n_h)
    # Every phase-2 sample is equally likely under stratified SRS.
    expect_equal(colMeans(r[, 1:2]), t1, tolerance = 1e-9)
    v2 <- colMeans(sweep(r[, 1:2], 2, t1)^2)
    target <- v1 + v2
    got <- colMeans(r[, 3:4])
    if (n_h == 2) {
      expect_equal(unname(got), unname(target), tolerance = 1e-9)
    } else {
      expect_true(all(got > target))
      expect_gt(got[[2]] - target[[2]], got[[1]] - target[[1]])
    }
  }
})

test_that("approx and simple warn when phase 2 is drawn within phase-1 units", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # survey weights each phase-1 unit by the phase-2 probability of its first
  # row, a row probability, whereas the unit is in phase 2 with certainty.
  pop <- expand.grid(person = 1:20, psu = 1:60)
  pop$id <- seq_len(nrow(pop))
  pop$y <- stats::rnorm(nrow(pop))
  by_psu <- sampling_design() |> cluster_by(psu) |> draw(n = 12)
  by_element <- sampling_design() |> cluster_by(id) |> draw(n = 240)
  phase2 <- list(
    within = sampling_design() |>
      stratify_by(psu) |>
      cluster_by(id) |>
      draw(n = 3),
    across = sampling_design() |> cluster_by(id) |> draw(n = 40),
    every_row = sampling_design() |>
      stratify_by(psu) |>
      cluster_by(id) |>
      draw(n = 20),
    whole = sampling_design() |> cluster_by(psu) |> draw(n = 6)
  )
  cases <- list(
    list(by_psu, "within", TRUE),
    list(by_psu, "across", TRUE),
    list(by_psu, "every_row", FALSE),
    list(by_psu, "whole", FALSE),
    list(by_element, "across", FALSE)
  )
  checked <- character(0)
  for (case in cases) {
    phase1 <- execute(case[[1]], pop, seed = 1)
    sample <- execute(phase2[[case[[2]]]], phase1, seed = 2)
    label <- paste(
      if (identical(case[[1]], by_psu)) {
        "clusters"
      } else {
        "elements"
      },
      case[[2]]
    )
    for (method in c("full", "approx", "simple")) {
      raised <- character(0)
      withCallingHandlers(
        as_svydesign(sample, method = method),
        warning = function(w) {
          raised <<- c(raised, class(w)[1])
          invokeRestart("muffleWarning")
        }
      )
      expect_identical(
        "samplyr_warning_twophase_approximation" %in% raised,
        case[[3]] && method != "full",
        info = paste(label, method)
      )
    }
    checked <- c(checked, label)
  }
  expect_setequal(
    checked,
    c(
      "clusters within",
      "clusters across",
      "clusters every_row",
      "clusters whole",
      "elements across"
    )
  )
})

phase2_strata_reference <- function(phase1, phase2, strata) {
  df <- as.data.frame(phase1)
  df$all <- "all"
  df$hg <- paste(df$h, df$g)
  df$in2 <- df$id %in% phase2$id
  at <- match(df$id, phase2$id)
  df$f2a <- as.data.frame(phase2)$.fpc_1[at]
  df$f2b <- as.data.frame(phase2)$.fpc_2[at]
  survey::twophase(
    id = list(~psu, ~ psu + id),
    strata = list(NULL, strata),
    fpc = list(~.fpc_1, ~ f2a + f2b),
    subset = ~in2,
    data = df
  )
}

test_that("later-stage strata of phase 2 are in the two-phase export", {
  skip_if_not_installed("survey")
  pop <- twophase_strata_population()
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    execute(pop, seed = 8)

  one_var <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(id) |>
    draw(n = 5) |>
    execute(phase1, seed = 9)
  expect_export_invariants(
    as_svydesign(one_var),
    one_var,
    "y",
    reference = phase2_strata_reference(phase1, one_var, ~ all + h),
    stages = c(1, 2)
  )

  # Two stratification variables give a combined term on every phase-1 row.
  two_vars <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    stratify_by(h, g) |>
    cluster_by(id) |>
    draw(n = 3) |>
    execute(phase1, seed = 9)
  expect_export_invariants(
    as_svydesign(two_vars),
    two_vars,
    "y",
    reference = phase2_strata_reference(phase1, two_vars, ~ all + hg),
    stages = c(1, 2)
  )
})

test_that("double sampling for stratification on two variables is exported", {
  skip_if_not_installed("survey")
  # Phase 2 is stratified on two phase-1 variables, in one stratum term.
  pop <- twophase_strata_population()
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 200) |>
    execute(pop, seed = 8)
  phase2 <- sampling_design() |>
    stratify_by(h, g) |>
    cluster_by(id) |>
    draw(n = 10) |>
    execute(phase1, seed = 9)

  df <- as.data.frame(phase1)
  df$hg <- paste(df$h, df$g)
  df$in2 <- df$id %in% phase2$id
  df$n1h <- stats::ave(df$id, df$hg, FUN = length)
  by_hand <- survey::twophase(
    id = list(~id, ~id),
    strata = list(NULL, ~hg),
    fpc = list(~.fpc_1, ~n1h),
    subset = ~in2,
    data = df
  )

  expect_export_invariants(
    as_svydesign(phase2),
    phase2,
    "y",
    reference = by_hand,
    stages = c(1, 1)
  )
})

test_that("the later-stage strata of a master are kept in an occasion export", {
  skip_if_not_installed("survey")
  pop <- twophase_strata_population(n_psu = 48)
  schedule <- data.frame(
    panel = rep(1:4, times = 4),
    period = rep(1:4, each = 4),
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
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      TRUE
    )
  )
  master <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 16) |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(id) |>
    draw(n = 5) |>
    execute(pop, seed = 3, panels = schedule)
  occasion <- execute(master, period = 1)

  # Master stages at phase 1, activation blocks as phase-2 strata.
  record <- attr(master, "metadata")$panel_assignment
  df <- as.data.frame(master)
  keys <- make_group_key(df, record$key_vars)
  df$.block <- NA_character_
  df$.block_n <- NA_real_
  for (p in seq_along(record$pools)) {
    pool <- record$pools[[p]]
    at <- match(keys, pool$keys)
    rows <- which(!is.na(at))
    b <- rep(seq_along(pool$blocks), pool$blocks)[at[rows]]
    df$.block[rows] <- paste(p, b, sep = ".")
    df$.block_n[rows] <- pool$blocks[b]
  }
  df$.unit <- match(keys, unique(keys))
  df$all <- "all"
  df$.active <- df$.sample_id %in% occasion$.sample_id
  by_hand <- survey::twophase(
    id = list(~ psu + id, ~.unit),
    strata = list(~ all + h, ~.block),
    fpc = list(~ .fpc_1 + .fpc_2, ~.block_n),
    subset = ~.active,
    data = df,
    method = "full"
  )

  expect_export_invariants(
    as_svydesign(occasion, method = "full"),
    occasion,
    "y",
    reference = by_hand,
    stages = c(2, 1)
  )
})

## PPS at phase 2

# The joint probabilities of phase 2 are computed on the phase-1 sample, its
# frame. The phase-2 term is in the Sen-Yates-Grundy form, so with a census
# at phase 1 the export is the single-phase design with the same matrix.
pps_phase2_fixture <- function() {
  set.seed(3)
  frame <- data.frame(
    id = 1:60,
    x = round(stats::runif(60, 5, 50)),
    h = rep(c("a", "b"), 30)
  )
  frame$x[c(3, 8)] <- 400
  frame$y <- 3 * frame$x + stats::rnorm(60, 0, 10)
  frame$dom <- frame$id %% 3 == 0
  frame[sample(60), ]
}

survey_estimates <- function(estimate) {
  c(estimate = unname(coef(estimate)), se = unname(survey::SE(estimate)))
}

test_that("a PPS phase 2 over a census is the single-phase design", {
  skip_if_not_installed("survey")
  frame <- pps_phase2_fixture()
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 60) |>
    execute(frame, seed = 1)
  for (method in c("pps_sampford", "pps_sps")) {
    phase2 <- sampling_design() |>
      stratify_by(h) |>
      draw(n = c(a = 6, b = 5), method = method, mos = x) |>
      execute(phase1, seed = 2)
    expect_identical(sum(as.data.frame(phase2)$.certainty_1), 2L)
    joint <- joint_expectation(phase2, phase1)[[1]]
    reference <- survey::svydesign(
      ids = ~1,
      probs = ~ I(1 / .weight),
      data = as.data.frame(phase2),
      pps = survey::ppsmat(joint),
      variance = "YG"
    )
    exported <- as_svydesign(phase2)

    expect_equal(
      survey_estimates(survey::svytotal(~y, exported)),
      survey_estimates(survey::svytotal(~y, reference))
    )
    expect_equal(
      survey_estimates(survey::svymean(~y, exported)),
      survey_estimates(survey::svymean(~y, reference))
    )
    expect_equal(
      survey_estimates(survey::svytotal(~y, subset(exported, dom))),
      survey_estimates(survey::svytotal(~y, subset(reference, dom)))
    )
  }
})

## survey::ppsmat() zeroes by default every standardized covariance below
## 1e-4 in absolute value, and the export used that default. Over a census of
## three units, the phase-2 SE was 0 against 258.2 for the two-unit SYG form.
test_that("a PPS phase 2 keeps covariances below the ppsmat() default", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:3, m = c(0.99999, 0.6, 0.40001), y = c(1e5, 1, 1))
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 3) |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 2, method = "pps_cps", mos = m) |>
    execute(phase1, seed = 5, frame_digest = "full")
  joint <- joint_expectation(phase2)[[1]]
  pik <- diag(joint)
  syg <- (pik[1] * pik[2] / joint[1, 2] - 1) * (diff(phase2$y / pik))^2
  estimate <- survey::svytotal(~y, as_svydesign(phase2))
  expect_equal(as.numeric(survey::SE(estimate))^2, syg, tolerance = 1e-8)
  expect_gt(syg, 6e4)
})

test_that("with a PPS phase 2, the phase-1 term is that of survey", {
  skip_if_not_installed("survey")
  frame <- pps_phase2_fixture()
  phase1 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 30) |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 10, method = "pps_sampford", mos = x) |>
    execute(phase1, seed = 2)
  exported <- survey::svytotal(~y, as_svydesign(phase2))

  # The survey computation, in the Horvitz-Thompson form, by hand.
  df1 <- as.data.frame(phase1)
  df2 <- as.data.frame(phase2)
  at <- match(df1$id, df2$id)
  df1$in2 <- !is.na(at)
  df1$prob1 <- 1 / df1$.weight
  df1$prob2 <- df1$.weight / df2$.weight[at]
  df1$pop <- nrow(frame)
  joint <- joint_expectation(phase2, phase1)[[1]]
  rows <- at[df1$in2]
  by_hand <- survey::svytotal(
    ~y,
    survey::twophase(
      id = list(~id, ~id),
      probs = list(~prob1, ~prob2),
      fpc = list(~pop, NULL),
      subset = ~in2,
      data = df1,
      pps = list(NULL, survey::ppsmat(joint[rows, rows])),
      method = "full"
    )
  )
  expect_equal(unname(coef(exported)), unname(coef(by_hand)))
  phases <- attr(vcov(exported), "phases")
  expect_equal(phases$phase1, attr(vcov(by_hand), "phases")$phase1)

  # The phase-2 term in the Sen-Yates-Grundy form.
  pi2 <- diag(joint)
  expanded <- df2$y * df2$.weight
  pairs <- (outer(pi2, pi2) - joint) / joint
  syg <- sum(pairs * outer(expanded, expanded, "-")^2) / 2
  expect_equal(c(phases$phase2), syg)
  expect_false(isTRUE(all.equal(
    c(phases$phase2),
    c(attr(vcov(by_hand), "phases")$phase2)
  )))
})

test_that("with a PPS phase 2, the phase-1 probabilities are those of the other routes", {
  skip_if_not_installed("survey")
  set.seed(4)
  frame <- data.frame(
    village = paste0("v", 1:60),
    region = rep(c("A", "B", "C"), each = 20),
    size = round(stats::runif(60, 5, 60))
  )
  frame$y <- 2 * frame$size + stats::rnorm(60)
  phase2 <- sampling_design() |>
    stratify_by(region) |>
    cluster_by(village) |>
    draw(n = 2, method = "pps_sampford", mos = size)
  total_of <- function(phase1, seed = 1) {
    sample <- execute(phase2, execute(phase1, frame, seed = seed), seed = 2)
    exported <- survey::svytotal(~y, as_svydesign(sample))
    expect_equal(unname(coef(exported)), sum(sample$y * sample$.weight))
  }

  # The correction of phase 1 gives the probabilities of both stages.
  total_of(
    sampling_design() |>
      cluster_by(region) |>
      draw(n = 2) |>
      add_stage() |>
      cluster_by(village) |>
      draw(n = 12)
  )
  # The phase-1 weight is passed. Seed 13 selects no village twice, and seed 3
  # gives a village of two rows, a cluster survey cannot use.
  wr <- sampling_design() |>
    cluster_by(village) |>
    draw(n = 15, method = "srswr")
  total_of(wr, seed = 13)
  expect_error(
    total_of(wr, seed = 3),
    class = "samplyr_error_twophase_phase2_pps"
  )
  # Two identifier stages, and no correction from which to derive them.
  expect_error(
    total_of(
      sampling_design() |>
        cluster_by(region) |>
        draw(n = 2, method = "srswr") |>
        add_stage() |>
        cluster_by(village) |>
        draw(n = 12)
    ),
    class = "samplyr_error_twophase_stage_probs"
  )
})

test_that("a phase 2 without a joint-probability export is rejected", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- pps_fixture()
  phase1 <- sampling_design() |>
    cluster_by(eid) |>
    draw(n = 80) |>
    execute(frame, seed = 1)
  refused <- function(phase2, ...) {
    cnd <- expect_error(
      as_svydesign(phase2, ...),
      class = "samplyr_error_twophase_phase2_pps"
    )
    expect_identical(condition_header(cnd), "as_svydesign")
  }

  for (method in c("pps_systematic", "pps_multinomial")) {
    refused(
      sampling_design() |>
        cluster_by(eid) |>
        draw(n = 20, method = method, mos = x) |>
        execute(phase1, seed = 2),
      systematic_variance = "approximate"
    )
  }
  clustered <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 20) |>
    execute(frame, seed = 1)
  refused(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 6, method = "pps_sampford", mos = x) |>
      add_stage() |>
      cluster_by(eid) |>
      draw(n = 2) |>
      execute(clustered, seed = 2)
  )
  sampford <- sampling_design() |>
    cluster_by(eid) |>
    draw(n = 20, method = "pps_sampford", mos = x) |>
    execute(phase1, seed = 2)
  expect_s3_class(as_svydesign(sampford, method = "full"), "twophase2")
  refused(sampford, method = "approx")
  refused(sampford, method = "simple")
  refused(sampford, pps = "brewer")

  srs_phase2 <- sampling_design() |>
    cluster_by(eid) |>
    draw(n = 20) |>
    execute(phase1, seed = 2)
  expect_no_error(as_svydesign(srs_phase2))
  refused(srs_phase2, pps = "brewer")
})

test_that("a phase 2 of clusters with several rows is rejected with joint probabilities", {
  skip_if_not_installed("survey")
  # survey indexes a phase-2 joint matrix by row, so a cluster's probabilities
  # repeated over rows give neither the HT nor the SYG variance.
  frame <- pps_fixture()
  phase1 <- sampling_design() |>
    draw(n = 80) |>
    execute(frame, seed = 1)
  for (method in twophase_joint_methods) {
    phase2 <- sampling_design() |>
      cluster_by(psu) |>
      draw(n = 6, method = method, mos = x) |>
      execute(phase1, seed = 2)
    for (how in c("full", "approx")) {
      expect_error(
        as_svydesign(phase2, method = how),
        class = "samplyr_error_twophase_phase2_pps",
        info = paste(method, how)
      )
    }
    taylor <- variance_estimators(phase2)[1, ]
    expect_identical(taylor$status, "unsupported", info = method)
    expect_identical(
      taylor$class,
      "samplyr_error_twophase_phase2_pps",
      info = method
    )
  }
  # Without a joint export, the report states that reason, as the export does.
  systematic <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_systematic", mos = x) |>
    execute(phase1, seed = 2)
  expect_error(
    as_svydesign(systematic),
    "does not support \"pps_systematic\" at\\s+phase 2",
    class = "samplyr_error_twophase_phase2_pps"
  )
  taylor <- variance_estimators(systematic)[1, ]
  expect_identical(taylor$class, "samplyr_error_twophase_phase2_pps")
  expect_match(taylor$note, "^No two-phase variance for pps_systematic")
  # Equal probabilities require no matrix, so the clusters are exported.
  srs <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    execute(phase1, seed = 2)
  expect_s3_class(as_svydesign(srs), "twophase2")
})

test_that("a two-phase object of another layout in survey is rejected", {
  skip_if_not_installed("survey")
  square <- Matrix::Diagonal(2)
  laid_out <- function(dcheck, class = "twophase2") {
    structure(list(dcheck = dcheck), class = class)
  }
  expect_s3_class(
    twophase_phase2_syg(laid_out(list(phase2 = square, full = square)), 2L),
    "twophase2"
  )
  for (other in list(
    laid_out(list(phase2 = square, full = square), class = "twophase"),
    laid_out(list(full = square)),
    laid_out(list(phase2 = square)),
    laid_out(list(phase2 = square, full = Matrix::Diagonal(3))),
    laid_out(list(phase2 = diag(2), full = square))
  )) {
    cnd <- expect_error(
      twophase_phase2_syg(other, 2L),
      class = "samplyr_error_twophase_phase2_pps"
    )
    expect_match(conditionMessage(cnd), "Sen-Yates-Grundy")
  }
})

test_that("pps is not supported for an occasion export", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:400, value = (1:400) / 4)
  schedule <- data.frame(
    panel = rep(1:2, times = 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  master <- sampling_design() |>
    draw(n = 60) |>
    execute(frame, seed = 42, panels = schedule)
  occasion <- execute(master, period = 1)
  expect_no_error(as_svydesign(occasion))
  expect_error(
    as_svydesign(occasion, pps = "brewer"),
    class = "samplyr_error_survey_argument"
  )
  expect_error(
    as_svydesign(occasion, pps = "brewer", method = "full"),
    class = "samplyr_error_twophase_phase2_pps"
  )
})

## Phase-1 strata of unequal size
#
# An occasion has a fixed share of each phase-1 stratum, so its weights add up
# to the stratum size in every sample, and adding a constant to the outcome
# cannot change the variance of its total. With unequal sample sizes, this
# requires the count of each phase-1 stratum to be matched to its own rows.

unequal_take_occasion <- function(takes, seed = 3) {
  pop <- data.frame(
    id = 1:4000,
    region = rep(c("a", "b", "c", "d"), each = 1000)
  )
  pop$y <- 100 + stats::rnorm(nrow(pop), 0, 20)
  pop$y_shifted <- pop$y + 1000
  rotation <- expand.grid(panel = 1:4, period = 1:8)
  rotation$active <- ((rotation$period - rotation$panel) %% 4) < 2
  master <- sampling_design() |>
    stratify_by(region) |>
    draw(n = takes) |>
    execute(pop, seed = seed, panels = rotation)
  execute(master, period = 5)
}

test_that("the variance of a two-phase total does not depend on the level of the outcome", {
  skip_if_not_installed("survey")
  svy <- as_svydesign(
    unequal_take_occasion(c(a = 5, b = 6, c = 7, d = 9)),
    method = "full"
  )
  v <- stats::vcov(survey::svytotal(~y, svy))[1, 1]
  v_shifted <- stats::vcov(survey::svytotal(~y_shifted, svy))[1, 1]
  expect_gt(v, 0)
  expect_equal(v_shifted, v, tolerance = 1e-8)
})

test_that("the phase-1 term is that of survey where its stratum counts agree", {
  skip_if_not_installed("survey")
  occasion <- unequal_take_occasion(8)
  rebuilt <- as_svydesign(occasion, method = "full")
  local_mocked_bindings(twophase_phase1_aligned = function(result) result)
  as_built <- as_svydesign(occasion, method = "full")
  expect_equal(
    as.matrix(rebuilt$dcheck$full),
    as.matrix(as_built$dcheck$full),
    tolerance = 1e-12
  )
})

## Domains after a calibration of phase 2
#
# Reference: the two-phase variance from the joint terms of a simple random
# phase 1 and a stratified phase 2, computed from the sizes of the design. The
# phase-2 term applies to the residuals of the domain variable.

test_that("a domain of a calibrated two-phase export has the variance of its residuals", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    g = rep(1:4, 100),
    h = rep(1:2, each = 200),
    x = 1 + (1:400) %% 7
  )
  frame$y <- 5 + 3 * frame$x + frame$g + (1:400) %% 5
  phase1 <- sampling_design() |>
    draw(n = 200) |>
    execute(frame, seed = 2)
  phase2 <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 20) |>
    execute(phase1, seed = 3)
  p1 <- 200 / 400
  p2 <- 20 / as.vector(table(phase1$h))[phase2$h]
  n <- nrow(phase2)
  d1 <- matrix(-(1 - p1) / (200 - 1), n, n)
  diag(d1) <- 1 - p1
  d2 <- -outer(phase2$h, phase2$h, "==") * (1 - p2) / (20 - 1)
  diag(d2) <- 1 - p2
  full <- d1 + d2 - d1 * d2

  population <- c(nrow(phase1), sum(phase1$x))
  x <- cbind(1, phase2$x)
  inside <- phase2$g <= 2
  z <- phase2$y * inside
  g <- 1 +
    x %*% solve(crossprod(x, x / p2)) %*% (population - colSums(x / p2))
  value <- as.vector(g) * z / (p1 * p2)
  residual <- calibrated_residuals(z, x, 1 / p2, population) / p1
  variance <- function(e) {
    as.numeric(value %*% (full - d2) %*% value + e %*% d2 %*% e)
  }

  svy <- as_svydesign(phase2, method = "full")
  expect_equal(
    as.numeric(stats::vcov(survey::svytotal(~y, subset(svy, g <= 2)))),
    as.numeric((z / (p1 * p2)) %*% full %*% (z / (p1 * p2)))
  )
  calibrated <- survey::calibrate(svy, ~x, phase = 2)
  by <- survey::svyby(~y, ~ g <= 2, calibrated, survey::svytotal)
  # The export has the rows of phase 2 in the order of phase 1.
  kept <- calibrated$phase1$sample$variables$g <= 2
  errors <- list(
    subset = survey::svytotal(~y, subset(calibrated, g <= 2)),
    logical = survey::svytotal(~y, calibrated[kept, ]),
    numeric = survey::svytotal(~y, calibrated[which(kept), ]),
    svyby = by[by[[1]], ]
  )
  for (route in names(errors)) {
    expect_equal(
      as.numeric(survey::SE(errors[[route]]))[1],
      sqrt(variance(residual)),
      label = route
    )
  }
  expect_equal(
    coef(errors$subset),
    sum(value),
    ignore_attr = TRUE
  )
  # Columns are selected in both phases.
  expect_named(svy[, "y"]$phase1$sample$variables, "y")
})
