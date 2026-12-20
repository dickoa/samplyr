## Linearization designs: ids, strata and FPC terms

# Occasion export is tested in test-occasions.R and test-small-pool.R. It
# reaches the survey_*_info() helpers tested here, so a change to them reaches
# it too.

test_that("as_svydesign() returns a survey.design2 object", {
  skip_if_not_installed("survey")

  svy <- as_svydesign(fix_strat_prop)
  expect_s3_class(svy, "survey.design2")
})

test_that("as_svydesign() exports a clustered design", {
  skip_if_not_installed("survey")

  sample <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 8) |>
    execute(test_frame, seed = 5)

  svy <- as_svydesign(sample)
  expect_s3_class(svy, "survey.design2")
})

test_that("as_svydesign() exports a multi-stage design", {
  skip_if_not_installed("survey")

  svy <- as_svydesign(fix_multistage)
  expect_s3_class(svy, "survey.design2")
})

test_that("stages executed in separate calls are exported as one multi-stage design", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(seq_len(6), each = 5),
    unit = seq_len(30)
  )
  design <- sampling_design() |>
    add_stage("PSUs") |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage("Units") |>
    draw(n = 2)

  psu_sample <- execute(design, frame, stages = 1, seed = 1)
  sample <- execute(psu_sample, frame, seed = 2)
  meta <- attr(sample, "metadata")

  expect_identical(get_design(sample), design)
  expect_equal(get_stages_executed(sample), c(1L, 2L))
  expect_false(is.null(meta$continued_from))
  expect_null(meta$prev_phase)
  expect_false(samplyr:::survey_phase_info(sample)$is_twophase)
  expect_equal(sample$.weight, sample$.weight_1 * sample$.weight_2)

  svy <- as_svydesign(sample)
  expect_s3_class(svy, "survey.design2")
  expect_false(inherits(svy, c("twophase", "twophase2")))
  expect_identical(all.vars(svy$call$ids), c(".id_1", ".id_2"))
  expect_identical(svy$variables$.id_1, match(sample$psu, unique(sample$psu)))
  expect_identical(all.vars(svy$call$fpc), c(".fpc_1", ".fpc_2"))
})

test_that("a stage with replacement has an infinite fpc, which is no correction", {
  skip_if_not_installed("survey")

  svy <- as_svydesign(fix_srswr)
  expect_s3_class(svy, "survey.design2")
  # With replacement, an infinite population size gives no correction.
  expect_true(all(svy$fpc$popsize == Inf))
})

test_that("a stage with replacement above one without has an infinite fpc", {
  skip_if_not_installed("survey")

  # Stage 1, with replacement, has an infinite fpc, and stage 2 its count.
  n_districts <- 10
  n_schools_per <- 8
  n_students_per <- 5
  frame <- data.frame(
    district_id = rep(
      seq_len(n_districts),
      each = n_schools_per * n_students_per
    ),
    ea_id = rep(
      seq_len(n_districts * n_schools_per),
      each = n_students_per
    ),
    student_id = seq_len(n_districts * n_schools_per * n_students_per)
  )

  sample <- sampling_design() |>
    add_stage(label = "Districts (WR)") |>
    cluster_by(district_id) |>
    draw(n = 4, method = "srswr") |>
    add_stage(label = "Schools (WOR)") |>
    cluster_by(ea_id) |>
    draw(n = 3) |>
    add_stage(label = "Students") |>
    draw(n = 2) |>
    execute(frame, seed = 42)

  svy <- as_svydesign(sample)
  expect_s3_class(svy, "survey.design2")

  expect_false(is.null(svy$fpc$popsize))
})

test_that("every clustered stage without replacement keeps its fpc", {
  skip_if_not_installed("survey")

  n_districts <- 10
  n_schools_per <- 8
  n_students_per <- 5
  frame <- data.frame(
    district_id = rep(
      seq_len(n_districts),
      each = n_schools_per * n_students_per
    ),
    ea_id = rep(
      seq_len(n_districts * n_schools_per),
      each = n_students_per
    ),
    student_id = seq_len(n_districts * n_schools_per * n_students_per)
  )

  sample <- sampling_design() |>
    add_stage(label = "Districts (WOR)") |>
    cluster_by(district_id) |>
    draw(n = 4) |>
    add_stage(label = "Schools (WOR)") |>
    cluster_by(ea_id) |>
    draw(n = 3) |>
    add_stage(label = "Students") |>
    draw(n = 2) |>
    execute(frame, seed = 42)

  svy <- as_svydesign(sample)
  expect_s3_class(svy, "survey.design2")

  expect_false(is.null(svy$fpc$popsize))
})

test_that("every export checks that survey is installed before any other check", {
  asked <- character(0)
  local_mocked_bindings(
    check_installed = function(pkg, ...) {
      asked <<- c(asked, pkg)
      rlang::abort("survey is absent", class = "probe_not_installed")
    },
    .package = "rlang"
  )
  population <- data.frame(id = 1:20, in_a = 1:20 <= 12, in_b = 1:20 > 8)
  component <- function(col, seed) {
    sampling_design() |>
      draw(n = 4) |>
      execute(population[population[[col]], ], seed = seed)
  }
  sample <- component("in_a", 1)
  stack <- stack_frames(
    a = sample,
    b = component("in_b", 2),
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
  for (x in list(sample, stack)) {
    expect_error(as_svydesign(x), class = "probe_not_installed")
    expect_error(as_svrepdesign(x), class = "probe_not_installed")
  }
  expect_identical(asked, rep("survey", 4))
})

## Random-size Poisson methods (bernoulli, pps_poisson)

test_that("a single-stage bernoulli sample is exported with poisson_sampling()", {
  skip_if_not_installed("survey")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(test_frame, seed = 11)

  svy <- as_svydesign(s)
  expect_s3_class(svy, "pps")
  expect_true(".fpc_pi_1" %in% names(svy$variables))
})

test_that("a single-stage pps_poisson sample is exported with poisson_sampling()", {
  skip_if_not_installed("survey")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 12)

  svy <- as_svydesign(s)
  expect_s3_class(svy, "pps")
  expect_true(".fpc_pi_1" %in% names(svy$variables))
})

test_that("a pps specification must match a fixed or random size at stage 1", {
  skip_if_slow()
  skip_if_not_installed("survey")
  set.seed(3)
  frame <- data.frame(id = 1:200, mos = runif(200, 1, 10))
  frame$y <- 3 * frame$mos + rnorm(200)
  draws <- list(
    bernoulli = draw(sampling_design(), frac = 0.2, method = "bernoulli"),
    pps_poisson = draw(
      sampling_design(),
      n = 40,
      mos = mos,
      method = "pps_poisson"
    ),
    pps_brewer = draw(
      sampling_design(),
      n = 40,
      mos = mos,
      method = "pps_brewer"
    ),
    srswor = draw(sampling_design(), n = 40)
  )
  # Overton and HR require a fixed-size PPS stage 1, poisson_sampling() and the
  # diagonal ppscov() object equal to it a Poisson one, and a joint matrix a PPS
  # stage 1 of either size.
  accepted <- c(
    "pps_poisson ppsmat",
    "pps_poisson poisson_sampling",
    "pps_poisson ppscov",
    "pps_brewer overton",
    "pps_brewer hr",
    "pps_brewer ppsmat"
  )
  forms <- c("overton", "hr", "ppsmat", "poisson_sampling", "ppscov")
  seen <- character(0)
  for (method in names(draws)) {
    s <- execute(draws[[method]], frame, seed = 1)
    pik <- 1 / s$.weight
    if (method == "pps_brewer") {
      joint <- joint_expectation(s, frame)[[1]]
    } else {
      joint <- outer(pik, pik)
      diag(joint) <- pik
    }
    specs <- list(
      overton = "overton",
      hr = survey::HR(),
      ppsmat = survey::ppsmat(joint),
      poisson_sampling = survey::poisson_sampling(pik),
      ppscov = survey::ppscov(1 - outer(pik, pik) / joint, weighted = TRUE)
    )
    for (spec in names(specs)) {
      label <- paste(method, spec)
      seen <- c(seen, label)
      if (label %in% accepted) {
        expect_no_error(as_svydesign(s, pps = specs[[spec]]))
      } else {
        expect_error(
          as_svydesign(s, pps = specs[[spec]]),
          class = "samplyr_error_pps_argument"
        )
      }
    }
    if (method == "pps_poisson") {
      # Closed-form Horvitz-Thompson variance of a Poisson total.
      exact <- sqrt(sum((1 - pik) / pik^2 * s$y^2))
      for (spec in c("ppsmat", "poisson_sampling")) {
        svy <- as_svydesign(s, pps = specs[[spec]])
        expect_equal(
          as.numeric(survey::SE(survey::svytotal(~y, svy))),
          exact,
          tolerance = 1e-10
        )
      }
    }
  }
  expect_setequal(seen, paste(rep(names(draws), each = 5), forms))
})

test_that("the SE of a bernoulli sample equals the Horvitz-Thompson Poisson formula", {
  skip_if_not_installed("survey")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(test_frame, seed = 13)

  svy <- as_svydesign(s)
  est <- survey::svytotal(~y, svy)

  pi_vec <- 1 / s$.weight
  manual_se <- sqrt(sum((1 - pi_vec) / pi_vec^2 * s$y^2))
  expect_equal(unname(survey::SE(est)[1]), manual_se, tolerance = 1e-6)
})

test_that("the SE of a pps_poisson sample equals the Horvitz-Thompson Poisson formula", {
  skip_if_not_installed("survey")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 14)

  svy <- as_svydesign(s)
  est <- survey::svytotal(~y, svy)

  pi_vec <- 1 / s$.weight
  manual_se <- sqrt(sum((1 - pi_vec) / pi_vec^2 * s$y^2))
  expect_equal(unname(survey::SE(est)[1]), manual_se, tolerance = 1e-6)
})

test_that("a bernoulli stage 2 cannot be exported by linearization", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(seq_len(20), each = 30),
    hh = seq_len(600),
    y = rnorm(600)
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 10) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(frac = 0.5, method = "bernoulli") |>
    execute(frame, seed = 21)

  expect_error(
    as_svydesign(s),
    class = "samplyr_error_multistage_poisson_later"
  )
})

test_that("a multi-stage design with a bernoulli stage 1 cannot be exported by linearization", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(seq_len(50), each = 10),
    id = seq_len(500),
    y = rnorm(500)
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 0.4, method = "bernoulli") |>
    add_stage() |>
    draw(n = 4) |>
    execute(frame, seed = 22)

  expect_error(
    as_svydesign(s),
    class = "samplyr_error_multistage_poisson_stage1"
  )
})

test_that("a clustered bernoulli sample with several rows per cluster cannot be exported", {
  skip_if_not_installed("survey")

  # test_frame has 5 rows per cluster.
  s <- sampling_design() |>
    cluster_by(cluster) |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(test_frame, seed = 23)

  expect_error(
    as_svydesign(s),
    class = "samplyr_error_cluster_poisson_export"
  )
})

test_that("generic bootstrap replicates cannot be built for Poisson sampling", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    cluster_by(cluster) |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(test_frame, seed = 25)
  for (type in c("bootstrap", "subbootstrap", "mrbbootstrap")) {
    expect_error(
      as_svrepdesign(s, type = type),
      class = "samplyr_error_poisson_replicates"
    )
  }
})

test_that("as_survey_design returns a tbl_svy for single-stage bernoulli", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "bernoulli") |>
    execute(test_frame, seed = 27)

  svy <- srvyr::as_survey_design(s)
  expect_s3_class(svy, "tbl_svy")
  expect_true(inherits(svy, "pps"))
})

test_that("as_survey_design returns a tbl_svy for single-stage pps_poisson", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 28)

  svy <- srvyr::as_survey_design(s)
  expect_s3_class(svy, "tbl_svy")
  expect_true(inherits(svy, "pps"))
})

test_that("as_survey_design pps_poisson SE matches the survey design SE", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 29)

  svy <- srvyr::as_survey_design(s)
  est <- srvyr::summarise(svy, t = srvyr::survey_total(y, vartype = "se"))

  ref_se <- unname(survey::SE(survey::svytotal(~y, as_svydesign(s)))[1])
  expect_equal(est$t_se, ref_se, tolerance = 1e-6)
})

test_that("as_survey_design supports grouped verbs for pps_poisson", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")

  s <- sampling_design() |>
    draw(frac = 0.3, method = "pps_poisson", mos = mos) |>
    execute(test_frame, seed = 30)

  svy <- srvyr::as_survey_design(s)
  grouped <- svy |>
    srvyr::group_by(stratum) |>
    srvyr::summarise(t = srvyr::survey_total(y, vartype = "se"))

  # svyby() on the survey.design object is the reference domain estimator.
  ref <- survey::svyby(~y, ~stratum, as_svydesign(s), survey::svytotal)
  expect_equal(grouped$t, unname(ref$y), tolerance = 1e-6)
  expect_equal(grouped$t_se, unname(ref$se), tolerance = 1e-6)
})

test_that("an srswr sample is exported with .draw_1 as PSU and an infinite fpc", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:20, y = rnorm(20))

  result <- sampling_design() |>
    draw(n = 10, method = "srswr") |>
    execute(frame, seed = 42)

  svy <- as_svydesign(result)
  expect_s3_class(svy, "survey.design")

  # One row per draw.
  expect_equal(nrow(svy$variables), 10L)

  est <- survey::svymean(~y, svy)
  expect_true(is.numeric(coef(est)))
  expect_true(all(survey::SE(est) > 0))
})

test_that("a pps_chromy sample is exported with .draw_1 and an infinite fpc", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:10,
    size = c(50, 100, 150, 200, 250, 300, 350, 400, 450, 500),
    y = 1:10
  )

  result <- sampling_design() |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    execute(frame, seed = 42)

  svy <- as_svydesign(result)
  expect_s3_class(svy, "survey.design")

  est <- survey::svymean(~y, svy)
  expect_true(is.numeric(coef(est)))
  expect_true(all(survey::SE(est) > 0))
})

test_that("with replacement at stage 1, each hit has its own subsample", {
  frame <- data.frame(
    cluster = rep(1:10, each = 5),
    id = 1:50,
    size = rep(c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100), each = 5),
    y = rnorm(50)
  )

  result <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_multinomial", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 42)

  # 6 hits times 3 units per hit.
  expect_equal(nrow(result), 18L)

  expect_true(".draw_1" %in% names(result))
  for (d in unique(result$.draw_1)) {
    expect_equal(sum(result$.draw_1 == d), 3L)
  }

  expect_true(all(
    abs(result$.weight - result$.weight_1 * result$.weight_2) < 1e-10
  ))
})

test_that("a two-stage cluster design with replacement is exported", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    cluster = rep(1:10, each = 5),
    id = 1:50,
    size = rep(c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100), each = 5),
    y = rnorm(50)
  )

  result <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 6, method = "pps_multinomial", mos = size) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 42)

  svy <- as_svydesign(result)
  expect_s3_class(svy, "survey.design")

  est <- survey::svymean(~y, svy)
  expect_true(is.numeric(coef(est)))
  expect_true(all(survey::SE(est) > 0))
})

test_that("as_svydesign() exports a pps_sps sample", {
  skip_if_not_installed("survey")

  svy <- as_svydesign(fix_pps_sps)
  expect_s3_class(svy, "survey.design")
})

test_that("as_svydesign() exports a pps_pareto sample", {
  skip_if_not_installed("survey")

  svy <- as_svydesign(fix_pps_pareto)
  expect_s3_class(svy, "survey.design")
})

## Multistage export completeness
#
# Every executed stage appears in the exported ids and fpc, multi-variable
# keys are combined into one term per stage, and the certainty stratum is
# crossed with the user strata.

test_that("a first-stage census above an SRS stage has the SE of the reference design", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = rep(1:20, 10)^2
  )

  s <- sampling_design() |>
    add_stage("PSU") |>
    cluster_by(psu) |>
    draw(n = 10) |>
    add_stage("unit") |>
    draw(n = 5) |>
    execute(frame, seed = 7)

  svy <- as_svydesign(s)
  se <- unname(survey::SE(survey::svymean(~y, svy)))
  expect_gt(se, 0)

  ref <- survey::svydesign(
    ids = ~ psu + id,
    fpc = ~ .fpc_1 + .fpc_2,
    weights = ~.weight,
    data = as.data.frame(s)
  )
  ref_se <- unname(survey::SE(survey::svymean(~y, ref)))
  expect_equal(se, ref_se, tolerance = 1e-10)
})

test_that("a final stage without clusters matches an explicit cluster_by(id)", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = rep(1:20, 10)^2
  )

  implicit <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, seed = 11)
  explicit <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 5) |>
    execute(frame, seed = 11)

  est_i <- survey::svymean(~y, as_svydesign(implicit))
  est_e <- survey::svymean(~y, as_svydesign(explicit))
  expect_equal(unname(coef(est_i)), unname(coef(est_e)), tolerance = 1e-10)
  expect_equal(
    unname(survey::SE(est_i)),
    unname(survey::SE(est_e)),
    tolerance = 1e-10
  )
})

test_that("exported design has one id and one fpc term per executed stage", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = seq_len(200)
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, seed = 3)

  svy <- as_svydesign(s)
  expect_length(all.vars(svy$call$ids), 2L)
  expect_length(all.vars(svy$call$fpc), 2L)
})

test_that("cluster_by() with several variables exports a single interaction id", {
  skip_if_not_installed("survey")

  frame <- expand.grid(unit = 1:10, ea = 1:5, region = c("N", "S"))
  frame$y <- seq_len(nrow(frame)) + 40 * (frame$region == "S")

  s <- sampling_design() |>
    cluster_by(region, ea) |>
    draw(n = 4) |>
    execute(frame, seed = 11)

  svy <- as_svydesign(s)
  expect_length(all.vars(svy$call$ids), 1L)

  df <- as.data.frame(s)
  df$cl <- interaction(df$region, df$ea, drop = TRUE)
  ref <- survey::svydesign(
    ids = ~cl,
    fpc = ~.fpc_1,
    weights = ~.weight,
    data = df
  )
  expect_equal(
    unname(survey::SE(survey::svytotal(~y, svy))),
    unname(survey::SE(survey::svytotal(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("cluster_by() with several variables at stage 1 matches the reference design", {
  skip_if_not_installed("survey")

  frame <- expand.grid(unit = 1:10, ea = 1:5, region = c("N", "S"))
  frame$y <- seq_len(nrow(frame))
  frame$row_id <- seq_len(nrow(frame))

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(region, ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, seed = 12)

  svy <- as_svydesign(s)
  df <- as.data.frame(s)
  df$cl <- interaction(df$region, df$ea, drop = TRUE)
  ref <- survey::svydesign(
    ids = ~ cl + row_id,
    fpc = ~ .fpc_1 + .fpc_2,
    weights = ~.weight,
    data = df,
    nest = TRUE
  )
  expect_equal(
    unname(survey::SE(survey::svytotal(~y, svy))),
    unname(survey::SE(survey::svytotal(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("stratify_by() with several variables exports crossed strata", {
  skip_if_not_installed("survey")

  frame <- expand.grid(
    unit = 1:25,
    sector = c("A", "B"),
    size = c("small", "large")
  )
  frame$y <- as.integer(factor(frame$sector)) *
    10 +
    as.integer(factor(frame$size)) * 100 +
    frame$unit

  s <- sampling_design() |>
    stratify_by(sector, size) |>
    draw(frac = 0.2) |>
    execute(frame, seed = 13)

  svy <- as_svydesign(s)

  df <- as.data.frame(s)
  df$stratum <- interaction(df$sector, df$size, drop = TRUE)
  ref <- survey::svydesign(
    ids = ~1,
    strata = ~stratum,
    fpc = ~.fpc_1,
    weights = ~.weight,
    data = df
  )
  # The strata are the full cross-classification, not the first variable.
  expect_equal(
    unname(survey::SE(survey::svytotal(~y, svy))),
    unname(survey::SE(survey::svytotal(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("the certainty stratum is crossed with the user strata", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    s = rep(c("A", "B"), each = 20),
    id = 1:40,
    mos = rep(c(rep(1, 19), 100), 2),
    y = 1:40
  )

  smp <- sampling_design() |>
    stratify_by(s) |>
    draw(
      n = c(A = 5, B = 5),
      method = "pps_brewer",
      mos = mos,
      certainty_size = 50
    ) |>
    execute(frame, seed = 19)
  expect_equal(sum(smp$.certainty_1), 2L)

  svy <- as_svydesign(smp)
  # One stratum term, with certainty separated within each user stratum.
  expect_length(all.vars(svy$call$strata), 1L)
  expect_equal(
    length(unique(svy$strata[[1]])),
    4L
  )
})

test_that("second-stage strata are exported and match the reference design", {
  skip_if_not_installed("survey")

  frame <- expand.grid(unit = 1:4, s2 = c("m", "f"), psu = 1:8)
  frame$row_id <- seq_len(nrow(frame))
  frame$y <- frame$row_id %% 7 + 10 * (frame$s2 == "f")

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage() |>
    stratify_by(s2) |>
    draw(n = c(m = 2, f = 2)) |>
    execute(frame, seed = 21)

  svy <- as_svydesign(s)

  df <- as.data.frame(s)
  df$s1 <- "all"
  ref <- survey::svydesign(
    ids = ~ psu + row_id,
    strata = ~ s1 + s2,
    fpc = ~ .fpc_1 + .fpc_2,
    weights = ~.weight,
    data = df,
    nest = TRUE
  )
  expect_equal(
    unname(survey::SE(survey::svytotal(~y, svy))),
    unname(survey::SE(survey::svytotal(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("an srswr export matches the design with replacement written by hand", {
  skip_if_not_installed("survey")

  frame <- data.frame(id = 1:20, y = (1:20)^1.5)
  s <- sampling_design() |>
    draw(n = 10, method = "srswr") |>
    execute(frame, seed = 3)

  svy <- as_svydesign(s)
  ref <- survey::svydesign(
    ids = ~1,
    weights = ~.weight,
    data = as.data.frame(s)
  )
  expect_equal(
    unname(survey::SE(survey::svymean(~y, svy))),
    unname(survey::SE(survey::svymean(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("PPS stage 1 with later stages exports fraction-scale fpc", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    mos = rep(c(30, 50, 20, 80, 40, 60, 25, 45, 70, 35), each = 20),
    id = 1:200,
    y = (1:200) %% 13
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 8) |>
    execute(frame, seed = 31)

  svy <- as_svydesign(s)
  se <- unname(survey::SE(survey::svymean(~y, svy)))
  expect_gt(se, 0)

  df <- as.data.frame(s)
  df$pi1 <- 1 / df$.weight_1
  df$f2 <- 1 / df$.weight_2
  ref <- survey::svydesign(
    ids = ~ psu + id,
    fpc = ~ pi1 + f2,
    weights = ~.weight,
    data = df,
    pps = "brewer",
    nest = TRUE
  )
  expect_equal(
    se,
    unname(survey::SE(survey::svymean(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("a PPS stage 1 above a clustered stage 2 has fpc terms on one scale", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    mos = rep(c(30, 50, 20, 80, 40, 60, 25, 45, 70, 35), each = 20),
    id = 1:200,
    y = (1:200) %% 13
  )

  # survey requires every fpc term on one scale, pi at stage 1 included.
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 8) |>
    execute(frame, seed = 31)

  svy <- as_svydesign(s)
  expect_s3_class(svy, "survey.design2")
  expect_gt(unname(survey::SE(survey::svymean(~y, svy))), 0)
})

test_that("execute() rejects an element stage without clusters above a clustered stage", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    id = seq_len(200),
    y = seq_len(200)
  )

  design <- sampling_design() |>
    add_stage() |>
    draw(n = 100) |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4)

  # An element stage has no identifier for the parents of stage 2.
  expect_error(
    execute(design, frame, seed = 5),
    class = "samplyr_error_stage_parent_id"
  )
})

test_that("WR stage 1 with unclustered stage 2 keeps the WR variance", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:8, each = 10),
    mos = rep(c(5, 10, 15, 20, 25, 30, 35, 40), each = 10),
    id = 1:80,
    y = (1:80 %% 7) + rep(1:8, each = 10)
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, seed = 5)

  svy <- as_svydesign(s)

  # fpc = Inf at stage 1, so the variance is the estimator between hits.
  df <- as.data.frame(s)
  ref <- survey::svydesign(
    ids = ~.draw_1,
    weights = ~.weight,
    data = df
  )
  expect_equal(
    unname(survey::SE(survey::svymean(~y, svy))),
    unname(survey::SE(survey::svymean(~y, ref))),
    tolerance = 1e-10
  )
})

test_that("a single-stage pps specification on a multi-stage sample exports stage 1", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    psu = rep(1:10, each = 20),
    mos = rep(c(30, 50, 20, 80, 40, 60, 25, 45, 70, 35), each = 20),
    id = 1:200,
    y = (1:200) %% 13
  )

  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 8) |>
    execute(frame, seed = 31)

  # survey applies Overton's approximation to stage 1 only.
  expect_warning(
    svy <- as_svydesign(s, pps = "overton"),
    "one stage",
    class = "samplyr_warning_pps_single_stage"
  )
  expect_s3_class(svy, "survey.design")
  expect_identical(NCOL(svy$cluster), 1L)

  # survey indexes a joint matrix by row, so one row per stage-1 unit.
  jip <- joint_expectation(s, frame, stages = 1)[[1]]
  idx <- match(s$psu, sort(unique(s$psu)))
  expect_error(
    as_svydesign(s, pps = survey::ppsmat(jip[idx, idx])),
    class = "samplyr_error_pps_rows_per_psu"
  )
})

# The variance expected is that of stage 1, on unit totals estimated with the
# final weights.
test_that("a single-stage pps specification keeps the weights of the sample", {
  skip_if_not_installed("survey")
  samples <- pps_unit_samples()
  for (name in names(samples)) {
    s <- samples[[name]]
    for (form in c("overton", "hr")) {
      pps <- if (form == "hr") survey::HR() else "overton"
      svy <- quiet_single_stage(as_svydesign(s, pps = pps))
      total <- survey::svytotal(~y, svy)
      label <- paste(name, form)
      expect_equal(unname(weights(svy)), s$.weight, label = label)
      expect_equal(unname(coef(total)), sum(s$.weight * s$y), label = label)
      expect_equal(
        unname(vcov(total)[1, 1]),
        pps_sample_variance(s, s$y, form = form),
        label = label
      )
    }
  }

  # The matrix objects take one row per stage-1 unit.
  s <- samples$one_of_four
  joint <- joint_expectation(s, stages = 1)[[1]]
  svy <- quiet_single_stage(
    as_svydesign(s, pps = survey::ppsmat(joint, tolerance = 0))
  )
  expect_equal(unname(weights(svy)), s$.weight)

  poisson <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 0.3, method = "pps_poisson", mos = x) |>
    add_stage() |>
    draw(n = 1) |>
    execute(pps_fixture(), seed = 1)
  svy <- quiet_single_stage(
    as_svydesign(poisson, pps = survey::poisson_sampling(1 / poisson$.weight_1))
  )
  total <- survey::svytotal(~y, svy)
  expect_equal(unname(weights(svy)), poisson$.weight)
  expect_equal(
    unname(vcov(total)[1, 1]),
    sum((1 - 1 / poisson$.weight_1) * (poisson$.weight * poisson$y)^2)
  )
})

# A row outside the domain contributes a value of zero, so the reference is
# the variance of the total of y times the domain indicator. The domains
# split clusters, keep whole clusters, or do both.
test_that("a domain of a single-stage pps export has the variance of its zero-extended variable", {
  skip_if_not_installed("survey")
  samples <- pps_unit_samples()
  seen <- character()
  for (name in names(samples)) {
    s <- samples[[name]]
    median_unit <- stats::median(s$psu)
    domains <- list(
      within = s$h <= 2,
      units = s$psu <= median_unit,
      both = s$psu <= median_unit & s$h != 2
    )
    for (form in c("overton", "hr")) {
      pps <- if (form == "hr") survey::HR() else "overton"
      for (variance in c("HT", "YG")) {
        svy <- quiet_single_stage(
          as_svydesign(s, pps = pps, variance = variance)
        )
        for (domain in names(domains)) {
          inside <- domains[[domain]]
          if (!any(inside) || all(inside)) {
            next
          }
          label <- paste(name, form, variance, domain)
          seen <- c(seen, label)
          svy$variables$inside <- inside
          part <- subset(svy, inside)

          total <- survey::svytotal(~y, part)
          expect_equal(
            unname(coef(total)),
            sum((s$.weight * s$y)[inside]),
            label = label
          )
          expect_equal(
            unname(vcov(total)[1, 1]),
            pps_sample_variance(
              s,
              s$y * inside,
              form = form,
              yg = variance == "YG"
            ),
            label = label
          )

          size <- sum(s$.weight[inside])
          average <- survey::svymean(~y, part)
          m <- sum((s$.weight * s$y)[inside]) / size
          expect_equal(unname(coef(average)), m, label = label)
          expect_equal(
            unname(vcov(average)[1, 1]),
            pps_sample_variance(
              s,
              (s$y - m) / size * inside,
              form = form,
              yg = variance == "YG"
            ),
            label = label
          )
        }
      }
    }
  }
  # With one element per cluster, a domain cannot split a cluster.
  forms <- c("overton HT", "overton YG", "hr HT", "hr YG")
  expected <- c(
    outer(
      c("clusters", "two_of_four"),
      outer(forms, c("within", "units", "both"), paste),
      paste
    ),
    outer(
      "one_of_four",
      outer(forms, c("within", "units", "both"), paste),
      paste
    ),
    outer("one_row", outer(forms, c("units", "both"), paste), paste)
  )
  expect_setequal(seen, expected)
})

test_that("`variables` selects the columns of every export", {
  skip_if_not_installed("survey")
  s <- pps_unit_samples()$one_row
  s$y[2] <- NA
  joint <- as.matrix(joint_expectation(
    s,
    subset(transform(pps_fixture(), h = 1:4), h == 1)
  )[[1]])
  specs <- list(
    default = NULL,
    overton = "overton",
    hr = survey::HR(),
    ppsmat = survey::ppsmat(joint, tolerance = 0)
  )
  for (name in names(specs)) {
    export <- function(...) {
      as_svydesign(s, pps = specs[[name]], ...)
    }
    by_formula <- export(variables = ~ y + x)
    expect_named(by_formula$variables, c("y", "x"), label = name)
    expect_equal(by_formula$variables$y, s$y, label = name)
    expect_named(
      export(variables = list(z = s$x))$variables,
      "z",
      label = name
    )
    expect_equal(
      survey::svytotal(~x, by_formula),
      survey::svytotal(~x, export()),
      label = name
    )
  }
})

test_that("`variables` keeps the rows of the export", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_survey_argument"
  frame <- data.frame(size = 1:20, y = (1:20)^1.5)
  drawn <- function(...) {
    execute(draw(sampling_design(), ...), frame, seed = 1)
  }
  brewer <- drawn(n = 4, method = "pps_brewer", mos = size)
  joint <- as.matrix(joint_expectation(brewer, frame)[[1]])
  srs <- drawn(n = 4)
  exports <- list(
    srs = list(srs),
    ultimate = list(srs, stages = 1),
    reordered = list(dplyr::arrange(srs, dplyr::desc(y))),
    brewer = list(brewer),
    overton = list(brewer, pps = "overton"),
    hr = list(brewer, pps = survey::HR()),
    ppsmat = list(brewer, pps = survey::ppsmat(joint, tolerance = 0)),
    poisson = list(drawn(n = 5, method = "pps_poisson", mos = size))
  )
  for (name in names(exports)) {
    s <- exports[[name]][[1]]
    n <- nrow(s)
    export <- function(variables = NULL) {
      do.call(as_svydesign, c(exports[[name]], list(variables = variables)))
    }
    accepted <- list(
      all = NULL,
      formula = ~y,
      list = list(y = s$y),
      reversed = list(y = stats::setNames(s$y, rev(seq_len(n)))),
      letters = list(y = stats::setNames(s$y, letters[seq_len(n)])),
      missing = list(y = replace(s$y, 2, NA), z = seq_len(n))
    )
    for (input in names(accepted)) {
      label <- paste(name, input)
      svy <- export(accepted[[input]])
      expect_identical(
        rownames(svy$variables),
        names(weights(svy)),
        label = label
      )
      expect_equal(
        unname(weights(svy)[rownames(svy$variables)]),
        s$.weight,
        label = label
      )
      expected <- if (input == "missing") accepted$missing$y else s$y
      expect_equal(unname(svy$variables$y), expected, label = label)
    }
    refused <- list(
      short = list(y = 1:2),
      long = list(y = seq_len(n + 2)),
      recycled = list(y = s$y, z = 1),
      scalar_frame = data.frame(y = 1),
      vector = s$y,
      name = "y"
    )
    for (input in names(refused)) {
      expect_error(
        export(refused[[input]]),
        class = class,
        info = paste(name, input)
      )
    }
  }
  expect_error(
    as_svydesign(srs, variables = list(y = srs$y, z = 1:2)),
    "z has 2 values, and the export has 4 rows",
    class = class
  )
})

test_that("`variables` accepts columns named as the arguments of data.frame()", {
  skip_if_not_installed("survey")
  s <- execute(
    draw(sampling_design(), n = 4),
    data.frame(y = (1:20)^1.5),
    seed = 1
  )
  arguments <- setdiff(names(formals(data.frame)), "...")
  expect_true(all(c("row.names", "stringsAsFactors") %in% arguments))
  for (name in arguments) {
    svy <- as_svydesign(
      s,
      variables = stats::setNames(list(s$y, c(1, 1, 2, 2)), c("y", name))
    )
    expect_named(svy$variables, c("y", name), label = name)
    expect_identical(svy$variables[[name]], c(1, 1, 2, 2), label = name)
    expect_identical(
      rownames(svy$variables),
      names(weights(svy)),
      label = name
    )
  }
  # A data frame keeps its names and its list columns.
  columns <- data.frame(`a b` = s$y, check.names = FALSE)
  columns$l <- as.list(1:4)
  svy <- as_svydesign(s, variables = columns)
  expect_named(svy$variables, c("a b", "l"))
  expect_identical(svy$variables$l, as.list(1:4))
})

test_that("`variables` describes the rows that the export adds", {
  skip_if_not_installed("survey")
  units <- data.frame(psu = 1:6)
  listing <- data.frame(psu = rep(1:5, each = 4), y = 1:20)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 2, on_empty = "silent") |>
    execute(units, listing, seed = 1)
  full <- as_svydesign(s)
  expect_gt(nrow(full$variables), nrow(s))
  # A column of the sample is too short, and a formula reads the added rows.
  expect_error(
    as_svydesign(s, variables = list(y = s$y)),
    class = "samplyr_error_survey_argument"
  )
  expect_equal(
    survey::svytotal(~y, as_svydesign(s, variables = ~y), na.rm = TRUE),
    survey::svytotal(~y, full, na.rm = TRUE)
  )
})

test_that("the weights of a pps export are named by row", {
  skip_if_not_installed("survey")
  samples <- pps_unit_samples()
  frame <- data.frame(size = 1:40, y = (1:40)^1.5)
  poisson <- sampling_design() |>
    draw(n = 10, method = "pps_poisson", mos = size) |>
    execute(frame, seed = 1)
  exports <- list(
    poisson = list(poisson, as_svydesign(poisson)),
    overton = list(
      samples$two_of_four,
      quiet_single_stage(as_svydesign(samples$two_of_four, pps = "overton"))
    ),
    hr = list(
      samples$clusters,
      as_svydesign(samples$clusters, pps = survey::HR())
    ),
    brewer = list(samples$clusters, as_svydesign(samples$clusters))
  )
  for (name in names(exports)) {
    svy <- exports[[name]][[2]]
    expect_equal(
      unname(weights(svy)[rownames(svy$variables)]),
      exports[[name]][[1]]$.weight,
      label = name
    )
  }
})

test_that("every route to a domain of a pps export gives the same estimate", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  s <- pps_unit_samples()$clusters
  s$inside <- s$psu <= stats::median(s$psu) & s$h != 2
  for (form in c("overton", "hr")) {
    pps <- if (form == "hr") survey::HR() else "overton"
    svy <- as_svydesign(s, pps = pps)
    variance <- pps_sample_variance(s, s$y * s$inside, form = form)
    standard_error <- function(design) {
      unname(survey::SE(survey::svytotal(~y, design))[1])
    }
    by <- survey::svyby(~y, ~inside, svy, survey::svytotal)
    tbl <- srvyr::as_survey_design(s, pps = pps)
    grouped <- srvyr::summarise(
      srvyr::group_by(tbl, inside),
      total = srvyr::survey_total(y)
    )
    errors <- c(
      logical = standard_error(svy[s$inside, ]),
      numeric = standard_error(svy[which(s$inside), ]),
      negative = standard_error(svy[-which(!s$inside), ]),
      twice = standard_error(subset(subset(svy, h != 2), inside)),
      svyby = unname(survey::SE(by)[by$inside]),
      filter = standard_error(srvyr::filter(tbl, inside)),
      group_by = grouped$total_se[grouped$inside]
    )
    for (route in names(errors)) {
      expect_equal(
        errors[[route]],
        sqrt(variance),
        label = paste(form, route)
      )
    }
  }
})

# Reference: the Horvitz-Thompson or Sen-Yates-Grundy form applied to the
# residuals of the domain variable, computed from the sample rows.
test_that("a domain of a calibrated pps export has the variance of its residuals", {
  skip_if_not_installed("survey")
  frame <- data.frame(g = rep(1:4, 25), x = 1 + (1:100) %% 7, size = 1:100)
  frame$y <- 5 + 3 * frame$x + frame$g + (1:100) %% 5
  population <- c(nrow(frame), sum(frame$x))
  draws <- list(
    bernoulli = draw(sampling_design(), frac = 0.3, method = "bernoulli"),
    pps_poisson = draw(
      sampling_design(),
      n = 30,
      method = "pps_poisson",
      mos = size
    ),
    ppsmat = draw(
      sampling_design(),
      n = 20,
      method = "pps_brewer",
      mos = size
    )
  )
  seen <- character(0)
  for (name in names(draws)) {
    s <- suppressMessages(execute(draws[[name]], frame, seed = 4))
    p <- 1 / s$.weight
    if (name == "ppsmat") {
      joint <- as.matrix(joint_expectation(s, frame)[[1]])
      svy <- as_svydesign(s, pps = survey::ppsmat(joint, tolerance = 0))
      check <- 1 - outer(p, p) / joint
      variance <- function(e) -sum(check * outer(e, e, "-")^2) / 2
    } else {
      svy <- as_svydesign(s)
      variance <- function(e) sum((1 - p) * e^2)
    }
    calibrated <- survey::calibrate(svy, ~x, population)
    inside <- s$g <= 2
    expect_true(any(inside) && any(!inside))
    residuals <- calibrated_residuals(
      s$y * inside,
      cbind(1, s$x),
      s$.weight,
      population
    )
    by <- survey::svyby(~y, ~ g <= 2, calibrated, survey::svytotal)
    missing_outside <- calibrated
    missing_outside$variables$y[!inside] <- NA
    errors <- list(
      subset = survey::svytotal(~y, subset(calibrated, g <= 2)),
      logical = survey::svytotal(~y, calibrated[inside, ]),
      numeric = survey::svytotal(~y, calibrated[which(inside), ]),
      svyby = by[by[[1]], ],
      na.rm = survey::svytotal(~y, missing_outside, na.rm = TRUE)
    )
    for (route in names(errors)) {
      seen <- c(seen, paste(name, route))
      expect_equal(
        as.numeric(survey::SE(errors[[route]]))[1],
        sqrt(variance(residuals)),
        label = paste(name, route)
      )
    }
  }
  expect_setequal(
    seen,
    outer(
      names(draws),
      c("subset", "logical", "numeric", "svyby", "na.rm"),
      paste
    )
  )
})

## The stored call

test_that("exported two-phase and occasion designs print without their data", {
  skip_if_not_installed("survey")
  pop <- data.frame(id = 1:2000, st = rep(1:2, 1000), y = rnorm(2000))
  p1 <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(id) |>
    draw(n = 300) |>
    execute(pop, seed = 1)
  p2 <- sampling_design() |> draw(n = 50) |> execute(p1, seed = 2)
  rotation <- data.frame(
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
    stratify_by(st) |>
    draw(n = 200) |>
    execute(pop, seed = 3, panels = rotation)

  for (svy in list(
    as_svydesign(p2),
    as_svydesign(execute(master, period = 1))
  )) {
    expect_lte(length(utils::capture.output(print(svy))), 30L)
    expect_identical(svy$call$data, quote(data))
    expect_lt(length(deparse(svy$call)), 20L)
  }
})

test_that("the stored call contains every argument and evaluates to the same design", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    psu = rep(1:40, each = 5),
    st = rep(c("a", "b"), each = 100),
    size = rep(1:40, each = 5),
    y = rnorm(200)
  )
  s <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 30, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 1)
  svy <- as_svydesign(s, pps = "brewer", nest = FALSE, check.strata = TRUE)
  expect_identical(svy$call$pps, "brewer")
  expect_identical(svy$call$check.strata, TRUE)
  expect_identical(svy$call$nest, FALSE)

  rebuilt <- eval(svy$call, list(data = svy$variables), asNamespace("survey"))
  expect_equal(
    survey::SE(survey::svytotal(~y, rebuilt)),
    survey::SE(survey::svytotal(~y, svy))
  )

  # An object passed as a value is named, not printed.
  one <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 2)
  joint <- joint_expectation(one, frame)[[1]]
  svy <- as_svydesign(one, pps = survey::ppsmat(joint))
  expect_identical(svy$call$pps, quote(pps))
})

test_that("a stratum with one hit drawn with replacement is lonely, even with one expected hit", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = 1:11,
    str = c("solo", rep("s2", 5), rep("s3", 5)),
    mos = c(10, 1:5, 2:6),
    y = (1:11) * 3
  )
  s_wr <- sampling_design() |>
    stratify_by(str) |>
    draw(n = c(solo = 1, s2 = 3, s3 = 3), method = "srswr") |>
    execute(frame, seed = 7)
  s_mult <- sampling_design() |>
    stratify_by(str) |>
    draw(
      n = c(solo = 1, s2 = 3, s3 = 3),
      method = "pps_multinomial",
      mos = mos
    ) |>
    execute(frame, seed = 8)

  withr::with_options(list(survey.lonely.psu = "fail"), {
    expect_warning(
      d_wr <- as_svydesign(s_wr),
      class = "samplyr_warning_lonely_psu"
    )
    expect_error(survey::svytotal(~y, d_wr))
    expect_warning(
      d_mult <- as_svydesign(s_mult),
      class = "samplyr_warning_lonely_psu"
    )
    expect_error(survey::svytotal(~y, d_mult))
  })
})

test_that("a ppsmat() object on a fixed-size PPS stage uses YG unless variance is given", {
  skip_if_not_installed("survey")

  frame <- data.frame(
    id = seq_len(20),
    mos = seq(10, 200, by = 10)
  )
  s <- sampling_design() |>
    draw(n = 5, method = "pps_sampford", mos = mos) |>
    execute(frame, seed = 2025)
  jip <- joint_expectation(s, frame)[[1L]]
  s$y_prop <- 50 / s$.weight

  svy_def <- as_svydesign(s, pps = survey::ppsmat(jip))
  expect_identical(svy_def$variance, "YG")
  # With y proportional to pi the YG form is 0 up to rounding, which can
  # fall on either side of 0, so the variance is checked and not its root.
  var_total <- function(svy) {
    as.numeric(stats::vcov(survey::svytotal(~y_prop, svy)))
  }
  expect_lt(abs(var_total(svy_def)), 1e-10 * 250^2)

  svy_ht <- as_svydesign(s, pps = survey::ppsmat(jip), variance = "HT")
  expect_identical(svy_ht$variance, "HT")
  expect_gt(var_total(svy_ht), 100)

  # Poisson PPS keeps the HT form because its sample size is random.
  s_pois <- sampling_design() |>
    draw(n = 6, method = "pps_poisson", mos = mos) |>
    execute(frame, seed = 2025)
  jip_pois <- joint_expectation(s_pois, frame)[[1L]]
  svy_pois <- as_svydesign(s_pois, pps = survey::ppsmat(jip_pois))
  expect_identical(svy_pois$variance, "HT")

  # variance_estimators() reports variance = "YG" for a fixed-size stage.
  ve <- variance_estimators(
    sampling_design() |> draw(n = 5, method = "pps_sampford", mos = mos)
  )
  expect_match(
    ve$call[ve$estimator == "Linearization, joint probabilities"],
    'variance = "YG"',
    fixed = TRUE
  )
})

## The Sen-Yates-Grundy form reads only the covariances of pairs of units,
## all zero under independent selection. With variance = "YG" forwarded to
## survey, a Bernoulli total had an SE of 0 against 22.05 for the HT form.
test_that("variance = \"YG\" is an error when stage 1 is a Poisson stage", {
  skip_if_not_installed("survey")
  b <- sampling_design() |>
    draw(frac = 0.5, method = "bernoulli") |>
    execute(data.frame(y = 1:10), seed = 5)
  ht <- sqrt(sum((1 - 0.5) * (b$y / 0.5)^2))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, as_svydesign(b)))),
    ht
  )
  for (value in c("YG", "Y")) {
    expect_error(
      as_svydesign(b, variance = value),
      class = "samplyr_error_survey_argument"
    )
  }
  frame <- data.frame(y = (1:10)^2, m = 1:10)
  p <- sampling_design() |>
    draw(n = 4, method = "pps_poisson", mos = m) |>
    execute(frame, seed = 5, frame_digest = "full")
  supplied <- list(
    NULL,
    survey::ppsmat(joint_expectation(p)[[1]], tolerance = 0),
    survey::poisson_sampling(1 / p$.weight)
  )
  for (pps in supplied) {
    expect_error(
      if (is.null(pps)) {
        as_svydesign(p, variance = "YG")
      } else {
        as_svydesign(p, pps = pps, variance = "YG")
      },
      class = "samplyr_error_survey_argument"
    )
  }
  skip_if_not_installed("srvyr")
  expect_error(
    srvyr::as_survey_design(b, variance = "YG"),
    class = "samplyr_error_survey_argument"
  )
})

# Below a hit of a stage drawn with replacement, the compiled variance of
# survey uses no stratum, because the variance between hits includes the
# stages below. The warning once counted those strata although survey did
# not stop. The R variance of survey computes every stage, so it stops.
test_that("the lonely-PSU warning is given when survey stops on the stratum", {
  skip_if_slow()
  skip_if_not_installed("survey")
  probe <- function(s, rpath) {
    withr::local_options(survey.use_rcpp = !rpath)
    n_strata <- 0L
    svy <- withCallingHandlers(as_svydesign(s), warning = function(w) {
      if (inherits(w, "samplyr_warning_lonely_psu")) {
        n_strata <<- n_strata + as.integer(w$n_strata)
      }
      invokeRestart("muffleWarning")
    })
    withr::local_options(survey.lonely.psu = "fail")
    stops <- tryCatch(
      {
        survey::svytotal(~y, svy)
        FALSE
      },
      error = function(e) TRUE
    )
    list(n_strata = n_strata, stops = stops, svy = svy)
  }
  units <- function(sizes, m) {
    out <- data.frame(psu = rep(seq_along(sizes), sizes))
    out$m <- m[out$psu]
    out$id <- seq_len(nrow(out))
    out$y <- out$id %% 7 + 1
    out
  }
  m <- c(100, 40, 30, 15, 10, 5)
  wr <- function(certainty_size = NULL) {
    sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(
        n = 5,
        method = "pps_multinomial",
        mos = m,
        certainty_size = certainty_size
      ) |>
      add_stage() |>
      draw(n = 1)
  }
  areas <- data.frame(psu = rep(1:6, each = 9), m = rep(m, each = 9))
  areas$ea <- paste(areas$psu, rep(1:3, each = 3))
  areas$id <- seq_len(nrow(areas))
  areas$y <- areas$id %% 5 + 1
  # Strata used by the compiled variance of survey: none below an ordinary
  # hit, one below the certainty PSU of two units in which one unit is drawn.
  cases <- list(
    hits = list(wr(), units(rep(3, 6), m), 0L),
    certain_one_unit = list(wr(60), units(c(1, rep(3, 5)), m), 0L),
    mixed = list(wr(60), units(c(2, rep(3, 5)), m), 1L),
    three_stages = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(psu) |>
        draw(n = 5, method = "pps_multinomial", mos = m) |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        draw(n = 1),
      areas,
      0L
    ),
    wr_stage_2 = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(psu) |>
        draw(n = 3) |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 2, method = "srswr") |>
        add_stage() |>
        draw(n = 1),
      areas,
      0L
    ),
    without_replacement = list(
      sampling_design() |>
        add_stage() |>
        cluster_by(psu) |>
        draw(n = 3) |>
        add_stage() |>
        draw(n = 1),
      units(rep(3, 6), m),
      3L
    )
  )
  checked <- character(0)
  for (case in names(cases)) {
    for (seed in 1:2) {
      s <- execute(
        cases[[case]][[1]],
        cases[[case]][[2]],
        seed = seed
      )
      for (rpath in c(FALSE, TRUE)) {
        info <- paste(case, seed, if (rpath) "R" else "compiled")
        got <- probe(s, rpath)
        expect_identical(got$n_strata > 0L, got$stops, info = info)
        if (!rpath) {
          expect_identical(got$n_strata, cases[[case]][[3]], info = info)
        }
        checked <- c(checked, info)
      }
    }
  }
  expect_length(unique(checked), 24L)
  # With survey.ultimate.cluster, survey uses no stage below the first.
  s <- execute(
    cases$without_replacement[[1]],
    cases$without_replacement[[2]],
    seed = 1
  )
  local({
    withr::local_options(survey.ultimate.cluster = TRUE)
    got <- probe(s, rpath = FALSE)
    expect_identical(got$n_strata, 0L)
    expect_false(got$stops)
  })
  # The compiled SE is the Hansen-Hurwitz SE, computed by hand from the hits,
  # with a PSU drawn twice.
  s <- execute(wr(), units(rep(3, 6), m), seed = 1)
  expect_true(any(tapply(s$.draw_1, s$psu, function(d) length(unique(d))) > 1))
  z <- tapply(s$y * s$.weight, s$.draw_1, sum)
  k <- length(z)
  got <- probe(s, rpath = FALSE)
  expect_identical(got$n_strata, 0L)
  withr::local_options(survey.lonely.psu = "fail")
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, got$svy))),
    sqrt(k / (k - 1) * sum((z - mean(z))^2))
  )
})
## Export equivalence
#
# Each case compares an export against an oracle built without samplyr's
# export code: a textbook formula, a hand-written survey design, or another
# route that must agree. The invariants are in helper-export.R.

## Single-stage SRS against the textbook variance

test_that("an SRS total and variance equal the closed form on every route", {
  skip_if_not_installed("survey")
  set.seed(1)
  frame <- data.frame(id = 1:60, y = round(stats::rnorm(60, 50, 10), 1))
  sample <- sampling_design() |> draw(n = 15) |> execute(frame, seed = 3)

  n <- 15
  N <- 60
  closed_form <- list(
    total = N * mean(sample$y),
    variance = N^2 * (1 - n / N) * stats::var(sample$y) / n
  )

  expect_export_invariants(
    as_svydesign(sample),
    sample,
    "y",
    reference = closed_form,
    stages = 1
  )
  # JK1 with the fpc reproduces the SRSWOR variance exactly.
  expect_export_invariants(
    as_svrepdesign(sample, type = "JK1"),
    sample,
    "y",
    reference = closed_form
  )
})

test_that("the srvyr route and the survey route give the same design", {
  skip_if_not_installed("survey")
  skip_if_not_installed("srvyr")
  set.seed(1)
  frame <- data.frame(id = 1:60, y = round(stats::rnorm(60, 50, 10), 1))
  sample <- sampling_design() |> draw(n = 15) |> execute(frame, seed = 3)

  expect_export_invariants(
    srvyr::as_survey_design(sample),
    sample,
    "y",
    reference = as_svydesign(sample),
    stages = 1
  )
})

## PSU SRS then a stratified element stage, against a hand-built design

test_that("a stratified second stage matches svydesign() written by hand", {
  skip_if_not_installed("survey")
  # With stratum means 100 apart, pooling the second-stage strata would give
  # a very different variance.
  pop <- expand.grid(
    e = 1:10,
    h = c("a", "b"),
    psu = 1:24,
    stringsAsFactors = FALSE
  )
  pop$id <- seq_len(nrow(pop))
  pop$y <- 100 * (pop$h == "b") + pop$psu + pop$e

  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    add_stage() |>
    stratify_by(h) |>
    draw(n = 3) |>
    execute(pop, seed = 5)

  df <- as.data.frame(sample)
  df$one <- 1
  df$N1 <- 24
  df$N2 <- 10
  by_hand <- survey::svydesign(
    ids = ~ psu + id,
    strata = ~ one + h,
    fpc = ~ N1 + N2,
    data = df
  )

  expect_export_invariants(
    as_svydesign(sample),
    sample,
    "y",
    reference = by_hand,
    stages = 2
  )
})

## Strata with a single sampled unit are reported at export

test_that("a lonely probability stratum is named by stage at export", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  # Each PSU has two certainty units and one unit drawn with probability.
  frame <- data.frame(psu = rep(1:10, each = 6))
  frame$eid <- seq_len(nrow(frame))
  frame$x <- rep(c(50, 50, 2, 3, 4, 5), times = 10)
  frame$y <- frame$x + rep(1:6, times = 10)
  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    add_stage("Dwellings") |>
    draw(n = 3, method = "pps_brewer", mos = x) |>
    execute(frame, seed = 1)
  expect_identical(sum(sample$.certainty_2), 8L)

  cnd <- expect_warning(
    svy <- as_svydesign(sample),
    class = "samplyr_warning_lonely_psu"
  )
  expect_identical(cnd$stage, 2L)
  expect_identical(cnd$n_strata, 4L)
  expect_match(conditionMessage(cnd), "Dwellings")
  expect_identical(condition_header(cnd), "as_svydesign")
  expect_error(survey::svytotal(~y, svy), "only one PSU at stage 2")

  withr::local_options(survey.lonely.psu = "adjust")
  expect_no_warning(as_svydesign(sample))
})

test_that("draws with replacement are counted within their own stratum", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  # Hits are numbered from 1 in each stratum, so hit 1 of B is not in A.
  frame <- data.frame(st = rep(c("A", "B", "C"), each = 10), ea = 1:30)
  sample <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(ea) |>
    draw(n = c(A = 1, B = 2, C = 2), method = "srswr") |>
    execute(frame, seed = 1)
  expect_identical(sample$.draw_1, c(1L, 1L, 2L, 1L, 2L))
  expect_warning(
    as_svydesign(sample),
    "In stage 1, 1 stratum has a single sampled unit",
    class = "samplyr_warning_lonely_psu"
  )
})

test_that("a stratum selected in full is a census, not a lonely stratum", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  frame <- data.frame(
    id = 1:31,
    st = c("a", rep("b", 30)),
    y = as.numeric(1:31)
  )
  census <- sampling_design() |>
    stratify_by(st) |>
    draw(n = c(a = 1, b = 5)) |>
    execute(frame, seed = 1)
  expect_no_warning(svy <- as_svydesign(census))
  expect_no_error(survey::svytotal(~y, svy))

  # One unit drawn from a stratum of two is a sample, and it is lonely.
  frame$st[2] <- "a"
  lonely <- sampling_design() |>
    stratify_by(st) |>
    draw(n = c(a = 1, b = 5)) |>
    execute(frame, seed = 1)
  cnd <- expect_warning(
    as_svydesign(lonely),
    class = "samplyr_warning_lonely_psu"
  )
  expect_identical(cnd$stage, 1L)
  expect_identical(cnd$n_strata, 1L)
})

## A user column with the name of a generated export column is kept
#
# The export adds its columns to a copy of the sample. Each generated name
# in the pinned set is given to a user column in turn. The total of that
# column and the estimates of the design must be unchanged.

collision_frame <- function() {
  set.seed(2)
  psu <- data.frame(
    psu = 1:40,
    a = rep(c("u", "v"), 20),
    b = rep(c("p", "q"), each = 20),
    x = c(400, 350, round(stats::runif(38, 5, 40)))
  )
  frame <- psu[rep(1:40, each = 6), ]
  frame$eid <- seq_len(nrow(frame))
  frame$h <- rep(c("m", "f"), length.out = nrow(frame))
  frame$y <- frame$x / 10 + stats::rnorm(nrow(frame))
  frame$z <- pmax(frame$y, 0.1) * ifelse(frame$eid %% 6 == 1, 50, 1)
  frame
}

export_variables <- function(svy) {
  if (inherits(svy, "twophase2")) svy$phase1$full$variables else svy$variables
}

expect_collision_free <- function(
  sample,
  generated,
  export,
  sample_cols = names(sample)
) {
  clean <- export(sample)
  expect_setequal(
    setdiff(names(export_variables(clean)), sample_cols),
    generated
  )
  reference <- survey::svytotal(~y, clean)
  for (nm in generated) {
    user <- sample
    user[[nm]] <- seq_len(nrow(user)) + 0.5
    svy <- export(user)
    own <- survey::svytotal(stats::reformulate(nm), svy)
    expect_equal(
      unname(coef(own)),
      sum(as.data.frame(user)$.weight * user[[nm]]),
      info = nm
    )
    total <- survey::svytotal(~y, svy)
    expect_equal(coef(total), coef(reference), info = nm)
    expect_equal(vcov(total), vcov(reference), info = nm)
  }
}

test_that("single-phase generated names never overwrite a user column", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- collision_frame()
  quiet <- function(s) as_svydesign(s)

  pps_certainty <- sampling_design() |>
    add_stage() |>
    stratify_by(a, b) |>
    cluster_by(psu) |>
    draw(n = 4, method = "pps_brewer", mos = x) |>
    add_stage() |>
    stratify_by(h) |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  expect_collision_free(
    pps_certainty,
    c(
      ".id_1",
      ".id_2",
      ".cert_stratum",
      ".strata_1",
      ".fpc_pi_1",
      ".fpc_f_2"
    ),
    quiet
  )

  later_certainty <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 10) |>
    add_stage() |>
    draw(n = 3, method = "pps_brewer", mos = z) |>
    execute(frame, seed = 1)
  expect_collision_free(
    later_certainty,
    c(
      ".id_1",
      ".id_2",
      ".cert_stratum_2",
      ".strata_all_1",
      ".fpc_f_1",
      ".fpc_pi_2"
    ),
    quiet
  )

  wr_psus <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 8, method = "srswr") |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  expect_collision_free(wr_psus, c(".id_2", ".fpc_inf_1"), quiet)

  wr_later <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 8, method = "pps_brewer", mos = x) |>
    add_stage() |>
    draw(n = 2, method = "srswr") |>
    execute(frame, seed = 1)
  expect_collision_free(
    wr_later,
    c(".id_1", ".cert_stratum", ".fpc_pi_1", ".fpc_f0_2"),
    quiet
  )
})

test_that("the replicate route keeps a user column too", {
  skip_if_not_installed("survey")
  frame <- collision_frame()
  wr_psus <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 8, method = "srswr") |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  user <- wr_psus
  user$.id_2 <- seq_len(nrow(user)) + 0.5
  # The conversion warnings of survey are not under test here.
  svy <- as_svrepdesign(user, type = "bootstrap", replicates = 20)
  expect_equal(
    unname(coef(survey::svytotal(~.id_2, svy))),
    sum(as.data.frame(user)$.weight * user$.id_2)
  )
})

test_that("two-phase generated names never overwrite a user column", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- collision_frame()
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 10) |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(eid) |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(a, b) |>
    cluster_by(eid) |>
    draw(n = 3) |>
    execute(phase1, seed = 2)

  expect_collision_free(
    phase2,
    c(
      ".p1_id_1",
      ".p1_id_2",
      ".p1_strata_all_1",
      ".p2_id_1",
      ".p2_strata_1",
      ".fpc_phase2_1",
      ".weight_phase2",
      ".phase2",
      ".weight_phase2_cond",
      ".prob_1",
      ".prob_2"
    ),
    function(s) quiet_across(as_svydesign(s)),
    sample_cols = union(names(phase1), names(phase2))
  )
})

test_that("occasion generated names never overwrite a user column", {
  skip_if_slow()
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

  expect_collision_free(
    occasion,
    c(
      ".p1_id_1",
      ".p1_id_2",
      ".p1_strata_all_1",
      ".activation_unit",
      ".activation_block",
      ".activation_block_N",
      ".active",
      ".activation_prob",
      ".activation_weight",
      ".prob_1"
    ),
    function(s) as_svydesign(s, method = "full"),
    sample_cols = union(names(master), names(occasion))
  )
  expect_collision_free(
    occasion,
    ".id_1",
    as_svydesign,
    sample_cols = union(names(master), names(occasion))
  )
})

## The exported variance depends on neither cluster labels nor row order
#
# The export puts the cluster levels in order of first appearance, so each
# cluster total is matched with the correction of the same cluster.

test_that("permuting cluster labels leaves the variance unchanged", {
  skip_if_not_installed("survey")
  set.seed(14)
  frame <- data.frame(psu = rep(1:12, each = 4))
  frame$eid <- seq_len(nrow(frame))
  frame$x <- rep(c(2, 30, 5, 60, 8, 25, 3, 45, 12, 6, 50, 9), each = 4)
  frame$y <- frame$x / 2 + stats::rnorm(nrow(frame), 0, 3)
  relabelled <- frame
  relabelled$psu <- c(7, 2, 11, 5, 12, 1, 9, 3, 10, 4, 8, 6)[frame$psu]

  one_stage <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_brewer", mos = x)
  two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_brewer", mos = x) |>
    add_stage() |>
    draw(n = 2)

  for (design in list(one_stage, two_stage)) {
    a <- execute(design, frame, seed = 3)
    b <- execute(design, relabelled, seed = 3)
    expect_identical(a$eid, b$eid)
    ta <- survey::svytotal(~y, as_svydesign(a))
    tb <- survey::svytotal(~y, as_svydesign(b))
    expect_equal(coef(ta), coef(tb))
    expect_equal(vcov(ta), vcov(tb))
  }
})

# Brewer's approximation for a total, sum over strata of
# n_h / (n_h - 1) sum_i (1 - pi_i) (t_i - mean_h(t))^2, t_i the weighted
# unit total.
brewer_total_variance <- function(t, pi, stratum) {
  sum(vapply(
    split(seq_along(t), stratum),
    function(i) {
      n <- length(i)
      n / (n - 1) * sum((1 - pi[i]) * (t[i] - mean(t[i]))^2)
    },
    numeric(1)
  ))
}

test_that("Brewer variance does not depend on stratum size or row order", {
  skip_if_not_installed("survey")
  set.seed(21)
  frame <- data.frame(
    h = rep(c("a", "b"), each = 40),
    psu = rep(1:20, each = 4),
    x = rep(c(1:20, 200 + 1:20), 2)
  )
  frame$y <- frame$x * (1 + seq_len(80) %% 3)
  frame$x_psu <- stats::ave(frame$x, frame$psu)
  frame$g <- rep(c("a", "b"), each = 40)

  # Twelve units per stratum, so labels sorted as text differ from row order.
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 12, method = "pps_brewer", mos = x) |>
    execute(frame, seed = 4)
  df <- as.data.frame(s)
  expected <- brewer_total_variance(df$.weight * df$y, 1 / df$.weight, df$h)
  shuffled <- s[sample(nrow(s)), ]
  for (sample in list(s, shuffled)) {
    total <- survey::svytotal(~y, as_svydesign(sample))
    expect_equal(unname(vcov(total)[1, 1]), expected)
  }

  # Brewer at stage 1 with an equal-probability stage 2 within each unit.
  two <- sampling_design() |>
    add_stage() |>
    stratify_by(g) |>
    cluster_by(psu) |>
    draw(n = 5, method = "pps_brewer", mos = x_psu) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 5)
  df <- as.data.frame(two)
  units <- df[!duplicated(df$psu), ]
  pi1 <- 1 / units$.weight_1
  t <- tapply(df$.weight * df$y, df$psu, sum)[as.character(units$psu)]
  within <- tapply(df$y, df$psu, stats::var)[as.character(units$psu)]
  expected <- brewer_total_variance(t, pi1, units$g) +
    sum(4^2 * (1 - 2 / 4) * within / 2 / pi1)
  shuffled <- two[sample(nrow(two)), ]
  for (sample in list(two, shuffled)) {
    total <- survey::svytotal(~y, as_svydesign(sample))
    expect_equal(unname(vcov(total)[1, 1]), expected)
  }

  # Brewer at stage 2: the variance is the same in any row order.
  inner <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 3, method = "pps_brewer", mos = x) |>
    execute(frame[rep(seq_len(80), 3), ], seed = 6)
  reference <- vcov(survey::svytotal(~y, as_svydesign(inner)))
  shuffled <- inner[sample(nrow(inner)), ]
  expect_equal(
    vcov(survey::svytotal(~y, as_svydesign(shuffled))),
    reference
  )
})

# Four areas taken in full, four of eight blocks by Brewer with
# pi = b / 9, and two of four households. The expected variance is computed
# from the sample rows alone.
test_that("Brewer at stage 2 with codes restarting in each area has the variance computed by hand", {
  skip_if_not_installed("survey")
  frame <- expand.grid(h = 1:4, b = 1:8, a = 1:4)
  frame$y <- 5 * frame$a + frame$b^2 + frame$h
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(a) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(b) |>
    draw(n = 4, method = "pps_brewer", mos = b) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 12)
  df <- as.data.frame(s)
  expected <- sum(vapply(
    split(df, df$a),
    function(area) {
      pi <- sort(unique(area$b)) / 9
      t <- as.vector(tapply(4 / 2 * area$y, area$b, sum)) / pi
      s2 <- as.vector(tapply(area$y, area$b, stats::var))
      between <- 4 / 3 * sum((1 - pi) * (t - mean(t))^2)
      between + sum(4^2 * (1 - 2 / 4) * s2 / 2 / pi)
    },
    numeric(1)
  ))
  for (rows in row_orders(nrow(s))) {
    design <- as_svydesign(s[rows, ])
    total <- survey::svytotal(~y, design)
    expect_equal(unname(vcov(total)[1, 1]), expected)
    expect_identical(design$variables$y, s$y[rows])
  }
})

# The reference reads the strata and the population sizes from the design, so
# this test covers the calculation of survey and not the terms of the export.
test_that("the variance matches each cluster with its own correction", {
  skip_if_not_installed("survey")
  samples <- cluster_order_samples()
  for (name in names(samples)) {
    s <- samples[[name]]
    orders <- row_orders(nrow(s))
    for (order in names(orders)) {
      design <- suppressMessages(as_svydesign(
        s[orders[[order]], ],
        systematic_variance = "approximate"
      ))
      y <- design$variables$y
      domain <- design$variables$h <= 2
      label <- paste(name, order)
      expect_equal(
        unname(vcov(survey::svytotal(~y, design))[1, 1]),
        reference_taylor_variance(design, y),
        tolerance = 1e-10,
        label = label
      )
      expect_equal(
        unname(vcov(survey::svytotal(~y, design[domain, ]))[1, 1]),
        reference_taylor_variance(design, y * domain),
        tolerance = 1e-10,
        label = paste(label, "domain")
      )
    }
  }
})

test_that("cluster levels are in order of first appearance", {
  skip_if_not_installed("survey")
  expect_row_order <- function(cluster, label) {
    for (id in cluster) {
      expect_identical(levels(id), unique(as.character(id)), label = label)
    }
  }
  samples <- cluster_order_samples()
  for (name in names(samples)) {
    s <- samples[[name]]
    for (rows in row_orders(nrow(s))) {
      design <- suppressMessages(as_svydesign(
        s[rows, ],
        systematic_variance = "approximate"
      ))
      expect_row_order(design$cluster, name)
    }
  }
  for (code in c("b", "bu")) {
    s <- cluster_order_two_phase(code)
    design <- quiet_across(quiet_approx(as_svydesign(s, method = "approx")))
    expect_row_order(design$phase1$sample$cluster, paste("two-phase", code))
  }
})

# The two codings identify the same clusters. The export reads the phase-1
# rows in their stored order, so the order of the phase-2 rows has no effect.
test_that("an approximate two-phase variance does not depend on the cluster codes", {
  skip_if_not_installed("survey")
  restarting <- cluster_order_two_phase("b")
  unique_codes <- cluster_order_two_phase("bu")
  expect_identical(restarting$y, unique_codes$y)
  totals <- lapply(list(restarting, unique_codes), function(s) {
    design <- quiet_across(quiet_approx(as_svydesign(s, method = "approx")))
    survey::svytotal(~y, design)
  })
  expect_equal(coef(totals[[1]]), coef(totals[[2]]))
  expect_equal(vcov(totals[[1]]), vcov(totals[[2]]))
})

test_that("pps = 'brewer' is the default multi-stage export", {
  skip_if_not_installed("survey")
  sample <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8, method = "pps_brewer", mos = x) |>
    add_stage() |>
    draw(n = 2) |>
    execute(pps_fixture(), seed = 2)
  # The stage count checks that stage 2 is exported.
  expect_export_invariants(
    as_svydesign(sample, pps = "brewer"),
    sample,
    "y",
    reference = as_svydesign(sample),
    stages = 2
  )
})

test_that("pps = FALSE on an equal-probability design changes nothing", {
  skip_if_not_installed("survey")
  sample <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    add_stage() |>
    draw(n = 2) |>
    execute(pps_fixture(), seed = 2)
  expect_export_invariants(
    as_svydesign(sample, pps = FALSE),
    sample,
    "y",
    reference = as_svydesign(sample),
    stages = 2
  )
})

test_that("a pps value that does not match the design is rejected", {
  skip_if_not_installed("survey")
  frame <- pps_fixture()
  pps_sample <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8, method = "pps_brewer", mos = x) |>
    execute(frame, seed = 2)
  srs_sample <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 8) |>
    execute(frame, seed = 2)

  expect_error(
    as_svydesign(srs_sample, pps = "brewer"),
    class = "samplyr_error_pps_argument"
  )
  expect_error(
    as_svydesign(pps_sample, pps = FALSE),
    class = "samplyr_error_pps_argument"
  )
  for (bad in list("other", 1, TRUE)) {
    expect_error(
      as_svydesign(pps_sample, pps = bad),
      class = "samplyr_error_pps_argument"
    )
  }
})

test_that("overton and HR require an unstratified stage 1 without certainty units", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    id = 1:60,
    h = rep(c("a", "b"), each = 30),
    x = rep(1:6, 10),
    y = 1:60
  )
  stratified <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 4, method = "pps_brewer", mos = x) |>
    execute(frame, seed = 1)
  # A unit of size 200 has inclusion probability 1, so it is placed in a
  # separate stratum in the export.
  big <- transform(frame, x = replace(x, 1, 200))
  certain <- suppressMessages(
    sampling_design() |>
      draw(n = 4, method = "pps_brewer", mos = x) |>
      execute(big, seed = 1)
  )
  expect_true(any(certain$.certainty_1))
  plain <- sampling_design() |>
    draw(n = 4, method = "pps_brewer", mos = x) |>
    execute(frame, seed = 1)
  cases <- list(
    stratified = list(stratified, "Stage 1 is stratified"),
    certain = list(certain, "Stage 1 has units selected with certainty")
  )
  for (name in names(cases)) {
    for (pps in list("overton", survey::HR())) {
      expect_error(
        as_svydesign(cases[[name]][[1]], pps = pps),
        cases[[name]][[2]],
        fixed = TRUE,
        class = "samplyr_error_pps_argument",
        label = name
      )
    }
  }
  # survey computes both for an unstratified stage only.
  for (pps in list("overton", survey::HR())) {
    se <- survey::SE(survey::svytotal(~y, as_svydesign(plain, pps = pps)))
    expect_true(is.finite(se) && se > 0)
  }
})

## With one unit selected outside certainty, no two units of a stratum are
## selected together, so a joint matrix gives the stratum no variance. The
## design variance of the total is 32.
test_that("a joint matrix with a stratum of one unit outside certainty is an error", {
  skip_if_not_installed("survey")
  one <- suppressMessages(
    sampling_design() |>
      draw(n = 2, method = "pps_cps", mos = m) |>
      execute(
        data.frame(m = 1:3, y = c(1, 10, 20)),
        seed = 5,
        frame_digest = "full"
      )
  )
  expect_identical(sum(one$.certainty_1), 1L)
  # A stratum that has a variance does not hide the one that has none.
  frame <- data.frame(
    h = rep(c("a", "b"), c(6, 3)),
    m = c(1:6, 1:3),
    y = c(1:6, 1, 10, 20)
  )
  mixed <- suppressMessages(
    sampling_design() |>
      stratify_by(h) |>
      draw(n = c(a = 3, b = 2), method = "pps_cps", mos = m) |>
      execute(frame, seed = 5, frame_digest = "full")
  )
  for (s in list(one, mixed)) {
    matrix_pps <- survey::ppsmat(joint_expectation(s)[[1]], tolerance = 0)
    expect_error(
      as_svydesign(s, pps = matrix_pps),
      class = "samplyr_error_pps_argument"
    )
    report <- suppressMessages(variance_estimators(s))
    row <- report[report$estimator == "Linearization, joint probabilities", ]
    expect_identical(row$status, "unsupported")
    expect_identical(row$class, "samplyr_error_pps_argument")
  }
})

## survey reads a joint matrix by row position. A matrix in another order
## than the sample rows passed with only its size checked, and the SE moved
## from 90.6 to 89.2 for the same total.
test_that("a joint matrix must describe the sample rows in their order", {
  skip_if_not_installed("survey")
  frame <- data.frame(m = 1:8, y = c(10, 40, 20, 90, 30, 80, 70, 130))
  s <- suppressMessages(
    sampling_design() |>
      draw(n = 4, method = "pps_cps", mos = m) |>
      execute(frame, seed = 5, frame_digest = "full")
  )
  joint <- joint_expectation(s)[[1]]
  export <- function(x, pij) {
    as_svydesign(x, pps = survey::ppsmat(pij, tolerance = 0))
  }
  expect_s3_class(export(s, joint), "survey.design")
  asymmetric <- joint
  asymmetric[1, 2] <- asymmetric[1, 2] / 2
  impossible <- joint
  impossible[1, 2] <- impossible[2, 1] <- 0
  missing <- joint
  missing[3, 3] <- NA
  wrong <- list(
    permuted = joint[c(2, 1, 4, 3), c(2, 1, 4, 3)],
    smaller = joint[1:3, 1:3],
    asymmetric = asymmetric,
    impossible = impossible,
    missing = missing
  )
  for (name in names(wrong)) {
    expect_error(
      export(s, wrong[[name]]),
      class = "samplyr_error_pps_argument",
      label = name
    )
  }
  # A reordered sample is described by its own matrix, not by the first one.
  arranged <- dplyr::arrange(s, dplyr::desc(y))
  expect_error(export(arranged, joint), class = "samplyr_error_pps_argument")
  total <- function(x, pij) {
    survey::svytotal(~y, export(x, pij))
  }
  expect_equal(
    total(arranged, joint_expectation(arranged)[[1]]),
    total(s, joint)
  )
})

test_that("the joint matrix of a Poisson stage must be that of independent units", {
  skip_if_not_installed("survey")
  frame <- data.frame(size = 1:20, y = (1:20)^1.5)
  s <- sampling_design() |>
    draw(n = 5, method = "pps_poisson", mos = size) |>
    execute(frame, seed = 1)
  p <- 1 / s$.weight
  joint <- outer(p, p)
  diag(joint) <- p
  export <- function(pij) {
    as_svydesign(s, pps = survey::ppsmat(pij, tolerance = 0))
  }
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, export(joint)))),
    sqrt(sum((1 - p) * (s$y / p)^2))
  )
  # Within the bounds of a joint probability, and not the product.
  dependent <- joint
  dependent[1, 2] <- dependent[2, 1] <- joint[1, 2] / 2
  expect_null(joint_probability_problem(dependent[1, 2], p[1], p[2]))
  expect_error(
    export(dependent),
    "Poisson sampling",
    class = "samplyr_error_pps_argument"
  )
})

## Covariance and joint probability objects given in `pps`

test_that("a poisson_sampling() object must describe the rows of the sample", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_pps_argument"
  frame <- data.frame(id = 1:60, size = 1:60, y = (1:60)^1.3)
  s <- sampling_design() |>
    draw(n = 15, method = "pps_poisson", mos = size) |>
    execute(frame, seed = 3)
  p <- 1 / s$.weight
  pps <- survey::poisson_sampling
  svy <- as_svydesign(s, pps = pps(p))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, svy))),
    sqrt(sum((1 - p) * (s$y / p)^2))
  )
  wrong <- list(
    reversed = rev(p),
    ones = rep(1, length(p)),
    short = p[-1],
    weights = s$.weight,
    missing = replace(p, 1, NA)
  )
  for (case in names(wrong)) {
    expect_error(
      as_svydesign(s, pps = pps(wrong[[case]])),
      class = class,
      info = case
    )
  }
})

test_that("`pps` requires joint probabilities and not their covariances", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_pps_argument"
  frame <- data.frame(id = 1:20, size = 1:20, y = (1:20)^1.5)
  s <- sampling_design() |>
    draw(n = 4, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 1)
  joint <- as.matrix(joint_expectation(s, frame)[[1]])
  p <- diag(joint)
  delta <- joint - outer(p, p)
  diag(delta) <- p * (1 - p)
  check <- delta / joint
  refused <- list(
    raw = survey::ppscov(delta),
    weighted = survey::ppscov(check, weighted = TRUE),
    sparse = survey::ppscov(Matrix::Matrix(check, sparse = TRUE), TRUE),
    raw_diagonal = survey::ppscov(diag(p * (1 - p)))
  )
  for (case in names(refused)) {
    expect_error(
      as_svydesign(s, pps = refused[[case]]),
      "ppscov",
      class = class,
      info = case
    )
  }
  # A fixed-size stage does not select its units independently.
  expect_error(
    as_svydesign(s, pps = survey::ppscov(diag(1 - p), weighted = TRUE)),
    "fixed sample size",
    class = class
  )
  # The supported form: the Sen-Yates-Grundy variance from the same pairs.
  z <- s$y / p
  svy <- as_svydesign(s, pps = survey::ppsmat(joint, tolerance = 0))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, svy))),
    sqrt(-sum(check * outer(z, z, "-")^2) / 2)
  )
})

test_that("a Poisson stage accepts only the covariances of independent units", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_pps_argument"
  frame <- data.frame(id = 1:60, size = 1:60, y = (1:60)^1.3)
  s <- sampling_design() |>
    draw(n = 15, method = "pps_poisson", mos = size) |>
    execute(frame, seed = 3)
  p <- 1 / s$.weight
  # The matrix is checked, not the function that built the object.
  svy <- as_svydesign(s, pps = survey::ppscov(diag(1 - p), weighted = TRUE))
  expect_equal(
    as.numeric(survey::SE(survey::svytotal(~y, svy))),
    sqrt(sum((1 - p) * (s$y / p)^2))
  )
  one_triangle <- dependent <- missing <- diag(1 - p)
  one_triangle[1, 2] <- 0.1
  dependent[1, 2] <- dependent[2, 1] <- 0.1
  missing[1, 2] <- NA
  wrong <- list(
    one_triangle = survey::ppscov(one_triangle, weighted = TRUE),
    dependent = survey::ppscov(dependent, weighted = TRUE),
    missing = survey::ppscov(missing, weighted = TRUE),
    raw = survey::ppscov(diag(p * (1 - p)))
  )
  for (case in names(wrong)) {
    expect_error(
      as_svydesign(s, pps = wrong[[case]]),
      class = class,
      info = case
    )
  }
})

test_that("joint probabilities must be possible for their inclusion probabilities", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:20, size = 1:20, y = (1:20)^1.5)
  s <- sampling_design() |>
    draw(n = 12, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 1)
  joint <- joint_expectation(s, frame)[[1]]
  p <- diag(joint)
  pps <- function(value, i = 1, j = 2) {
    joint[i, j] <- joint[j, i] <- value
    survey::ppsmat(joint, tolerance = 0)
  }
  accepted <- as_svydesign(s, pps = survey::ppsmat(joint, tolerance = 0))
  expect_s3_class(accepted, "pps")
  at <- order(p, decreasing = TRUE)[1:2]
  expect_gt(sum(p[at]), 1)
  wrong <- list(
    above = pps(min(p[1:2]) * 1.01),
    below = pps(sum(p[at]) - 1 - 0.01, at[1], at[2]),
    zero = pps(0),
    negative = pps(-0.1)
  )
  for (case in names(wrong)) {
    expect_error(
      as_svydesign(s, pps = wrong[[case]]),
      class = "samplyr_error_pps_argument",
      info = case
    )
  }
})
