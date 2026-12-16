## The stages argument

ea_frame <- function() {
  frame <- data.frame(
    h = rep(c("a", "b"), each = 120),
    ea = rep(1:24, each = 10),
    hh = 1:240
  )
  frame$y <- frame$hh %% 7 + 3 * (frame$ea %% 4)
  frame
}

test_that("stages = 1 is the ultimate-cluster design of the sample", {
  skip_if_not_installed("survey")
  sample <- execute(
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = 5) |>
      add_stage() |>
      draw(n = 4),
    ea_frame(),
    seed = 1
  )
  hand <- survey::svydesign(
    ids = ~ea,
    strata = ~h,
    weights = ~.weight,
    data = as.data.frame(sample)
  )
  svy <- as_svydesign(sample, stages = 1)
  expect_null(svy$fpc$popsize)
  expect_identical(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    as.vector(survey::SE(survey::svytotal(~y, hand)))
  )
  # Its replicates resample the same units, without a correction.
  expect_no_warning(rep <- as_svrepdesign(sample, type = "JKn", stages = 1))
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, rep))),
    as.vector(survey::SE(survey::svytotal(~y, hand)))
  )
})

test_that("with stages = 1, the units below a certainty unit are its primary units", {
  skip_if_not_installed("survey")
  frame <- ea_frame()
  # The five EAs of stratum a are all selected.
  frame <- frame[frame$h == "b" | frame$ea <= 5, ]
  sample <- execute(
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = c(a = 5, b = 4)) |>
      add_stage() |>
      draw(n = 3),
    frame,
    seed = 2
  )
  svy <- as_svydesign(sample, stages = 1)
  data <- svy$variables
  whole <- data$h == "a"
  # Each EA of stratum a is a stratum of its households, and the EAs of
  # stratum b are its clusters.
  expect_identical(length(unique(svy$strata[whole, 1])), 5L)
  expect_identical(length(unique(svy$strata[!whole, 1])), 1L)
  expect_identical(length(unique(svy$cluster[whole, 1])), sum(whole))
  expect_identical(length(unique(svy$cluster[!whole, 1])), 4L)
  data$unit <- ifelse(whole, paste("hh", data$hh), paste("ea", data$ea))
  data$stratum <- ifelse(whole, paste("ea", data$ea), "b")
  expected <- survey::svydesign(
    ids = ~unit,
    strata = ~stratum,
    weights = ~.weight,
    data = data
  )
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    as.vector(survey::SE(survey::svytotal(~y, expected)))
  )
  rep <- as_svrepdesign(sample, type = "JKn", stages = 1)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, rep))),
    as.vector(survey::SE(survey::svytotal(~y, expected)))
  )
  err <- expect_error(
    as_svrepdesign(sample, type = "JK1", stages = 1),
    class = "samplyr_error_svrep_conversion_failed"
  )
  expect_match(conditionMessage(err), "selected with certainty", fixed = TRUE)
})

test_that("below a certainty unit, a subsample keeps its variance next to a census", {
  skip_if_not_installed("survey")
  # EAs 1 and 2 are selected with certainty. The three households of EA 1
  # are all selected at stage 2, and four of the twenty of EA 2.
  sizes <- c(3, 20, rep(8, 10))
  frame <- do.call(
    rbind,
    lapply(1:12, function(e) {
      data.frame(
        ea = e,
        hh = seq_len(sizes[e]),
        mos = c(400, 400, rep(20, 10))[e]
      )
    })
  )
  frame$y <- (seq_len(nrow(frame)) * 7) %% 11 + frame$ea
  sample <- suppressWarnings(
    execute(
      sampling_design() |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 5, method = "pps_brewer", mos = mos, certainty_size = 300) |>
        add_stage() |>
        draw(n = 4),
      frame,
      seed = 1
    ),
    classes = "samplyr_warning_size_capped"
  )
  data <- as.data.frame(sample)
  expect_true(all(data$.certainty_1[data$ea %in% 1:2]))
  expect_identical(sum(data$ea == 1), 3L)
  svy <- as_svydesign(sample, stages = 1)
  # By hand: EA 1 adds nothing, EA 2 is a stratum of households and the other
  # EAs are clusters, all treated as drawn with replacement.
  data <- data[data$ea != 1, ]
  data$unit <- ifelse(data$ea == 2, paste("hh", data$hh), paste("ea", data$ea))
  data$stratum <- ifelse(data$ea == 2, "ea 2", "drawn")
  expected <- survey::svydesign(
    ids = ~unit,
    strata = ~stratum,
    weights = ~.weight,
    data = data
  )
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    as.vector(survey::SE(survey::svytotal(~y, expected))),
    tolerance = 1e-12
  )
})

test_that("with stages = 1:2, the units below a stage-2 certainty unit are drawn with replacement", {
  skip_if_not_installed("survey")
  frame <- do.call(
    rbind,
    lapply(1:8, function(e) {
      do.call(
        rbind,
        lapply(1:6, function(h) {
          data.frame(
            ea = e,
            hh = h,
            hsize = if (h == 1) 100 else 5,
            person = 1:6
          )
        })
      )
    })
  )
  frame$y <- (seq_len(nrow(frame)) * 7) %% 13
  sample <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 4) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 3, method = "pps_brewer", mos = hsize, certainty_size = 50) |>
      add_stage() |>
      draw(n = 2),
    frame,
    seed = 2
  )
  data <- as.data.frame(sample)
  expect_identical(data$.certainty_2, data$hh == 1)
  svy <- as_svydesign(sample, stages = 1:2)
  # By hand: 4 of 8 EAs without replacement, then in each EA household 1 as a
  # stratum of its persons and the others as clusters, with replacement.
  data$one <- 1
  data$ea_count <- 8
  data$no_correction <- Inf
  data$unit <- ifelse(
    data$hh == 1,
    paste("p", data$person),
    paste("hh", data$hh)
  )
  data$stratum <- ifelse(data$hh == 1, "certain", "drawn")
  expected <- survey::svydesign(
    ids = ~ ea + unit,
    strata = ~ one + stratum,
    fpc = ~ ea_count + no_correction,
    weights = ~.weight,
    data = data,
    nest = TRUE
  )
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    as.vector(survey::SE(survey::svytotal(~y, expected))),
    tolerance = 1e-12
  )
})

test_that("stages = 1 keeps empty units and puts census units in a stratum", {
  skip_if_not_installed("survey")
  # PSU 1 has no listed unit.
  roster <- data.frame(psu = rep(2:4, each = 5), id = 1:15, y = 1:15)
  sample <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3) |>
      add_stage() |>
      cluster_by(id) |>
      draw(frac = 1, on_empty = "silent"),
    list(data.frame(psu = 1:4), roster),
    seed = 1
  )
  svy <- as_svydesign(sample, stages = 1)
  expect_identical(sort(unique(svy$variables$psu)), c(1L, 3L, 4L))
  expect_identical(length(unique(svy$cluster[, 1])), 3L)

  # A single stage: stratum "all" is selected in full and has no variance.
  frame <- data.frame(h = rep(c("all", "part"), c(5, 40)), id = 1:45)
  frame$y <- frame$id %% 6
  single <- execute(
    sampling_design() |> stratify_by(h) |> draw(n = c(all = 5, part = 10)),
    frame,
    seed = 3
  )
  svy <- as_svydesign(single, stages = 1)
  part <- as.data.frame(single)
  part <- part[part$h == "part", ]
  drawn <- survey::svydesign(ids = ~1, weights = ~.weight, data = part)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy))),
    as.vector(survey::SE(survey::svytotal(~y, drawn)))
  )
  rep <- as_svrepdesign(single, type = "JKn", stages = 1)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, rep))),
    as.vector(survey::SE(survey::svytotal(~y, drawn)))
  )
})

test_that("stages = 1 treats expected hits with replacement as draws", {
  skip_if_not_installed("survey")
  frame <- data.frame(id = 1:10, y = 1:10, x = rep(1:5, each = 2))
  cases <- list(
    srswr = draw(sampling_design(), n = 10, method = "srswr"),
    multinomial = draw(
      sampling_design(),
      n = 15,
      method = "pps_multinomial",
      mos = x
    ),
    chromy = draw(sampling_design(), n = 10, method = "pps_chromy", mos = x),
    systematic_mr = draw(
      sampling_design(),
      n = 10,
      method = "pps_systematic_mr",
      mos = x
    )
  )
  for (case in names(cases)) {
    sample <- execute(cases[[case]], frame, seed = 4)
    hits <- 1 / sample$.weight
    # Expected hits fall below, at and above 1.
    if (case != "srswr") {
      expect_true(any(hits < 1) && any(hits == 1) && any(hits > 1))
    }
    hand <- survey::svydesign(
      ids = ~1,
      weights = ~.weight,
      data = as.data.frame(sample)
    )
    se <- as.vector(survey::SE(survey::svytotal(~y, hand)))
    expect_gt(se, 0)
    # A systematic stage is approximated, with a warning muffled here.
    svy <- as_svydesign(sample, stages = 1, systematic_variance = "approximate")
    expect_equal(
      as.vector(survey::SE(survey::svytotal(~y, svy))),
      se,
      info = case
    )
    rep <- as_svrepdesign(
      sample,
      type = "JK1",
      stages = 1,
      systematic_variance = "approximate"
    )
    expect_equal(
      as.vector(survey::SE(survey::svytotal(~y, rep))),
      as.vector(survey::SE(survey::svytotal(
        ~y,
        survey::as.svrepdesign(hand, type = "JK1")
      ))),
      info = case
    )
  }
})

test_that("stages = 1:2 includes a stage of one unit per parent in the totals", {
  skip_if_not_installed("survey")
  people <- ea_frame()[rep(1:240, each = 3), ]
  people$person <- seq_len(nrow(people))
  people$y <- people$person %% 5
  sample <- execute(
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = 5) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 4) |>
      add_stage() |>
      draw(n = 1),
    people,
    seed = 1
  )
  withr::local_options(survey.lonely.psu = "fail")
  expect_warning(as_svydesign(sample), class = "samplyr_warning_lonely_psu")
  svy <- as_svydesign(sample, stages = 1:2)
  # Stage 1 keeps its correction, 5 of 12 EAs, and stage 2 has none.
  expect_identical(unique(svy$fpc$popsize[, 1]), 12)
  expect_identical(unique(svy$fpc$popsize[, 2]), Inf)
  se <- as.vector(survey::SE(survey::svytotal(~y, svy)))
  expect_true(is.finite(se) && se > 0)
})

test_that("with stages = 1:2, a unit selected in full is treated according to the sampling below it", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  # EA 1 has two households, so both are selected.
  kish <- function(persons, take) {
    frame <- do.call(
      rbind,
      lapply(1:5, function(e) {
        expand.grid(
          person = seq_len(if (e == 1) persons else 3),
          hh = seq_len(if (e == 1) 2 else 4),
          ea = e
        )
      })
    )
    frame$y <- (seq_len(nrow(frame)) * 7) %% 11 + frame$ea
    execute(
      sampling_design() |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 4) |>
        add_stage() |>
        cluster_by(hh) |>
        draw(n = 2) |>
        add_stage() |>
        draw(n = take),
      frame,
      seed = 1
    )
  }
  se <- function(design) as.vector(survey::SE(survey::svytotal(~y, design)))
  by_hand <- function(sample, unit, stratum, census = FALSE) {
    data <- as.data.frame(sample)
    whole <- data$ea == 1
    data$one <- 1
    data$f1 <- 5
    data$f2 <- ifelse(whole & census, 1, Inf)
    data$u2 <- ifelse(whole, unit(data), data$hh)
    data$s2 <- ifelse(whole, stratum(data), "drawn")
    survey::svydesign(
      ids = ~ ea + u2,
      strata = ~ one + s2,
      fpc = ~ f1 + f2,
      weights = ~.weight,
      data = data,
      nest = TRUE
    )
  }

  # One person drawn in each: the households remain draws of EA 1.
  one <- kish(3, 1)
  expect_true(1 %in% one$ea)
  expect_message(
    svy <- as_svydesign(one, stages = 1:2),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expected <- by_hand(one, function(d) d$hh, function(d) "drawn")
  expect_true(is.finite(se(svy)))
  expect_equal(se(svy), se(expected))
  # The recorded weights are kept in the export.
  expect_equal(as.vector(stats::weights(svy)), one$.weight)

  # Two persons drawn in each: each household is a stratum of its persons.
  two <- kish(3, 2)
  expect_no_message(
    svy <- as_svydesign(two, stages = 1:2),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expected <- by_hand(two, function(d) paste(d$hh, d$person), function(d) {
    paste("hh", d$hh)
  })
  expect_equal(se(svy), se(expected))

  # A household of one person is enumerated, a census stratum.
  whole <- kish(1, 1)
  expect_no_message(
    svy <- as_svydesign(whole, stages = 1:2),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expected <- by_hand(
    whole,
    function(d) d$hh,
    function(d) paste("hh", d$hh),
    census = TRUE
  )
  expect_equal(se(svy), se(expected))
})

test_that("with stages = 1, a unit selected in full is treated according to the sampling below it", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  # The EAs of stratum a are all selected, and one household in each.
  listing <- function(size_a) {
    frame <- do.call(
      rbind,
      lapply(1:8, function(e) {
        data.frame(
          ea = e,
          h = if (e <= 2) "a" else "b",
          hh = seq_len(if (e <= 2) size_a else 4)
        )
      })
    )
    frame$y <- (seq_len(nrow(frame)) * 7) %% 11 + frame$ea
    frame
  }
  design <- function(n_a) {
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = c(a = n_a, b = 3)) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 1)
  }
  se <- function(design) as.vector(survey::SE(survey::svytotal(~y, design)))

  sample <- execute(design(2), listing(3), seed = 1)
  data <- as.data.frame(sample)
  expected <- survey::svydesign(
    ids = ~ea,
    strata = ~h,
    weights = ~.weight,
    data = data
  )
  expect_message(
    svy <- as_svydesign(sample, stages = 1),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expect_equal(se(svy), se(expected))
  expect_message(
    rep <- as_svrepdesign(sample, stages = 1, type = "JKn"),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expect_equal(se(rep), se(expected))

  # With one household each, stratum a is enumerated and has no variance.
  sample <- execute(design(2), listing(1), seed = 1)
  data <- as.data.frame(sample)
  expected <- survey::svydesign(
    ids = ~ea,
    strata = ~h,
    weights = ~.weight,
    data = data[data$h == "b", ]
  )
  expect_equal(se(as_svydesign(sample, stages = 1)), se(expected))
  expect_equal(
    se(as_svrepdesign(sample, stages = 1, type = "JKn")),
    se(expected)
  )

  # A unit selected in full and alone in its stratum is still one unit.
  frame <- listing(3)
  sample <- execute(design(1), frame[frame$ea != 2, ], seed = 1)
  expect_warning(
    suppressMessages(
      as_svydesign(sample, stages = 1),
      classes = "samplyr_message_stage_certainty_drawn"
    ),
    class = "samplyr_warning_lonely_psu"
  )
})

test_that("stages = 1 checks the stage below certainty PSUs and crosses its strata", {
  skip_if_slow()
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")

  # A random-size stage 2 within a certainty PSU is rejected, as in the full
  # export.
  bern_frame <- rbind(
    data.frame(psu = 1L, ssu = 1:40, mos = 1000, y = 10),
    data.frame(psu = 2L, ssu = 1:15, mos = 50, y = 2),
    data.frame(psu = 3L, ssu = 1:15, mos = 50, y = 3),
    data.frame(psu = 4L, ssu = 1:15, mos = 50, y = 4),
    data.frame(psu = 5L, ssu = 1:15, mos = 50, y = 5)
  )
  bern_sample <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 500) |>
      add_stage() |>
      draw(frac = 0.5, method = "bernoulli"),
    bern_frame,
    seed = 1
  )
  expect_error(
    as_svydesign(bern_sample, stages = 1),
    class = "samplyr_error_multistage_poisson_later"
  )
  expect_error(
    as_svrepdesign(bern_sample, stages = 1, type = "JKn"),
    class = "samplyr_error_poisson_replicates"
  )

  # A spatial stage 2 below a certainty PSU is rejected by linearization and
  # JKn, and accepted by subbootstrap.
  bern_frame$lon <- seq_len(nrow(bern_frame))
  lpm_sample <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 500) |>
      add_stage() |>
      draw(n = 4, method = "lpm2", spread = lon),
    bern_frame,
    seed = 2
  )
  expect_error(
    as_svydesign(lpm_sample, stages = 1),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_error(
    as_svrepdesign(lpm_sample, stages = 1, type = "JKn"),
    class = "samplyr_error_variance_method_unsupported"
  )
  expect_s3_class(
    as_svrepdesign(
      lpm_sample,
      stages = 1,
      type = "subbootstrap",
      replicates = 20
    ),
    "svyrep.design"
  )

  # A systematic stage 2 below a certainty PSU is approximated, with a warning.
  sys_sample <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 500) |>
      add_stage() |>
      draw(n = 4, method = "systematic"),
    bern_frame,
    seed = 3
  )
  expect_warning(
    as_svydesign(sys_sample, stages = 1),
    class = "samplyr_warning_systematic_variance"
  )
  expect_error(
    as_svydesign(sys_sample, stages = 1, systematic_variance = "error"),
    class = "samplyr_error_systematic_variance"
  )

  # A stratified stage 2 within a certainty PSU crosses the PSU with its strata.
  strat_frame <- rbind(
    data.frame(
      psu = 1L,
      s2 = rep(c("U", "R"), each = 100),
      ssu = 1:200,
      mos = 5000,
      y = rep(c(100, 1), each = 100) + (1:200) %% 5
    ),
    do.call(
      rbind,
      lapply(2:21, function(p) {
        data.frame(
          psu = p,
          s2 = "U",
          ssu = 1:20,
          mos = 40,
          y = 10 + p %% 4 + (1:20) %% 3
        )
      })
    )
  )
  strat_sample <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 1000) |>
      add_stage() |>
      stratify_by(s2) |>
      draw(n = 5),
    strat_frame,
    seed = 42
  )
  svy_st1 <- as_svydesign(strat_sample, stages = 1)
  rep_st1 <- as_svrepdesign(strat_sample, stages = 1, type = "JKn")
  df_hand <- as.data.frame(strat_sample)
  df_hand$unit <- ifelse(
    df_hand$psu == 1L,
    paste("ssu", df_hand$ssu),
    paste("psu", df_hand$psu)
  )
  df_hand$st <- ifelse(df_hand$psu == 1L, paste("cert", df_hand$s2), "prob")
  hand <- survey::svydesign(
    ids = ~unit,
    strata = ~st,
    weights = ~.weight,
    data = df_hand
  )
  se_st1 <- as.vector(survey::SE(survey::svytotal(~y, svy_st1)))
  se_rep1 <- as.vector(survey::SE(survey::svytotal(~y, rep_st1)))
  se_hand <- as.vector(survey::SE(survey::svytotal(~y, hand)))
  se_full <- as.vector(survey::SE(survey::svytotal(
    ~y,
    as_svydesign(strat_sample)
  )))
  expect_equal(se_st1, 414.7288270666, tolerance = 1e-8)
  expect_equal(se_st1, se_hand, tolerance = 1e-10)
  expect_equal(se_rep1, se_hand, tolerance = 1e-10)
  expect_lt(abs(se_st1 - se_full) / se_full, 0.06)

  # A stage-2 stratum of one unit within a certainty PSU gives the lonely
  # warning.
  lonely_s2 <- execute(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 1000) |>
      add_stage() |>
      stratify_by(s2) |>
      draw(n = c(U = 5, R = 1)),
    strat_frame,
    seed = 42
  )
  expect_warning(
    as_svydesign(lonely_s2, stages = 1),
    class = "samplyr_warning_lonely_psu"
  )

  # Kish selection with stages = 1:2, with a certainty household of one adult
  # and a certainty household of several adults in the same EA.
  kish_mix_frame <- do.call(
    rbind,
    lapply(1:5, function(e) {
      if (e == 1L) {
        rbind(
          data.frame(ea = 1L, hh = 1L, person = 1L),
          data.frame(ea = 1L, hh = 2L, person = 1:3)
        )
      } else {
        expand.grid(person = 1:3, hh = 1:4, ea = e)[c("ea", "hh", "person")]
      }
    })
  )
  kish_mix_frame$y <- (seq_len(nrow(kish_mix_frame)) * 7) %%
    11 +
    kish_mix_frame$ea
  kish_mix <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 4) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 1),
    kish_mix_frame,
    seed = 1
  )
  msg <- expect_message(
    svy_kish <- as_svydesign(kish_mix, stages = 1:2),
    class = "samplyr_message_stage_certainty_drawn"
  )
  expect_identical(msg$n_units, 1L)
  se_kish <- as.vector(survey::SE(survey::svytotal(~y, svy_kish)))
  expect_true(is.finite(se_kish) && se_kish > 0)
})

test_that("stages cannot be used where the sample is not exported by stage", {
  skip_if_slow()
  skip_if_not_installed("survey")
  sample <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 5) |>
      add_stage() |>
      draw(n = 4),
    ea_frame(),
    seed = 1
  )
  for (bad in list(2, c(1, 3), 1:3, "1", 0.5)) {
    expect_error(
      as_svydesign(sample, stages = bad),
      class = "samplyr_error_survey_argument"
    )
  }
  expect_error(
    as_svydesign(sample, stages = 1, pps = "brewer"),
    class = "samplyr_error_survey_argument"
  )
  for (type in c("mrbbootstrap", "rwyb")) {
    expect_error(
      as_svrepdesign(sample, type = type, stages = 1),
      class = "samplyr_error_survey_argument"
    )
  }
  expect_error(
    as_svrepdesign(sample, stages = 1:2),
    class = "samplyr_error_survey_argument"
  )

  phase1 <- execute(
    sampling_design() |> cluster_by(ea) |> draw(n = 12),
    ea_frame(),
    seed = 1
  )
  phase2 <- execute(
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 6) |>
      add_stage() |>
      draw(n = 2),
    phase1,
    ea_frame(),
    seed = 2
  )
  expect_true(samplyr:::survey_phase_info(phase2)$is_twophase)
  expect_error(
    as_svydesign(phase2, stages = 1),
    class = "samplyr_error_survey_argument"
  )

  # An occasion is exported by ultimate clusters already.
  master <- execute(
    sampling_design() |>
      add_stage() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = 6) |>
      add_stage() |>
      draw(n = 2),
    ea_frame(),
    seed = 1,
    panels = data.frame(
      panel = rep(1:2, 2),
      period = rep(1:2, each = 2),
      active = c(TRUE, FALSE, FALSE, TRUE)
    )
  )
  occasion <- execute(master, period = 1)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, as_svydesign(occasion)))),
    as.vector(survey::SE(survey::svytotal(
      ~y,
      as_svydesign(occasion, stages = 1)
    )))
  )
  expect_error(
    as_svydesign(occasion, stages = 1:2),
    class = "samplyr_error_survey_argument"
  )
  expect_error(
    as_svrepdesign(occasion, stages = 1:2),
    class = "samplyr_error_survey_argument"
  )
})
