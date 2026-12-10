## A selected unit with nothing below it
#
# A PSU with nothing eligible under it has no row, so survey would run the
# between-PSU variance over the others. The export adds a zero row instead,
# at weight 0, so the unit enters the variance as a zero total.

empty_psu_areas <- function() data.frame(psu = 1:4)
empty_psu_roster <- function() data.frame(psu = 2:4, id = 2:4, y = 10)

# The rows an export added for the units found empty.
zero_rows <- function(svy) {
  data <- svy$variables
  data[is.na(data$.sample_id), , drop = FALSE]
}

test_that("an empty primary unit is a zero row where survey would drop it", {
  skip_if_not_installed("survey")
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  selected <- execute(design, empty_psu_areas(), stages = 1, seed = 1)
  expect_identical(selected$psu, c(1L, 3L, 4L))
  sample <- execute(selected, empty_psu_roster(), seed = 2)

  # PSU totals 0, 10, 10: the SRS variance is 44.44, survey's was 0.
  expect_no_warning(svy <- as_svydesign(sample))
  zero <- zero_rows(svy)
  expect_identical(zero$psu, 1L)
  expect_identical(zero$.weight, 0)
  expect_true(is.na(zero$y))
  total <- survey::svytotal(~y, svy, na.rm = TRUE)
  expect_equal(unname(coef(total)), 40 / 3 * 2)
  expect_equal(as.vector(survey::SE(total))^2, 400 / 9)
  expect_true(is.na(coef(survey::svytotal(~y, svy))))

  # Every replicate type keeps the unit, as an ordinary row of total zero.
  reference <- execute(
    selected,
    rbind(empty_psu_roster(), data.frame(psu = 1, id = 1, y = 0)),
    seed = 2
  )
  for (type in c("bootstrap", "JK1", "subbootstrap", "mrbbootstrap")) {
    se <- function(x) {
      set.seed(3)
      rep <- suppressWarnings(
        as_svrepdesign(x, type = type, replicates = 20),
        classes = c("samplyr_warning_replicate_wr_first_stage", "simpleWarning")
      )
      unname(survey::SE(survey::svytotal(~y, rep, na.rm = TRUE)))
    }
    expect_equal(se(sample), se(reference), info = type)
  }
  skip_if_not_installed("svrep")
  rwyb <- as_svrepdesign(sample, type = "rwyb", replicates = 20)
  expect_identical(nrow(rwyb$variables), nrow(sample) + 1L)
})

test_that("a primary unit emptied further down keeps zero rows", {
  skip_if_not_installed("survey")
  psus <- data.frame(psu = 1:4)
  dwellings <- data.frame(psu = rep(1:4, each = 2), dw = 1:8)
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(dw) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  # Each dwelling holds one person, at y = 10.
  roster <- function(dw) {
    people <- data.frame(dw = dw, pid = dw, y = 10)
    people$psu <- dwellings$psu[people$dw]
    people
  }
  variance <- function(totals) 4^2 * (1 - 3 / 4) * stats::var(totals) / 3

  # PSU 1 loses both dwellings, so each is a zero row in it.
  gone <- execute(design, list(psus, dwellings, roster(3:8)), seed = 1)
  expect_false(1L %in% gone$psu)
  svy <- as_svydesign(gone)
  expect_identical(sort(zero_rows(svy)$dw), 1:2)
  expect_identical(zero_rows(svy)$psu, c(1L, 1L))
  totals <- c(0, 20, 20)
  expect_equal(
    as.vector(survey::SE(survey::svytotal(~y, svy, na.rm = TRUE)))^2,
    variance(totals)
  )

  # PSU 1 keeps one dwelling. The other keeps no row, as a household with
  # no eligible member does. Under "silent" the export does not warn of its
  # within-unit term.
  thinned <- execute(design, list(psus, dwellings, roster(2:8)), seed = 1)
  expect_no_warning(
    svy <- as_svydesign(thinned),
    class = "samplyr_warning_export_empty_parent"
  )
  expect_identical(nrow(zero_rows(svy)), 0L)
  # RWYB resamples every stage, so the dwelling is a zero row there.
  skip_if_not_installed("svrep")
  rwyb <- as_svrepdesign(thinned, type = "rwyb", replicates = 20)
  expect_identical(zero_rows(rwyb)$dw, 1L)
})

test_that("a zero row is no draw at a stage drawn with replacement", {
  skip_if_not_installed("survey")
  # PSU 6 has no households. srswr writes no .certainty_2, so its zero row
  # read as a random hit: a lonely unit at stage 2, and RWYB refused it.
  psus <- data.frame(psu = 1:6, mos = 10)
  hh <- data.frame(
    psu = rep(1:5, each = 4),
    hh = 1:20,
    m2 = 1,
    y = as.numeric((1:20 * 7) %% 11)
  )
  first <- sampling_design() |> add_stage() |> cluster_by(psu) |> draw(n = 4)
  wr <- list(
    srswr = first |>
      add_stage() |>
      draw(n = 2, method = "srswr", on_empty = "silent"),
    pps_multinomial = first |>
      add_stage() |>
      draw(n = 2, method = "pps_multinomial", mos = m2, on_empty = "silent")
  )
  for (method in names(wr)) {
    s <- execute(wr[[method]], psus, hh, seed = 1)
    expect_identical(
      attr(s, "metadata")$empty_parents[[1]]$rows$psu,
      6L,
      info = method
    )
    expect_no_warning(svy <- as_svydesign(s))
    zero <- zero_rows(svy)
    expect_identical(zero$psu, 6L, info = method)
    expect_identical(zero$.certainty_2, TRUE, info = method)
    # Four of six PSUs, two hits with replacement of four households: the
    # ultimate-cluster term over the PSU totals, PSU 6's being zero, plus
    # each PSU's own Hansen-Hurwitz term.
    hits <- split(s$y, s$psu)
    totals <- c(vapply(hits, function(y) 4 * mean(y), 1), 0)
    within <- vapply(hits, function(y) 4^2 * stats::var(y) / 2, 1)
    variance <- 6^2 * (1 - 4 / 6) * stats::var(totals) / 4 + 6 / 4 * sum(within)
    est <- survey::svytotal(~y, svy, na.rm = TRUE)
    expect_equal(unname(coef(est)), sum(s$y * s$.weight), info = method)
    expect_equal(as.vector(survey::SE(est))^2, variance, info = method)
    count <- survey::svytotal(~ I(!is.na(y)), svy)
    expect_equal(unname(coef(count))[2], sum(s$.weight), info = method)
    skip_if_not_installed("svrep")
    rwyb <- as_svrepdesign(s, type = "rwyb", replicates = 20)
    expect_identical(nrow(zero_rows(rwyb)), 1L, info = method)
    v <- variance_estimators(s)
    expect_identical(
      v$status[v$estimator == "Rao-Wu-Yue-Beaumont bootstrap"],
      "supported",
      info = method
    )
  }
})

test_that("an empty primary unit is a zero row within its stratum", {
  skip_if_not_installed("survey")
  areas <- data.frame(psu = 1:8, st = rep(1:2, each = 4))
  roster <- data.frame(psu = 2:8, y = c(10, 10, 10, 1, 2, 3, 4))
  roster$id <- seq_len(nrow(roster))
  roster$st <- areas$st[roster$psu]
  design <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(frac = 1, on_empty = "warn")
  sample <- suppressWarnings(
    execute(design, list(areas, roster), seed = 1),
    classes = "samplyr_warning_empty_parent"
  )
  expect_false(1L %in% sample$psu)
  cnd <- expect_warning(
    svy <- as_svydesign(sample),
    class = "samplyr_warning_export_empty_parent"
  )
  expect_identical(cnd$n_empty, 1L)
  expect_match(conditionMessage(cnd), "na.rm = TRUE", fixed = TRUE)
  expect_identical(zero_rows(svy)$st, 1L)
  # Three PSUs in each of two strata, but survey::degf() leaves out rows
  # of weight 0.
  expect_identical(survey::degf(svy), 3L)
})

test_that("a record that keeps no row is refused, not dropped", {
  skip_if_not_installed("survey")
  # An earlier build recorded only the keys of an empty unit, which do not
  # make a zero row. Every export and the report refuse such a record.
  sample <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent") |>
    execute(list(empty_psu_areas(), empty_psu_roster()), seed = 1)
  expect_false(1L %in% sample$psu)
  attr(sample, "metadata")$empty_parents[[1]]$rows <- NULL
  cnd <- expect_error(
    as_svydesign(sample),
    class = "samplyr_error_export_empty_psu"
  )
  expect_match(conditionMessage(cnd), "earlier version", fixed = TRUE)
  for (type in c("bootstrap", "JK1", "rwyb")) {
    expect_error(
      as_svrepdesign(sample, type = type, replicates = 5),
      class = "samplyr_error_export_empty_psu",
      info = type
    )
  }
  expect_error(
    variance_estimators(sample),
    class = "samplyr_error_export_empty_psu"
  )
  # A primary unit that keeps rows does not make the record readable.
  roster <- data.frame(
    psu = rep(1:4, each = 4),
    block = rep(1:8, each = 2),
    id = 1:16
  )
  nested <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(block) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent") |>
    execute(
      list(empty_psu_areas(), roster, roster[roster$block != 1L, ]),
      seed = 2
    )
  expect_true(1L %in% nested$psu)
  records <- attr(nested, "metadata")$empty_parents
  expect_length(records, 1L)
  attr(nested, "metadata")$empty_parents[[1]]$rows <- NULL
  expect_error(
    as_svydesign(nested),
    class = "samplyr_error_export_empty_psu"
  )
})

test_that("an export warns once of an empty unit", {
  skip_if_not_installed("survey")
  areas <- data.frame(psu = 1:4)
  roster <- data.frame(psu = rep(2:4, each = 5L), id = 1:15, y = 1:15)
  schedule <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  count <- function(expr) {
    n <- 0L
    withCallingHandlers(
      tryCatch(expr, samplyr_error = function(e) NULL),
      warning = function(w) {
        n <<- n + inherits(w, "samplyr_warning_export_empty_parent")
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    )
    n
  }
  for (on_empty in c("warn", "silent")) {
    design <- sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3) |>
      add_stage() |>
      cluster_by(id) |>
      draw(frac = 1, on_empty = on_empty)
    master <- suppressWarnings(execute(
      design,
      list(areas, roster),
      seed = 1,
      panels = schedule
    ))
    empty <- attr(master, "metadata")$empty_parents[[1]]$rows
    occasion <- execute(master, period = empty$.panel)
    expected <- if (on_empty == "warn") 1L else 0L
    outcomes <- list(
      taylor = count(as_svydesign(occasion)),
      JK1 = count(as_svrepdesign(occasion, type = "JK1")),
      bootstrap = count(withr::with_seed(
        1,
        as_svrepdesign(occasion, type = "bootstrap", replicates = 10)
      ))
    )
    for (name in names(outcomes)) {
      expect_identical(outcomes[[name]], expected, info = paste(on_empty, name))
    }
  }
  # RWYB reads phase 1 twice for a two-phase sample, and warns once.
  phase1 <- suppressWarnings(
    sampling_design() |>
      cluster_by(psu) |>
      draw(n = 3) |>
      add_stage() |>
      cluster_by(id) |>
      draw(frac = 1, on_empty = "warn") |>
      execute(list(areas, roster), seed = 1)
  )
  phase2 <- execute(sampling_design() |> draw(n = 6), phase1, seed = 3)
  expect_identical(
    count(withr::with_seed(
      1,
      as_svrepdesign(phase2, type = "rwyb", replicates = 10)
    )),
    1L
  )
})

test_that("an empty primary unit in phase 1 is a zero row of phase 1", {
  skip_if_not_installed("survey")
  roster <- data.frame(psu = rep(2:4, each = 5), id = 1:15, y = 1:15)
  phase1 <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(id) |>
    draw(frac = 1, on_empty = "silent") |>
    execute(list(empty_psu_areas(), roster), seed = 1)
  expect_false(1L %in% phase1$psu)
  phase2 <- sampling_design() |>
    cluster_by(id) |>
    draw(n = 5) |>
    execute(phase1, seed = 2)
  # survey::twophase() reads phase 1's probabilities from its counts, so
  # without the zero row the total took PSU 1 out of the take of 3.
  for (method in list(NULL, "approx", "simple")) {
    svy <- quiet_approx(quiet_across(as_svydesign(phase2, method = method)))
    expect_equal(
      unname(coef(survey::svytotal(~y, svy, na.rm = TRUE))),
      sum(phase2$.weight * phase2$y),
      info = paste(method)
    )
  }
  data <- svy$phase1$full$variables
  expect_identical(data$psu[is.na(data$.sample_id)], 1L)
})

test_that("RWYB keeps an empty parent without a frame digest", {
  skip_if_not_installed("svrep")
  # The zero rows come from the recorded empty parents, not the digest.
  psus <- data.frame(psu = 1:4)
  dwellings <- data.frame(psu = rep(1:4, each = 2), dw = 1:8)
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(dw) |>
    draw(frac = 1) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  for (from in list(3:8, 2:8)) {
    people <- data.frame(dw = from, pid = from, y = 10)
    people$psu <- dwellings$psu[people$dw]
    se <- function(frame_digest) {
      sample <- execute(
        design,
        list(psus, dwellings, people),
        seed = 1,
        frame_digest = frame_digest
      )
      set.seed(4)
      rep <- as_svrepdesign(sample, type = "rwyb", replicates = 20)
      unname(survey::SE(survey::svytotal(~y, rep, na.rm = TRUE)))
    }
    expect_equal(se("none"), se("full"), info = paste("from", from[1]))
  }
})

test_that("an empty primary unit in phase 2 or in an occasion's master is a zero row", {
  skip_if_not_installed("survey")
  roster <- data.frame(psu = rep(2:4, each = 5), id = 1:15, y = 1:15)
  by_psu <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(id) |>
    draw(frac = 1, on_empty = "silent")

  whole <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 4) |>
    execute(empty_psu_areas(), seed = 1)
  phase2 <- execute(by_psu, list(whole, roster), seed = 2)
  expect_identical(sort(unique(phase2$psu)), 2:3)
  # Phase 1 takes every PSU, and phase 2 three of four: PSU totals 0, 15
  # and 40.
  total <- survey::svytotal(
    ~y,
    quiet_across(as_svydesign(phase2)),
    na.rm = TRUE
  )
  expect_equal(unname(coef(total)), 4 / 3 * 55)
  expect_equal(
    as.vector(survey::SE(total))^2,
    4^2 * (1 - 3 / 4) * stats::var(c(0, 15, 40)) / 3
  )

  # Panel p is active at period p.
  schedule <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  master <- execute(
    by_psu,
    list(empty_psu_areas(), roster),
    seed = 1,
    panels = schedule
  )
  expect_false(1L %in% master$psu)
  gone <- attr(master, "metadata")$empty_parents[[1]]$rows
  expect_identical(gone$psu, 1L)
  # The empty PSU holds a panel, and the occasions of that panel activate it.
  occasion <- execute(master, period = gone$.panel)
  expect_identical(zero_rows(as_svydesign(occasion))$psu, 1L)
  window <- execute(master, period = 1:2)
  expect_identical(zero_rows(as_svydesign(window))$psu, 1L)

  # Panel 1 holds PSU 4, total 65, and the empty PSU. Panel 2 holds PSU 3,
  # total 80, read at twice the weight, alone in its cell, so it joins
  # theirs. The empty PSU takes the multiplier of PSU 4, which shares its
  # block and occasions. Every row has the same auxiliary, so the residuals
  # are the ratio's u - m * sum(u) / sum(m).
  u <- c(65, 80, 0)
  m <- c(3, 6, 3) / 4
  e <- u - m * sum(u) / sum(m)
  withr::local_options(survey.replicates.mse = FALSE)
  for (policy in c("adjust", "average")) {
    withr::local_options(survey.lonely.psu = policy)
    total <- survey::svytotal(~y, as_svydesign(window), na.rm = TRUE)
    expect_equal(unname(coef(total)), 145, info = policy)
    expect_equal(
      as.vector(survey::SE(total))^2,
      3 / 2 * sum(e^2),
      info = policy
    )
  }
  # Each replicate drops one PSU and refits the ratio on the other two.
  rep <- as_svrepdesign(window, type = "JKn")
  total <- survey::svytotal(~y, rep, na.rm = TRUE)
  expect_equal(unname(coef(total)), 145)
  dropped <- vapply(1:3, function(j) sum(m) * sum(u[-j]) / sum(m[-j]), 0)
  expect_equal(
    as.vector(survey::SE(total))^2,
    2 / 3 * sum((dropped - mean(dropped))^2)
  )
  expect_identical(
    sum(weights(rep, type = "analysis")[is.na(rep$variables$y), ]),
    0
  )
  zero_filled <- function(svy) update(svy, y = ifelse(is.na(y), 0, y))
  for (method in list(NULL, "full")) {
    svy <- as_svydesign(occasion, method = method)
    expect_equal(
      as.vector(survey::SE(suppressWarnings(
        survey::svytotal(~y, svy, na.rm = TRUE),
        classes = "simpleWarning"
      ))),
      as.vector(survey::SE(survey::svytotal(~y, zero_filled(svy)))),
      info = paste(method)
    )
  }
})

test_that("an empty primary unit of a cohort is a zero row where an occasion reads it", {
  skip_if_slow()
  skip_if_not_installed("survey")
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 2, on_empty = "silent")
  rotating <- expand.grid(panel = 1:2, period = 1:4)
  rotating$active <- rotating$panel == (rotating$period - 1) %% 2 + 1
  rotating$visit <- ifelse(rotating$active, 1L, NA_integer_)
  master <- execute(
    design,
    data.frame(psu = 1:6),
    stages = 1,
    panels = rotating,
    seed = 1
  )
  # A unit of panel 1 has no household at its first cohort.
  empty <- master$psu[master$.panel == 1L][1]
  everyone <- expand.grid(hh = 1:8, psu = 1:6)
  everyone$y <- everyone$hh + 10 * everyone$psu
  without <- everyone[everyone$psu != empty, ]
  master <- execute(master, without, period = 1, seed = 2)
  master <- execute(master, without, period = 2, seed = 3)

  # The unit is a zero row where its first cohort is read.
  kept <- function(x) empty %in% zero_rows(as_svydesign(x))$psu
  expect_true(kept(execute(master, period = 1)))
  expect_true(kept(execute(master, period = 1:2)))
  expect_false(kept(execute(master, period = 2)))

  # Every unit has multiplier 1, so the ratio leaves each period's residuals
  # as they are, and the empty unit enters period 1 with a zero total.
  window <- execute(master, period = 1:2)
  rows <- as.data.frame(window)
  u <- tapply(rows$.weight * rows$y, rows$psu, sum)
  period <- tapply(rows$.period, rows$psu, unique)
  by_period <- split(as.vector(u), period[names(u)])
  by_period[["1"]] <- c(by_period[["1"]], 0)
  variance <- sum(vapply(
    by_period,
    function(v) {
      length(v) / (length(v) - 1) * sum((v - mean(v))^2)
    },
    0
  ))
  withr::local_options(survey.replicates.mse = FALSE)
  for (policy in c("adjust", "average")) {
    withr::local_options(survey.lonely.psu = policy)
    total <- survey::svytotal(~y, as_svydesign(window), na.rm = TRUE)
    expect_equal(unname(coef(total)), sum(u), info = policy)
    expect_equal(as.vector(survey::SE(total))^2, variance, info = policy)
  }
  # With one multiplier, the jackknife of a total is the linearized variance.
  total <- survey::svytotal(
    ~y,
    as_svrepdesign(window, type = "JKn"),
    na.rm = TRUE
  )
  expect_equal(unname(coef(total)), sum(u))
  expect_equal(as.vector(survey::SE(total))^2, variance)

  # Listed again at its next cohort, the unit is no longer lost.
  master <- execute(master, everyone, period = 3, seed = 4)
  expect_s3_class(as_svydesign(execute(master, period = 3)), "survey.design")
  expect_s3_class(as_svydesign(execute(master, period = 1:3)), "survey.design")

  # An occasion that activates every unit exports as the master's own design,
  # with the unit as a zero row.
  both <- data.frame(
    period = rep(1:2, each = 2),
    panel = rep(1:2, 2),
    active = TRUE,
    visit = 1L
  )
  master <- execute(
    design,
    data.frame(psu = 1:6),
    stages = 1,
    panels = both,
    seed = 1
  )
  master <- execute(
    master,
    everyone[everyone$psu != 1L, ],
    period = 1,
    seed = 2
  )
  occasion <- execute(master, period = 1)
  expect_identical(zero_rows(as_svydesign(occasion))$psu, 1L)
  expect_identical(
    zero_rows(as_svrepdesign(occasion))$psu,
    1L
  )
})

test_that("an empty unit alone in its design stratum keeps a finite variance", {
  skip_if_not_installed("survey")
  areas <- data.frame(psu = 1:6, h = rep(c("a", "b"), c(4, 2)))
  roster <- data.frame(psu = rep(c(1:4, 6), each = 3), id = 1:15, y = 1:15)
  design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = c(a = 4, b = 1)) |>
    add_stage() |>
    cluster_by(id) |>
    draw(frac = 1, on_empty = "silent")
  schedule <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = c(TRUE, FALSE, FALSE, TRUE)
  )
  expect_warning(
    master <- execute(
      design,
      list(areas, roster),
      seed = 1,
      panels = schedule,
      small_pool = "permanent"
    ),
    class = "samplyr_warning_panel_small_pool"
  )
  # Stratum b draws PSU 5, which is empty, so it has no other unit to take
  # a multiplier from and stays a zero row of the calibration.
  expect_identical(attr(master, "metadata")$empty_parents[[1]]$rows$psu, 5L)
  window <- execute(master, period = 1:2)

  # Stratum a's panels hold PSUs 3 and 4 (totals 24 and 33) and PSUs 1 and
  # 2 (6 and 15), each pair a stratum of the window with variance 81.
  for (case in list(c("adjust", 162), c("average", 243))) {
    withr::local_options(survey.lonely.psu = case[[1]])
    total <- survey::svytotal(~y, as_svydesign(window), na.rm = TRUE)
    expect_equal(unname(coef(total)), 78, info = case[[1]])
    expect_equal(
      as.vector(survey::SE(total))^2,
      as.numeric(case[[2]]),
      info = case[[1]]
    )
  }
})

test_that("combined replicate weights never meet an empty unit's stand-in", {
  skip_if_not_installed("survey")
  # Combined weights come from splicing census units out, which have no
  # stage below, and a stand-in marks a unit a stage below found empty, so
  # no export builds this. The calibration refuses it rather than leave the
  # unit a weight in some replicate.
  data <- data.frame(psu = 1:4, w = c(2, 2, 2, 0), x = c(1, 1, 1, 0.5))
  rep <- survey::svrepdesign(
    variables = data,
    repweights = matrix(c(0, 3, 3, 0, 3, 0, 3, 0), 4),
    weights = data$w,
    type = "JK1",
    scale = 1 / 2,
    combined.weights = TRUE
  )
  ratio <- list(
    columns = cbind(.ratio_1 = data$x),
    formula = ~ 0 + .ratio_1,
    population = c(.ratio_1 = 6.5),
    variance = data$x,
    stand_in = c(0, 0, 0, 1)
  )
  expect_error(
    samplyr:::apply_window_ratio(rep, ratio),
    class = "samplyr_error_internal"
  )
})

test_that("a replicate exports its own empty units", {
  skip_if_not_installed("survey")
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  reps <- execute(
    design,
    list(empty_psu_areas(), empty_psu_roster()),
    seed = 4,
    reps = 6
  )
  records <- attr(reps, "metadata")$empty_parents
  emptied <- unique(vapply(records, function(r) r$replicate, 1L))
  kept <- setdiff(unique(reps$.replicate), emptied)
  expect_gt(length(emptied), 0L)
  expect_gt(length(kept), 0L)

  one <- function(r) reps[reps$.replicate == r, ]
  expect_identical(nrow(zero_rows(as_svydesign(one(kept[1])))), 0L)
  zero <- zero_rows(as_svydesign(one(emptied[1])))
  expect_identical(zero$psu, 1L)
  expect_identical(zero$.replicate, emptied[1])
})
