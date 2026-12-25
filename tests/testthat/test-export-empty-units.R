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

test_that("an empty primary unit is a zero row where it has no row of its own", {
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
        as_svrepdesign(x, type = type, replicates = replicates_for(type, 20)),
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
  # Each dwelling has one person, at y = 10.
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

  # PSU 1 keeps one dwelling and the other no row, as a household with no
  # eligible member. Under "silent" the within-unit term is not warned about.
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
  # read as a random hit: a lonely unit at stage 2, and an error under RWYB.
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
    # Four of six PSUs, two hits of four households: the ultimate-cluster term
    # over PSU totals (PSU 6's is zero) plus each PSU's Hansen-Hurwitz term.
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

# An earlier build recorded only the keys of an empty unit, which do not make
# a zero row. Every export and the report stop with an error on such a record.
test_that("a record that keeps no row is an error, not dropped", {
  skip_if_not_installed("survey")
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
      as_svrepdesign(sample, type = type, replicates = replicates_for(type, 5)),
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
  # without the zero row the total took PSU 1 out of the sample size of 3.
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

# Panel 1 contains PSU 4, total 65, and the empty PSU. Panel 2 contains PSU 3,
# total 80, read at twice the weight, alone in its cell, so it joins
# theirs. The empty PSU takes the multiplier of PSU 4, which shares its
# block and occasions. Every row has the same auxiliary, so the residuals
# are the ratio's u - m * sum(u) / sum(m).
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
  # The empty PSU is in a panel, and the occasions of that panel activate it.
  occasion <- execute(master, period = gone$.panel)
  expect_identical(zero_rows(as_svydesign(occasion))$psu, 1L)
  window <- execute(master, period = 1:2)
  expect_identical(zero_rows(as_svydesign(window))$psu, 1L)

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

test_that("an empty primary unit of a cohort is a zero row in an occasion that uses it", {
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

  # Stratum a's panels contain PSUs 3 and 4 (totals 24 and 33) and PSUs 1 and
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

# Combined weights come from splicing census units out, which have no
# stage below, and a stand-in marks a unit a stage below found empty, so
# no export builds this. The calibration stops with an error rather than
# give the unit a weight in some replicate.
test_that("combined replicate weights never meet an empty unit's stand-in", {
  skip_if_not_installed("survey")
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

test_that("the export of a replicate has the replicate's empty units", {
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

## A zero row for every empty unit, with empty_units = "all"

# A population where one household in five has no person, and `placeholder`
# the same population with one person of value 0 in each of them. Stage 3
# selects every person, so both give the same units at stages 1 and 2, and a
# complete record of the empty households gives the same standard errors.
eu_frames <- function(placeholder = FALSE) {
  eas <- data.frame(
    ea = 1:40,
    region = rep(c("A", "B"), each = 20),
    size = rep(c(12, 36, 12, 24), 10)
  )
  hhs <- data.frame(ea = rep(eas$ea, each = 12), hh = 1:480)
  hhs <- cbind(hhs, eas[hhs$ea, c("region", "size")])
  hhs$mos <- 1 + hhs$hh %% 4
  empty <- hhs$hh %% 5 == 0 | hhs$ea %in% c(3, 24)
  persons <- hhs[rep(hhs$hh, ifelse(empty, 0, 1 + hhs$hh %% 3)), ]
  persons$y <- 10 + persons$ea %% 7 + (seq_len(nrow(persons)) %% 5) / 2
  if (placeholder) {
    extra <- hhs[empty, ]
    extra$y <- 0
    persons <- rbind(persons, extra)
    persons <- persons[order(persons$hh), ]
  }
  list(eas, hhs, persons)
}

eu_se <- function(svy) {
  withr::local_options(survey.lonely.psu = "adjust")
  as.numeric(survey::SE(survey::svytotal(~y, svy, na.rm = TRUE)))
}

eu_designs <- function() {
  villages <- function() sampling_design() |> add_stage()
  households <- function(d, ...) {
    d |>
      add_stage() |>
      cluster_by(hh) |>
      draw(...) |>
      add_stage() |>
      draw(frac = 1, on_empty = "silent")
  }
  list(
    take_all = villages() |>
      stratify_by(region) |>
      cluster_by(ea) |>
      draw(n = c(A = 8, B = Inf)) |>
      households(n = 4),
    brewer = villages() |>
      cluster_by(ea) |>
      draw(n = 14, method = "pps_brewer", mos = size, certainty_size = 30) |>
      households(n = 4, method = "pps_brewer", mos = mos),
    replacement = villages() |>
      cluster_by(ea) |>
      draw(n = 15, method = "srswr") |>
      households(n = 4),
    systematic = villages() |>
      cluster_by(ea) |>
      draw(n = 12, method = "systematic") |>
      households(n = 3, method = "systematic"),
    one_household = villages() |>
      cluster_by(ea) |>
      draw(n = 20) |>
      households(n = 1)
  )
}

test_that("empty_units = 'all' gives the variance with the empty households", {
  skip_if_not_installed("survey")
  designs <- eu_designs()
  for (name in names(designs)) {
    s <- execute(designs[[name]], eu_frames(), seed = 1)
    full <- execute(designs[[name]], eu_frames(TRUE), seed = 1)
    for (stages in list(NULL, 1:2, 1)) {
      export <- function(x, ...) {
        suppressWarnings(suppressMessages(
          as_svydesign(x, stages = stages, ...)
        ))
      }
      svy <- export(s, empty_units = "all")
      expect_equal(eu_se(svy), eu_se(export(full)), info = name)
      expect_equal(sum(weights(svy)), sum(s$.weight), info = name)
    }
  }
})

test_that("empty_units = 'all' equals the three-stage variance by hand", {
  skip_if_not_installed("survey")
  frames <- eu_frames()
  # Every village, 5 of 12 households, then 1 person per household.
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 40) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 5) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent") |>
    execute(frames, seed = 2)
  totals <- matrix(0, 5, 40)
  for (ea in unique(s$ea)) {
    in_ea <- s$ea == ea
    y <- tapply(s$y[in_ea], s$hh[in_ea], sum)
    totals[seq_along(y), ea] <- y
  }
  by_hand <- sqrt(sum(12^2 * (1 - 5 / 12) * apply(totals, 2, stats::var) / 5))
  expect_equal(eu_se(as_svydesign(s, empty_units = "all")), by_hand)
  expect_warning(
    svy <- as_svydesign(s),
    class = "samplyr_warning_export_empty_parent"
  )
  expect_lt(eu_se(svy), 0.9 * by_hand)
})

test_that("empty_units = 'all' applies to units not fielded and to a reserve", {
  skip_if_not_installed("survey")
  selected <- function(frames, ...) {
    sampling_design() |>
      add_stage() |>
      stratify_by(region) |>
      cluster_by(ea) |>
      draw(n = c(A = 8, B = Inf)) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(...) |>
      add_stage() |>
      draw(frac = 1, on_empty = "silent") |>
      execute(frames[[1]], frames[[2]], stages = 1:2, seed = 1)
  }
  # Some households with persons are recorded as refusals.
  unfielded <- function(placeholder) {
    frames <- eu_frames(placeholder)
    s <- selected(frames, n = 5)
    s$result <- ifelse(s$hh %% 4 == 1 & s$hh %% 5 != 0, 2L, 1L)
    s$persons <- 2
    s |>
      execute(response_status = result, unit_size = persons) |>
      execute(frames[[3]], seed = 2)
  }
  # Each refusal releases one reserve household, which responds.
  reserve <- function(placeholder) {
    frames <- eu_frames(placeholder)
    s <- selected(frames, n = 4, reserve = 3)
    refused <- s$.reserve_2 == 0 & s$hh %% 4 == 1
    released <- s$.reserve_2 > 0 &
      s$.reserve_2 <= stats::ave(as.integer(refused), s$ea, FUN = sum)
    s$result <- ifelse(refused, 2L, 1L)
    s$result[s$.reserve_2 > 0 & !released] <- NA
    s |>
      execute(response_status = result) |>
      execute(frames[[3]], seed = 2)
  }
  compare <- function(sample_of, stages) {
    export <- function(x, ...) {
      suppressWarnings(suppressMessages(
        as_svydesign(x, stages = stages, ...)
      ))
    }
    s <- sample_of(FALSE)
    all <- eu_se(export(s, empty_units = "all"))
    expect_equal(all, eu_se(export(sample_of(TRUE))))
    expect_lt(eu_se(export(s)), all)
    suppressWarnings(
      expect_warning(
        as_svydesign(s, stages = stages),
        "too small or zero",
        class = "samplyr_warning_export_empty_parent"
      )
    )
  }
  compare(unfielded, NULL)
  compare(unfielded, 1:2)
  compare(unfielded, 1)
  compare(reserve, 1)
})

test_that("empty_units = 'all' stops where it has no form", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_survey_argument"
  eas <- eu_frames()[[1]]
  plan <- function(n) sampling_design() |> cluster_by(ea) |> draw(n = n)
  occasion <- execute(plan(20), eas, seed = 1, panels = subrounds(4)) |>
    execute(period = 1, subround = 1)
  expect_error(
    as_svydesign(occasion, method = "full", empty_units = "all"),
    class = class
  )
  phase2 <- sampling_design() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 5) |>
    execute(execute(plan(30), eas, seed = 1), seed = 2)
  expect_error(as_svydesign(phase2, empty_units = "all"), class = class)
  expect_error(as_svydesign(phase2, empty_units = "every"), class = class)
})

test_that("empty_units = 'all' requires the record of empty Poisson pools", {
  skip_if_not_installed("survey")
  frames <- eu_frames(TRUE)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 12) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 5) |>
    add_stage() |>
    draw(frac = 0.4, method = "bernoulli", on_empty = "silent") |>
    execute(frames, seed = 1)
  svy <- as_svydesign(s, stages = 1:2, empty_units = "all")
  # Every selected household is a unit of stage 2, with or without persons.
  expect_length(unique(svy$cluster[[2]]), 60L)
  expect_lt(length(unique(s$hh)), 60L)
  attr(s, "metadata")$empty_pools <- NULL
  expect_error(
    as_svydesign(s, stages = 1:2, empty_units = "all"),
    class = "samplyr_error_variance_missing_parents"
  )
})

## Generic replicates below a primary unit selected with certainty

test_that("the jackknife counts the empty households of a certainty village", {
  skip_if_not_installed("survey")
  jackknife <- function(x, ...) {
    eu_se(suppressWarnings(suppressMessages(as_svrepdesign(x, ...))))
  }
  designs <- eu_designs()
  for (name in names(designs)) {
    s <- execute(designs[[name]], eu_frames(), seed = 1)
    full <- execute(designs[[name]], eu_frames(TRUE), seed = 1)
    expect_equal(jackknife(s), jackknife(full), info = name)
    expect_equal(jackknife(s, stages = 1), jackknife(full, stages = 1))
  }
  # Only the households of certainty villages have a row of their own.
  s <- execute(designs$take_all, eu_frames(), seed = 1)
  svy <- suppressWarnings(suppressMessages(as_svrepdesign(s)))
  zero <- zero_rows(svy)
  expect_setequal(zero$region[!zero$ea %in% c(3, 24)], "B")
  expect_length(
    unique(svy$variables$hh[svy$variables$region == "B"]),
    80L
  )
})

test_that("village numbers repeated across regions are separate villages", {
  skip_if_not_installed("survey")
  renumber <- function(frames) {
    lapply(frames, function(d) {
      d$ea <- (d$ea - 1) %% 20 + 1
      d
    })
  }
  jackknife <- function(placeholder) {
    s <- execute(
      eu_designs()$take_all,
      renumber(eu_frames(placeholder)),
      seed = 1
    )
    eu_se(suppressWarnings(suppressMessages(as_svrepdesign(s))))
  }
  expect_equal(jackknife(FALSE), jackknife(TRUE))
})

test_that("a household emptied by a Poisson draw is counted below certainty", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 40) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 5) |>
    add_stage() |>
    draw(frac = 0.4, method = "bernoulli", on_empty = "silent") |>
    execute(eu_frames(TRUE), seed = 1)
  expect_lt(length(unique(s$hh)), 200L)
  svy <- suppressWarnings(as_svrepdesign(s, type = "JKn", stages = 1))
  expect_length(unique(svy$variables$hh), 200L)
  totals <- tapply(
    ifelse(
      is.na(svy$variables$y),
      0,
      svy$variables$y * weights(svy, "sampling")
    ),
    svy$variables$hh,
    sum
  )
  ea <- tapply(svy$variables$ea, svy$variables$hh, function(v) v[1])
  by_hand <- sqrt(sum(5 * tapply(totals, ea, stats::var)))
  expect_equal(eu_se(svy), by_hand)
})

test_that("replicates of recorded units and occasions count those households", {
  skip_if_not_installed("survey")
  # The panels are assigned before stage 3, so both populations share them.
  two_stages <- function(design, frames, ...) {
    execute(design, frames[[1]], frames[[2]], stages = 1:2, seed = 1, ...)
  }
  occasion <- function(placeholder, design, panel_stage, ...) {
    frames <- eu_frames(placeholder)
    two_stages(
      design,
      frames,
      panels = subrounds(2),
      panel_stage = panel_stage
    ) |>
      execute(frames[[3]], seed = 2) |>
      execute(period = 1, ...)
  }
  unfielded <- function(placeholder) {
    frames <- eu_frames(placeholder)
    s <- two_stages(eu_designs()$take_all, frames)
    s$result <- ifelse(s$hh %% 4 == 1 & s$hh %% 5 != 0, 2L, 1L)
    s$persons <- 2
    s |>
      execute(response_status = result, unit_size = persons) |>
      execute(frames[[3]], seed = 2)
  }
  jackknife <- function(x) {
    eu_se(suppressWarnings(suppressMessages(as_svrepdesign(x))))
  }
  expect_equal(jackknife(unfielded(FALSE)), jackknife(unfielded(TRUE)))
  for (design in eu_designs()[c("take_all", "brewer")]) {
    for (stage in 1:2) {
      expect_equal(
        jackknife(occasion(FALSE, design, stage, subround = 1)),
        jackknife(occasion(TRUE, design, stage, subround = 1))
      )
      expect_equal(
        jackknife(occasion(FALSE, design, stage)),
        jackknife(occasion(TRUE, design, stage))
      )
    }
  }
})

test_that("mrbbootstrap resamples every empty unit of every stage", {
  skip_if_not_installed("survey")
  sampled <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 20) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent")
  designs <- c(
    list(sampled = sampled),
    eu_designs()[c("take_all", "replacement")]
  )
  for (name in names(designs)) {
    s <- execute(designs[[name]], eu_frames(), seed = 1)
    full <- execute(designs[[name]], eu_frames(TRUE), seed = 1)
    withr::local_seed(1)
    svy <- suppressWarnings(suppressMessages(
      as_svrepdesign(s, type = "mrbbootstrap", replicates = 600)
    ))
    units <- function(d) unique(d[c("ea", "hh")])
    expect_identical(
      nrow(units(svy$variables)),
      nrow(units(as.data.frame(full))),
      info = name
    )
    # The replicates are random, and 600 have a relative error of 3 percent.
    exact <- eu_se(suppressWarnings(as_svydesign(full)))
    expect_equal(eu_se(svy), exact, tolerance = 0.1, info = name)
  }
})

test_that("mrbbootstrap accepts an empty unit at any stage", {
  skip_if_not_installed("survey")
  # Village 1 has no household, and one segment in four has none.
  persons <- expand.grid(person = 1:3, hh = 1:6, segment = 1:4, ea = 1:10)
  persons$y <- 5 + persons$hh %% 3 + persons$ea %% 4
  persons <- persons[persons$ea != 1 & persons$segment != 2, ]
  segments <- expand.grid(segment = 1:4, ea = 1:10)
  hhs <- unique(persons[c("ea", "segment", "hh")])
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 10) |>
    add_stage() |>
    cluster_by(segment) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 3, on_empty = "silent") |>
    add_stage() |>
    draw(n = 2) |>
    execute(data.frame(ea = 1:10), segments, hhs, persons, seed = 1)
  withr::local_seed(1)
  svy <- suppressWarnings(
    as_svrepdesign(s, type = "mrbbootstrap", replicates = 600)
  )
  replicates <- as.matrix(weights(svy, "analysis"))
  expect_true(all(is.finite(replicates)))
  expect_true(all(replicates[is.na(svy$variables$.sample_id), ] == 0))
  exact <- eu_se(as_svydesign(s, empty_units = "all"))
  expect_equal(eu_se(svy), exact, tolerance = 0.1)
})

## Empty units at a stage with strata

test_that("an empty unit above a stage with one stratification variable is exported", {
  skip_if_not_installed("survey")
  eas <- data.frame(ea = 1:6)
  hhs <- expand.grid(hh = 1:4, ea = 1:6)
  hhs$id <- 10 * hhs$ea + hhs$hh
  persons <- expand.grid(sex = c("f", "m"), id = hhs$id, p = 1:3)
  persons <- merge(hhs, persons)
  persons$y <- persons$id %% 7 + persons$p
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(sex) |>
    draw(n = 1, on_empty = "silent")
  s2 <- execute(design, eas, hhs, stages = 1:2, seed = 1)
  gone <- c(s2$id[1], s2$id[s2$ea == s2$ea[3]])
  # The reference has those households with one person of each sex, at zero.
  zero <- persons[persons$id %in% gone & persons$p == 1, ]
  zero$y <- 0
  kept <- persons[!persons$id %in% gone, ]
  s <- execute(s2, kept, seed = 2)
  full <- execute(s2, rbind(kept, zero), seed = 2)
  expect_gt(eu_se(as_svydesign(full)), 0)
  expect_equal(
    eu_se(as_svydesign(s, empty_units = "all")),
    eu_se(as_svydesign(full))
  )
  for (type in c("JK1", "subbootstrap")) {
    se <- function(x) {
      withr::with_seed(
        3,
        eu_se(suppressWarnings(as_svrepdesign(x, type = type)))
      )
    }
    expect_equal(se(s), se(full), info = type)
  }
})

## Empty units of an occasion

# Eight villages in stratum a and eight in b, with large and small sizes. The
# households without persons have a row at y = 0 with `placeholder`.
eo_master <- function(
  first,
  panel_stage,
  schedule,
  placeholder,
  seed,
  last = function(d) draw(d, frac = 1, on_empty = "silent")
) {
  eas <- data.frame(
    ea = 1:16,
    st = rep(c("a", "b"), each = 8),
    size = c(100, 90, 3:8, 100, 80, 4:9)
  )
  hhs <- expand.grid(hh = 1:12, ea = 1:16)
  persons <- cbind(hhs, p = 1)
  row <- seq_len(nrow(persons))
  persons$y <- 1 + (row * 7) %% 19
  empty <- (row * row) %% 11 < 5
  persons$y[empty] <- 0
  if (!placeholder) {
    persons <- persons[!empty, ]
  }
  sampling_design() |>
    add_stage() |>
    stratify_by(st) |>
    cluster_by(ea) |>
    first() |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    last() |>
    execute(
      eas,
      hhs,
      stages = 1:2,
      seed = seed,
      panels = schedule,
      panel_stage = panel_stage
    ) |>
    suppressMessages() |>
    execute(persons, seed = 99)
}

eo_firsts <- list(
  certainty = function(d) draw(d, n = 6, method = "pps_brewer", mos = size),
  srs = function(d) draw(d, n = 6),
  take_all = function(d) draw(d, n = c(a = Inf, b = 6))
)
eo_rotating <- data.frame(period = 1:2, panel = 1:2, active = TRUE)
eo_identity <- data.frame(
  period = c(1, 1, 2),
  panel = c(1, 2, 1),
  active = TRUE
)

# Without a treatment of lonely strata, so that none is hidden.
eo_se <- function(svy) {
  as.numeric(survey::SE(survey::svytotal(~y, svy, na.rm = TRUE)))
}

test_that("an occasion counts the households without persons", {
  skip_if_not_installed("survey")
  routes <- list(
    occasion = list(eo_rotating, 1),
    window = list(eo_rotating, 1:2),
    identity = list(eo_identity, 1)
  )
  se <- function(x, ...) eo_se(suppressWarnings(as_svydesign(x, ...)))
  jackknife <- function(x) {
    eo_se(suppressWarnings(suppressMessages(as_svrepdesign(x))))
  }
  for (first in names(eo_firsts)) {
    for (stage in 1:2) {
      for (route in names(routes)) {
        for (seed in 1:2) {
          occasion <- function(placeholder) {
            eo_master(
              eo_firsts[[first]],
              stage,
              routes[[route]][[1]],
              placeholder,
              seed
            ) |>
              execute(period = routes[[route]][[2]])
          }
          s <- occasion(FALSE)
          full <- occasion(TRUE)
          info <- paste(first, stage, route, seed)
          expect_lt(nrow(s), nrow(full))
          expect_equal(se(s, empty_units = "all"), se(full), info = info)
          expect_equal(jackknife(s), jackknife(full), info = info)
        }
      }
    }
  }
})

test_that("a village with no row in an occasion keeps its zero total", {
  skip_if_not_installed("survey")
  # Panels of households: every village is in both periods.
  eas <- data.frame(ea = 1:6)
  hhs <- expand.grid(hh = 1:4, ea = 1:6)
  s2 <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(frac = 1, on_empty = "silent") |>
    execute(
      eas,
      hhs,
      stages = 1:2,
      seed = 1,
      panels = eo_rotating,
      panel_stage = 2
    )
  persons <- data.frame(s2[c("ea", "hh")], y = 1 + s2$ea)
  # The households of period 1 in one village have no person.
  at <- s2$ea == s2$ea[1] & s2$.panel == 1
  o <- execute(s2, persons[!at, ], seed = 2) |> execute(period = 1)
  expect_length(unique(o$ea), 3L)
  totals <- tapply(
    o$y * o$.weight,
    factor(o$ea, unique(s2$ea)),
    sum,
    default = 0
  )
  by_hand <- sqrt(4 * stats::var(as.vector(totals)))
  expect_equal(eo_se(as_svydesign(o)), by_hand)
  expect_equal(
    eo_se(suppressWarnings(as_svrepdesign(o, type = "JK1"))),
    by_hand
  )
})

## Units emptied by a random-size draw

test_that("a village emptied by a Bernoulli draw keeps its zero total", {
  skip_if_not_installed("survey")
  eas <- data.frame(ea = 1:20)
  persons <- expand.grid(p = 1:3, ea = 1:20)
  persons$y <- 10 + persons$ea
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 12) |>
    add_stage() |>
    draw(frac = 0.3, method = "bernoulli", on_empty = "silent") |>
    execute(eas, persons, seed = 1)
  expect_lt(length(unique(s$ea)), 12L)
  totals <- c(
    tapply(s$y * s$.weight, s$ea, sum),
    rep(0, 12L - length(unique(s$ea)))
  )
  by_hand <- sqrt(12 * stats::var(totals))
  expect_equal(eo_se(as_svydesign(s, stages = 1)), by_hand)
  svy <- suppressWarnings(as_svrepdesign(s, type = "JK1", stages = 1))
  expect_equal(eo_se(svy), by_hand)
})

test_that("an occasion counts the units emptied by a Bernoulli draw", {
  skip_if_not_installed("survey")
  half <- function(d) {
    draw(d, frac = 0.5, method = "bernoulli", on_empty = "silent")
  }
  for (first in names(eo_firsts)) {
    for (stage in 1:2) {
      m <- eo_master(
        eo_firsts[[first]],
        stage,
        eo_rotating,
        TRUE,
        1,
        last = half
      )
      o <- execute(m, period = 1)
      # Every selected household of the occasion is in the jackknife, through
      # its village or below a certainty village as its own unit.
      drawn <- eo_master(eo_firsts[[first]], stage, eo_rotating, TRUE, 1)
      ref <- execute(drawn, period = 1)
      key <- function(x) paste(x$ea, x$hh)
      y <- tapply(o$y * o$.weight, factor(key(o), key(ref)), sum, default = 0)
      ref$y <- as.vector(y[key(ref)]) / ref$.weight
      expect_lt(nrow(o), nrow(ref))
      jackknife <- function(x) {
        eo_se(suppressWarnings(suppressMessages(as_svrepdesign(x))))
      }
      info <- paste(first, stage)
      expect_equal(jackknife(o), jackknife(ref), info = info)
      expect_equal(
        eo_se(as_svydesign(o, empty_units = "all")),
        eo_se(as_svydesign(ref)),
        info = info
      )
    }
  }
})

test_that("a village emptied by a Bernoulli draw is in its panel's occasions", {
  skip_if_not_installed("survey")
  eas <- data.frame(ea = 1:40)
  persons <- expand.grid(p = 1:3, ea = 1:40)
  persons$y <- 10 + persons$ea
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 16) |>
    add_stage() |>
    draw(frac = 0.3, method = "bernoulli", on_empty = "silent")
  selected <- execute(design, eas, stages = 1, seed = 1, panels = eo_rotating)
  panel <- split(selected$ea, selected$.panel)
  # Village totals, zero for a village without a row.
  totals <- function(x, ea) {
    as.vector(tapply(x$y * x$.weight, factor(x$ea, ea), sum, default = 0))
  }
  between <- function(z) length(z) * stats::var(z)

  # Both persons' draws in one call, then each occasion's in its own call.
  master <- execute(selected, persons, seed = 2)
  by_period <- execute(selected, persons, period = 1, seed = 2) |>
    execute(persons, period = 2, seed = 3)
  for (m in list(master, by_period)) {
    for (p in 1:2) {
      o <- execute(m, period = p)
      by_hand <- sqrt(between(totals(o, panel[[p]])))
      expect_equal(eo_se(as_svydesign(o)), by_hand)
      svy <- suppressWarnings(as_svrepdesign(o, type = "JK1"))
      expect_equal(eo_se(svy), by_hand)
    }
    w <- execute(m, period = 1:2)
    expect_lt(length(unique(w$ea)), 16L)
    # The strata of a window are the quota blocks of the panels, which are
    # pairs of villages here.
    svy <- as_svydesign(w)
    at <- match(selected$ea, svy$variables$ea)
    stratum <- svy$variables$.window_cell[at]
    expect_identical(as.vector(table(stratum)), rep(2L, 8))
    by_hand <- sqrt(sum(tapply(totals(w, selected$ea), stratum, between)))
    expect_equal(eo_se(svy), by_hand)
  }

  # Panels assigned after the draw of the persons contain every village.
  late <- execute(design, eas, persons, seed = 1, panels = eo_rotating)
  expect_lt(length(unique(late$ea)), 16L)
  units <- vapply(
    1:2,
    function(p) {
      svy <- as_svydesign(execute(late, period = p))
      length(unique(svy$variables$ea))
    },
    integer(1)
  )
  expect_identical(units, c(8L, 8L))
})

## The warning of units left out below certainty

test_that("the default warns of a standard error without the empty units below certainty", {
  skip_if_not_installed("survey")
  class <- "samplyr_warning_export_empty_parent"
  # Every village is selected, and every household with persons has total 10.
  hhs <- expand.grid(hh = 1:10, ea = 1:5)
  persons <- cbind(hhs, y = 10)[hhs$hh %% 3 != 0, ]
  build <- function(on_empty = "silent", ...) {
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 5, method = "pps_brewer", mos = size) |>
      add_stage() |>
      cluster_by(hh) |>
      draw(n = 5) |>
      add_stage() |>
      draw(frac = 1, on_empty = on_empty) |>
      execute(
        data.frame(ea = 1:5, size = 1),
        hhs,
        persons,
        seed = 1,
        ...
      ) |>
      suppressWarnings() |>
      suppressMessages()
  }
  count <- function(expr) {
    n <- 0L
    withCallingHandlers(
      expr,
      samplyr_warning_export_empty_parent = function(w) {
        certain <- grepl("too small or zero", conditionMessage(w))
        n <<- n + certain
        expect_identical(
          grepl('empty_units = "all"', conditionMessage(w), fixed = TRUE),
          certain
        )
        invokeRestart("muffleWarning")
      },
      samplyr_warning_lonely_psu = function(w) invokeRestart("muffleWarning")
    )
    n
  }
  for (on_empty in c("silent", "warn")) {
    s <- build(on_empty)
    expect_equal(eo_se(suppressWarnings(as_svydesign(s))), 0)
    expect_identical(count(as_svydesign(s)), 1L)
    expect_identical(count(as_svydesign(s, stages = 1:2)), 1L)
    by_hand <- sqrt(sum(
      tapply(
        ifelse(paste(hhs$ea, hhs$hh) %in% paste(s$ea, s$hh), 10, NA),
        hhs$ea,
        function(v) {
          n <- sum(!is.na(v))
          10^2 * (1 - 5 / 10) * stats::var(rep(c(10, 0), c(n, 5 - n))) / 5
        }
      )
    ))
    expect_identical(count(svy <- as_svydesign(s, empty_units = "all")), 0L)
    expect_equal(eo_se(svy), by_hand)
  }
  # The report states the same class.
  row <- suppressMessages(variance_estimators(build()))[1, ]
  expect_null(ve_disagreement(row, ve_outcome("linearization", build(), NULL)))

  # A single occasion, a window and an occasion that activates every unit.
  for (schedule in list(eo_rotating, eo_identity)) {
    m <- build(panels = schedule, panel_stage = 2)
    o <- execute(m, period = 1)
    expect_identical(count(as_svydesign(o)), 1L)
    expect_identical(count(as_svydesign(o, empty_units = "all")), 0L)
  }
  w <- execute(build(panels = eo_rotating, panel_stage = 2), period = 1:2)
  expect_identical(count(as_svydesign(w)), 1L)
  # Below a sampled village the household is in the village's total.
  srs <- eo_master(eo_firsts$srs, 1, eo_rotating, FALSE, 1)
  expect_no_warning(as_svydesign(execute(srs, period = 1)), class = class)
})

test_that("an empty primary unit is one unit when its register has several rows", {
  skip_if_not_installed("survey")
  register <- expand.grid(hh = 1:10, ea = 1:12)
  register$y <- (register$hh * 7 + register$ea * 3) %% 11
  listing <- register[register$ea %% 3 != 0, ]
  for (method in c("srswor", "srswr")) {
    design <- sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 6) |>
      add_stage() |>
      draw(n = 3, method = method, on_empty = "warn")
    exports <- lapply(list(register, unique(register["ea"])), function(frame) {
      sample <- suppressWarnings(
        design |>
          execute(frame, stages = 1, seed = 1) |>
          execute(listing, seed = 2),
        classes = "samplyr_warning_empty_parent"
      )
      n_empty <- 6 - length(unique(sample$ea))
      expect_warning(
        svy <- as_svydesign(sample),
        paste(n_empty, "selected"),
        class = "samplyr_warning_export_empty_parent"
      )
      list(sample = sample, svy = svy)
    })
    drawn <- as.data.frame(exports[[1]]$sample)
    selected <- unique(
      as.data.frame(execute(design, register, stages = 1, seed = 1))$ea
    )
    expect_true(any(!selected %in% drawn$ea))
    # The two-stage variance by hand, with a zero total for an empty EA.
    totals <- vapply(selected, function(i) 10 * mean(drawn$y[drawn$ea == i]), 0)
    totals[is.nan(totals)] <- 0
    within <- vapply(
      selected,
      function(i) {
        y <- drawn$y[drawn$ea == i]
        if (length(y) == 0) {
          return(0)
        }
        100 * stats::var(y) / 3 * if (method == "srswor") 0.7 else 1
      },
      0
    )
    by_hand <- 144 * (1 - 6 / 12) * stats::var(totals) / 6 + 2 * sum(within)
    for (export in exports) {
      total <- survey::svytotal(~y, export$svy, na.rm = TRUE)
      expect_equal(as.numeric(survey::SE(total))^2, by_hand)
    }
  }
})

test_that("an empty unit has one zero row per hit with a register of several rows", {
  skip_if_not_installed("survey")
  register <- expand.grid(hh = 1:10, ea = 1:12)
  register$y <- (register$hh * 7 + register$ea * 3) %% 11
  # Empty because the listing has no household, or because none was drawn.
  second <- list(
    listing = list(
      frame = register[register$ea %% 3 != 0, ],
      draw = \(d) draw(d, n = 3, on_empty = "silent")
    ),
    draw = list(
      frame = register,
      draw = \(d) {
        draw(d, frac = 0.12, method = "bernoulli", on_empty = "silent")
      }
    )
  )
  for (method in c("srswor", "srswr")) {
    for (case in second) {
      design <- sampling_design() |>
        add_stage() |>
        cluster_by(ea) |>
        draw(n = 8, method = method) |>
        add_stage() |>
        case$draw()
      first <- execute(design, register, stages = 1, seed = 2)
      sample <- execute(first, case$frame, seed = 1)
      hit <- c("ea", if (method == "srswr") ".draw_1")
      selected <- unique(as.data.frame(first)[hit])
      drawn <- unique(as.data.frame(sample)[hit])
      n_empty <- nrow(selected) - nrow(drawn)
      expect_gt(n_empty, 0)
      svy <- as_svrepdesign(sample, type = "rwyb", replicates = 10)
      zero <- svy$variables[svy$variables$.weight == 0, hit, drop = FALSE]
      expect_equal(nrow(zero), n_empty)
      # With replacement, one unit is empty in two of its hits.
      expect_equal(anyDuplicated(zero$ea) > 0, method == "srswr")
      expect_equal(nrow(unique(rbind(zero, drawn))), nrow(selected))
    }
  }
})

test_that("a phase 2 is exported when an empty unit has several register rows", {
  skip_if_not_installed("survey")
  register <- expand.grid(hh = 1:10, ea = 1:24)
  register$y <- (register$hh * 7 + register$ea * 3) %% 11
  listing <- register[register$ea %% 3 != 0, ]
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 16) |>
    add_stage() |>
    draw(n = 3, on_empty = "silent")
  variances <- vapply(
    list(register, unique(register["ea"])),
    function(frame) {
      phase1 <- design |>
        execute(frame, stages = 1, seed = 3) |>
        execute(listing, seed = 4)
      expect_lt(length(unique(phase1$ea)), 16)
      phase2 <- sampling_design() |> draw(n = 12) |> execute(phase1, seed = 5)
      total <- survey::svytotal(~y, as_svydesign(phase2), na.rm = TRUE)
      as.numeric(survey::SE(total))
    },
    0
  )
  expect_equal(variances[1], variances[2])
})
