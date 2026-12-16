## The variance input and its assembled form, against closed forms

## Every expected value is the textbook estimator computed from the sample
## and the frame alone (rung 1). The forms' unbiasedness is shown by
## enumeration in test-variance-form.R, so these tests check that a real
## sample reaches the right kernels, pools and multipliers.

input_variance <- function(s, var = "y") {
  input <- build_variance_input(s)
  variance_input_total(input, build_variance_form(input), input$rows[[var]])
}

test_that("an SRSWOR sample gets the textbook variance", {
  frame <- data.frame(
    id = 1:20,
    y = c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4)
  )
  s <- sampling_design() |> draw(n = 6) |> execute(frame, seed = 1)
  expect_equal(input_variance(s), 20^2 * (1 - 6 / 20) * stats::var(s$y) / 6)
})

test_that("a stratified SRSWOR sample adds its strata", {
  frame <- data.frame(h = rep(c("a", "b"), c(8, 12)), y = (1:20)^1.5)
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = c(a = 3, b = 4)) |>
    execute(frame, seed = 2)
  want <- sum(vapply(
    c("a", "b"),
    function(h) {
      N <- sum(frame$h == h)
      y <- s$y[s$h == h]
      n <- length(y)
      N^2 * (1 - n / N) * stats::var(y) / n
    },
    numeric(1)
  ))
  expect_equal(input_variance(s), want)
})

test_that("a two-stage SRS sample scales its second stage by the first", {
  # Sarndal, Swensson and Wretman (1992), Result 4.3.1, with SRS at both
  # stages: the first stage on estimated totals plus sum V_i / pi_Ii.
  frame <- data.frame(
    psu = rep(1:6, each = 4),
    h = rep(c("a", "b"), each = 12),
    y = c(
      2,
      9,
      4,
      4,
      7,
      1,
      0,
      3,
      8,
      8,
      2,
      5,
      6,
      1,
      9,
      3,
      3,
      7,
      2,
      2,
      5,
      0,
      4,
      6
    )
  )
  s <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  M <- 4
  m <- 2
  t_hat <- tapply(s$y, s$psu, function(y) M * mean(y))
  v_i <- tapply(s$y, s$psu, function(y) M^2 * (1 - m / M) * stats::var(y) / m)
  h_psu <- tapply(s$h, s$psu, `[`, 1)
  between <- sum(vapply(
    c("a", "b"),
    function(h) {
      t <- t_hat[h_psu == h]
      3^2 * (1 - 2 / 3) * stats::var(t) / 2
    },
    numeric(1)
  ))
  within <- sum(v_i / (2 / 3))
  expect_equal(input_variance(s), between + within)
})

test_that("an SRSWR sample gets the Hansen-Hurwitz variance over its draws", {
  frame <- data.frame(h = rep(c("a", "b"), c(10, 14)), y = sqrt(1:24) * 3)
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 4, method = "srswr") |>
    execute(frame, seed = 2)
  want <- sum(vapply(
    c("a", "b"),
    function(h) {
      N <- sum(frame$h == h)
      y <- s$y[s$h == h]
      N^2 * stats::var(y) / length(y)
    },
    numeric(1)
  ))
  expect_equal(input_variance(s), want)
})

test_that("a multinomial PPS sample gets the Hansen-Hurwitz variance", {
  frame <- data.frame(
    id = 1:15,
    size = c(5, 1, 3, 8, 2, 2, 9, 4, 1, 6, 3, 3, 7, 2, 5)
  )
  frame$y <- 2 * frame$size + c(1, -1, 0, 2, 1, 0, -2, 1, 0, 1, -1, 2, 0, 1, -1)
  n <- 5
  s <- sampling_design() |>
    draw(n = n, method = "pps_multinomial", mos = size) |>
    execute(frame, seed = 3)
  z <- s$y / (s$size / sum(frame$size))
  expect_equal(input_variance(s), sum((z - mean(z))^2) / (n * (n - 1)))
})

test_that("a Poisson PPS sample gets the Horvitz-Thompson variance", {
  frame <- data.frame(
    id = 1:20,
    size = rep(c(1, 2, 3, 4), 5),
    y = c(1:20) %% 7 + 1
  )
  s <- sampling_design() |>
    draw(n = 8, method = "pps_poisson", mos = size) |>
    execute(frame, seed = 4)
  pik <- 1 / s$.weight
  expect_equal(input_variance(s), sum((1 - pik) * (s$y / pik)^2))
})

test_that("a cluster a random-size stage emptied keeps its place in the pool", {
  # The fixture of the RWYB test: an SRS of clusters, Bernoulli households
  # within them, where an emptied cluster is a total of zero.
  N <- 6
  n <- 4
  p <- 0.3
  psu <- data.frame(psu = 1:N)
  hh <- data.frame(
    psu = rep(1:N, each = 3),
    id = 1:18,
    y = c(2, 3, 4, 10, 12, 14, 1, 1, 2, 30, 35, 40, 5, 6, 7, 8, 8, 9)
  )
  design <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = n) |>
    add_stage() |>
    draw(frac = p, method = "bernoulli", on_empty = "silent")
  emptied <- integer(0)
  for (seed in c(1, 3, 5, 12)) {
    s <- execute(design, psu, hh, seed = seed, frame_digest = "none")
    first <- execute(design, psu, seed = seed, stages = 1)
    emptied <- c(emptied, length(setdiff(first$psu, s$psu)))
    t <- vapply(first$psu, function(i) sum(s$y[s$psu == i]) / p, 0)
    want <- N^2 *
      (1 - n / N) *
      stats::var(t) /
      n +
      (N / n) * sum((1 - p) * s$y^2 / p^2)
    expect_equal(input_variance(s), want, info = paste(seed))
  }
  expect_true(all(emptied > 0L))
  # Without the record of empty pools, an emptied cluster cannot be placed.
  s <- execute(design, psu, hh, seed = 1)
  attr(s, "metadata")$empty_pools <- list()
  expect_error(
    build_variance_input(s),
    class = "samplyr_error_variance_missing_parents"
  )
})

test_that("a first stage with replacement contains the stages below it", {
  frame <- data.frame(
    psu = rep(1:6, each = 4),
    y = c(
      2,
      9,
      4,
      4,
      7,
      1,
      0,
      3,
      8,
      8,
      2,
      5,
      6,
      1,
      9,
      3,
      3,
      7,
      2,
      2,
      5,
      0,
      4,
      6
    )
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 4, method = "srswr") |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 6)
  input <- build_variance_input(s)
  expect_equal(input$stages[[2]]$multiplier, rep(0, nrow(input$rows)))
  expect_false(any(input$stages[[2]]$active))
  expect_length(build_variance_form(input)$terms, 1L)
  # One estimated total per draw occurrence.
  t_hat <- tapply(s$y, s$.draw_1, function(y) 4 * mean(y))
  expect_equal(input_variance(s), 6^2 * stats::var(t_hat) / 4)
})

test_that("a certainty primary unit passes a multiplier of one down", {
  frame <- data.frame(
    psu = rep(1:6, each = 3),
    size = rep(c(40, 2, 3, 2, 4, 3), each = 3),
    y = 1:18
  )
  expect_message(
    s <- sampling_design() |>
      add_stage() |>
      cluster_by(psu) |>
      draw(n = 3, method = "pps_brewer", mos = size) |>
      add_stage() |>
      draw(n = 2) |>
      execute(frame, seed = 7),
    class = "samplyr_message_certainty_selected"
  )
  input <- build_variance_input(s)
  first <- input$stages[[1]]
  second <- input$stages[[2]]
  big <- input$rows$psu == 1
  expect_true(any(big))
  expect_true(all(first$certain[big]))
  expect_false(any(first$certain[!big]))
  expect_equal(second$multiplier[big], rep(1, sum(big)))
  expect_equal(second$multiplier[!big], first$prob[!big])
  expect_true(all(second$active))
  expect_false(any(first$active[big]))
})

test_that("a noncertainty singleton is an error by class", {
  frame <- data.frame(h = rep(c("a", "b"), c(5, 6)), y = 1:11)
  expect_message(
    s <- sampling_design() |>
      stratify_by(h) |>
      draw(n = c(a = 1, b = 3)) |>
      execute(frame, seed = 1),
    class = "samplyr_message_singleton_pool"
  )
  expect_error(
    build_variance_form(build_variance_input(s)),
    class = "samplyr_error_variance_singleton"
  )
})

test_that("first-order quantities are tagged by their kind", {
  frame <- data.frame(id = 1:12, y = 1:12)
  wor <- sampling_design() |> draw(n = 4) |> execute(frame, seed = 1)
  wr <- sampling_design() |>
    draw(n = 4, method = "srswr") |>
    execute(frame, seed = 1)
  expect_identical(
    build_variance_input(wor)$stages[[1]]$first_order,
    "inclusion"
  )
  expect_identical(
    build_variance_input(wr)$stages[[1]]$first_order,
    "expected_hits"
  )
})

## Routing of each method to its kernel

# Two strata of six units. The expected SYG value uses joint
# probabilities from enumerating every Sampford sample of each stratum
# (rung 2), so the matrix sondage gives and the matching of its units
# to the sample are both checked.
test_that("a Sampford stage gets SYG from the pool's exact joint probabilities", {
  frame <- data.frame(
    h = rep(c("a", "b"), each = 6),
    size = c(3, 6, 4.5, 7.5, 5, 4, 2, 2, 5, 3, 4, 4),
    y = c(4, 9, 1, 7, 3, 6, 2, 8, 5, 5, 1, 9)
  )
  checked <- 0L
  for (seed in 1:4) {
    s <- sampling_design() |>
      stratify_by(h) |>
      draw(n = 3, method = "pps_sampford", mos = size) |>
      execute(frame, seed = seed, frame_digest = "full")
    want <- 0
    for (h in c("a", "b")) {
      rows <- which(frame$h == h)
      pik <- 3 * frame$size[rows] / sum(frame$size[rows])
      joint <- enum_joint_hits(enum_sampford(pik))
      ids <- match(
        paste(s$h, s$size, s$y)[s$h == h],
        paste(frame$h, frame$size, frame$y)[rows]
      )
      p <- pik[ids]
      w <- (tcrossprod(p) - joint[ids, ids]) / joint[ids, ids]
      diag(w) <- 0
      z <- s$y[s$h == h] / p
      want <- want + sum(w * outer(z, z, "-")^2) / 2
    }
    expect_equal(input_variance(s), want, tolerance = 1e-10, info = seed)
    checked <- checked + 1L
  }
  expect_equal(checked, 4L)
  # The default digest summarizes the values, so the exact form is an error.
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 3, method = "pps_sampford", mos = size) |>
    execute(frame, seed = 1)
  err <- expect_error(
    build_variance_input(s),
    class = "samplyr_error_variance_joint_unavailable"
  )
  text <- gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  expect_match(text, "Stage 1's joint probabilities cannot", fixed = TRUE)
  expect_match(text, "the inclusion probability of every unit", fixed = TRUE)
  expect_no_match(text, "hits")
})

test_that("a CPS stage gets SYG from the pool's exact joint probabilities", {
  # CPS working weights are solved from the targets by the fixed point
  # w <- w * pik / pi(w), and every sample is enumerated (rung 2).
  frame <- data.frame(size = c(3, 6, 4.5, 7.5, 5, 4), y = c(4, 9, 1, 7, 3, 6))
  pik <- 3 * frame$size / sum(frame$size)
  w <- pik
  for (iter in 1:500) {
    w <- w * pik / enum_mean_hits(enum_cps(w, 3))
  }
  design <- enum_cps(w, 3)
  expect_equal(enum_mean_hits(design), pik, tolerance = 1e-10)
  joint <- enum_joint_hits(design)
  for (seed in 1:3) {
    s <- sampling_design() |>
      draw(n = 3, method = "pps_cps", mos = size) |>
      execute(frame, seed = seed, frame_digest = "full")
    ids <- match(paste(s$size, s$y), paste(frame$size, frame$y))
    p <- pik[ids]
    wt <- (tcrossprod(p) - joint[ids, ids]) / joint[ids, ids]
    diag(wt) <- 0
    z <- s$y / p
    expect_equal(
      input_variance(s),
      sum(wt * outer(z, z, "-")^2) / 2,
      tolerance = 1e-8,
      info = seed
    )
  }
})

test_that("Brewer's family matches today's linearized variance (route check)", {
  # Rung 4: the linearized export uses survey's pps = "brewer", the same
  # estimator, so this shows the routing, not correctness.
  skip_if_not_installed("survey")
  frame <- data.frame(
    h = rep(c("a", "b"), each = 15),
    size = rep(c(3, 1, 4, 1, 5, 9, 2, 6, 5, 3), 3),
    x = 1:30
  )
  frame$y <- 2 * frame$size + frame$x %% 4
  checked <- character(0)
  for (method in c("pps_brewer", "pps_sps", "pps_pareto", "cube")) {
    design <- if (method == "cube") {
      sampling_design() |>
        stratify_by(h) |>
        draw(n = 4, method = method, mos = size, aux = c(x))
    } else {
      sampling_design() |>
        stratify_by(h) |>
        draw(n = 4, method = method, mos = size)
    }
    s <- execute(design, frame, seed = 5)
    linearized <- as.numeric(stats::vcov(
      survey::svytotal(~y, as_svydesign(s))
    ))
    expect_equal(input_variance(s), linearized, info = method)
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("pps_brewer", "pps_sps", "pps_pareto", "cube"))
})

test_that("an equal-probability systematic stage gets the SRSWOR form", {
  frame <- data.frame(id = 1:30, y = (1:30) %% 7)
  s <- sampling_design() |>
    draw(n = 6, method = "systematic") |>
    execute(frame, seed = 2)
  expect_equal(input_variance(s), 30^2 * (1 - 6 / 30) * stats::var(s$y) / 6)
})

test_that("methods without a kernel are an error by class", {
  frame <- data.frame(
    id = 1:40,
    size = rep(1:4, 10),
    x = (1:40) %% 5,
    lon = (1:40) %% 7,
    lat = (1:40) %% 3,
    y = 1:40,
    g = rep(c("u", "v"), 20)
  )
  # Systematic minimum replacement has no exact form.
  s <- sampling_design() |>
    draw(n = 5, method = "pps_systematic_mr", mos = size) |>
    execute(frame, seed = 1)
  expect_error(
    build_variance_form(
      build_variance_input(s, minimum_replacement = "syg"),
      minimum_replacement = "syg"
    ),
    class = "samplyr_error_variance_method_unsupported"
  )
})

test_that("joint probabilities that do not match the units are refused", {
  # The guard behind the matching of units: a stage whose recorded
  # probabilities differ from the matrix diagonal must not get a kernel.
  frame <- data.frame(size = c(3, 6, 4.5, 7.5, 5, 4), y = 1:6)
  s <- sampling_design() |>
    draw(n = 3, method = "pps_cps", mos = size) |>
    execute(frame, seed = 1, frame_digest = "full")
  input <- build_variance_input(s)
  stage <- input$stages[[1]]
  args <- list(
    s,
    input$rows,
    get_design(s),
    get_stages_executed(s),
    1L,
    stage$unit
  )
  expect_no_error(do.call(
    variance_stage_joint,
    c(args, list(stage$prob, rlang::current_env()))
  ))
  expect_error(
    do.call(
      variance_stage_joint,
      c(args, list(stage$prob * 0.9, rlang::current_env()))
    ),
    class = "samplyr_error_internal"
  )
  # A method that calibrates its probabilities realizes them within 1e-9,
  # which is not a mismatch of units, and a gap of 1e-6 is.
  expect_no_error(do.call(
    variance_stage_joint,
    c(args, list(stage$prob * (1 + 2e-9), rlang::current_env()))
  ))
  expect_error(
    do.call(
      variance_stage_joint,
      c(args, list(stage$prob * (1 + 1e-6), rlang::current_env()))
    ),
    class = "samplyr_error_internal"
  )
})

test_that("a frame column named like a hit column leaves a first stage's units unchanged", {
  # The variance cannot depend on a column the design does not name.
  set.seed(1)
  frame <- data.frame(
    cl = rep(1:8, each = 3),
    m = rep(c(2, 3, 5, 4, 6, 3, 2, 5), each = 3),
    y = round(stats::runif(24, 1, 20))
  )
  total <- function(frame, method) {
    s <- sampling_design() |>
      cluster_by(cl) |>
      draw(n = 3, method = method, mos = m) |>
      execute(frame, seed = 2, frame_digest = "full")
    input_variance(s)
  }
  for (method in c("pps_cps", "pps_sampford")) {
    labelled <- frame
    labelled$.draw_ <- rep(1:3, 8)
    expect_equal(total(labelled, method), total(frame, method), info = method)
  }
})

## Stages below an empty parent unit

## PSU 3 has no element, so a sample that selects it has a zero-weight
## placeholder row for it. The placeholder counts in the stage-1 term with a
## total of zero and takes no part in any stage-2 term.

empty_parent_frames <- function() {
  list(
    psu = data.frame(psu = 1:4),
    el = data.frame(
      psu = rep(c(1, 2, 4), each = 6),
      id = 1:18,
      size = rep(c(1, 2, 3, 6, 2, 4), 3),
      y = c(2, 3, 5, 10, 12, 14, 1, 1, 2, 30, 35, 40, 5, 6, 7, 8, 8, 9)
    )
  )
}

## The first seed whose sample selects the empty PSU.
empty_parent_sample <- function(stage2, frame_digest = "summary") {
  fr <- empty_parent_frames()
  design <- sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu) |>
    draw(n = 3) |>
    add_stage("el") |>
    stage2()
  for (seed in 1:40) {
    s <- suppressMessages(execute(
      design,
      list(fr$psu, fr$el),
      seed = seed,
      frame_digest = frame_digest
    ))
    if (length(sample_empty_parents(s)) > 0L) {
      return(s)
    }
  }
  stop("no seed selects the empty PSU")
}

empty_parent_variance <- function(s, y, systematic, minimum_replacement) {
  input <- build_variance_input(s, minimum_replacement = minimum_replacement)
  form <- build_variance_form(
    input,
    systematic = systematic,
    minimum_replacement = minimum_replacement
  )
  variance_input_total(input, form, y(input$rows))
}

test_that("a systematic stage below an empty parent gets SD1 in frame order", {
  skip_if_not_installed("survey")
  s <- empty_parent_sample(function(d) {
    draw(d, n = 3, method = "systematic", on_empty = "silent")
  })
  d <- as.data.frame(s)
  # Rung 1: the two-stage form with SD1 within each PSU in frame order.
  # The empty PSU has a total of zero and no stage-2 term.
  N <- 4
  n <- 3
  pi2 <- 3 / 6
  d <- d[order(d$id), ]
  t <- c(tapply(d$y / pi2, d$psu, sum), 0)
  v <- tapply(d$y / pi2, d$psu, function(z) 3 / 4 * (1 - pi2) * sum(diff(z)^2))
  hand <- N^2 * (1 - n / N) * stats::var(t) / n + (N / n) * sum(v)
  y <- function(rows) ifelse(is.na(rows$y), 0, rows$y)
  expect_equal(empty_parent_variance(s, y, "sd1", "approximate"), hand)
  svy <- suppressWarnings(
    as_svrepdesign(
      s,
      type = "fay_gen_rep",
      variance_options = list(systematic = "sd1")
    ),
    classes = "samplyr_warning_systematic_variance"
  )
  expect_equal(
    unname(stats::vcov(survey::svytotal(~y, svy, na.rm = TRUE))[1]),
    hand
  )
  replayed <- suppressMessages(replay_design(
    s,
    unname(empty_parent_frames())
  ))
  expect_equal(empty_parent_variance(replayed, y, "sd1", "approximate"), hand)
})

test_that("an element stage with repeated hits below an empty parent is traced", {
  s <- empty_parent_sample(function(d) {
    draw(d, n = 4, method = "pps_chromy", mos = size, on_empty = "silent")
  })
  d <- as.data.frame(s)
  # Rung 1: the approximate form treats each unit with an extra hit as a
  # draw with replacement of value y / E, E the unit's expected hits.
  N <- 4
  n <- 3
  t <- c(tapply(d$y / (4 * d$size / 18), d$psu, sum), 0)
  v <- vapply(
    split(d, d$psu),
    function(g) {
      u <- g[!duplicated(g$id), ]
      e <- 4 * u$size / 18
      hits <- as.integer(table(g$id)[as.character(u$id)])
      z <- (u$y / e)[hits > floor(e)]
      length(z) / (length(z) - 1) * sum((z - mean(z))^2)
    },
    0
  )
  hand <- N^2 * (1 - n / N) * stats::var(t) / n + (N / n) * sum(v)
  y <- function(rows) ifelse(is.na(rows$y), 0, rows$y)
  expect_equal(empty_parent_variance(s, y, "approximate", "approximate"), hand)
})

test_that("every form below an empty parent adds the PSUs' own terms", {
  # Oracle: the SRSWOR stage-1 term on the PSU totals, the empty PSU at zero,
  # plus each PSU's stage-2 term, read with y kept in that PSU only.
  draws <- list(
    systematic = function(d) {
      draw(d, n = 3, method = "systematic", on_empty = "silent")
    },
    pps_systematic = function(d) {
      draw(d, n = 4, method = "pps_systematic", mos = size, on_empty = "silent")
    },
    pps_chromy = function(d) {
      draw(d, n = 4, method = "pps_chromy", mos = size, on_empty = "silent")
    },
    pps_systematic_mr = function(d) {
      draw(
        d,
        n = 4,
        method = "pps_systematic_mr",
        mos = size,
        on_empty = "silent"
      )
    },
    cube_wr = function(d) {
      draw(d, n = 4, method = "cube_wr", mos = size, on_empty = "silent")
    }
  )
  cases <- list(
    list("systematic", "sd1", "approximate"),
    list("systematic", "sd2", "approximate"),
    list("pps_systematic", "sd1", "approximate"),
    list("pps_chromy", "approximate", "approximate"),
    list("pps_chromy", "approximate", "brewer"),
    list("pps_chromy", "approximate", "syg"),
    list("pps_systematic_mr", "approximate", "approximate"),
    list("cube_wr", "approximate", "approximate")
  )
  N <- 4
  n <- 3
  seen <- character(0)
  for (case in cases) {
    info <- paste(unlist(case), collapse = "/")
    s <- empty_parent_sample(draws[[case[[1]]]], frame_digest = "full")
    V <- function(keep) {
      empty_parent_variance(
        s,
        function(rows) ifelse(rows$psu %in% keep & !is.na(rows$y), rows$y, 0),
        case[[2]],
        case[[3]]
      )
    }
    stage1 <- function(t) N^2 * (1 - n / N) * stats::var(t) / n
    d <- as.data.frame(s)
    psus <- unique(d$psu)
    t <- tapply(d$.weight * d$y * n / N, d$psu, sum)[as.character(psus)]
    own <- vapply(
      psus,
      function(p) V(p) - stage1(c(t[as.character(p)], 0, 0)),
      0
    )
    expect_equal(V(psus), stage1(c(t, 0)) + sum(own), info = info)
    expect_true(all(own >= 0), info = info)
    seen <- c(seen, info)
  }
  expect_identical(
    seen,
    c(
      "systematic/sd1/approximate",
      "systematic/sd2/approximate",
      "pps_systematic/sd1/approximate",
      "pps_chromy/approximate/approximate",
      "pps_chromy/approximate/brewer",
      "pps_chromy/approximate/syg",
      "pps_systematic_mr/approximate/approximate",
      "cube_wr/approximate/approximate"
    )
  )
})
