## Balanced and spatial stages under the generalized replicates

balanced_frame <- function() {
  withr::with_seed(3, {
    n <- 400
    frame <- data.frame(
      id = seq_len(n),
      region = rep(c("a", "b", "c", "d"), each = 100),
      size = stats::rgamma(n, 3, 1),
      lon = stats::runif(n),
      lat = stats::runif(n)
    )
    frame$x1 <- frame$size * stats::runif(n, 0.6, 1.4)
    frame$x2 <- stats::rnorm(n, 10, 3)
    frame$y <- 3 * frame$x1 + 20 * frame$lon + stats::rnorm(n)
    frame
  })
}

## The replicate variance of the total of y, exact for the form.
exact_variance <- function(s, ...) {
  rep <- as_svrepdesign(
    s,
    type = "gen_boot",
    variance_options = list(exact_vcov = TRUE, ...)
  )
  as.numeric(stats::vcov(survey::svytotal(~y, rep)))
}

## The local mean estimator from distances computed here, with the k
## nearest other units and every unit tied with the k-th.
local_mean_by_hand <- function(z, coords, k) {
  d <- as.matrix(stats::dist(coords))
  sum(vapply(
    seq_along(z),
    function(i) {
      others <- d[i, -i]
      group <- c(i, seq_along(z)[-i][others <= sort(others)[k]])
      m <- length(group)
      m / (m - 1) * (z[i] - mean(z[group]))^2
    },
    0
  ))
}

brewer_by_hand <- function(z, p) {
  n <- length(z)
  n / (n - 1) * sum((1 - p) * (z - mean(z))^2)
}

## Deville-Tille as weighted least squares residuals.
deville_tille_by_hand <- function(z, p, a) {
  n <- length(z)
  c_k <- (1 - p) * n / (n - ncol(a))
  sum(c_k * stats::lm.wfit(a, z, c_k)$residuals^2)
}

test_that("a spatial stage uses the local mean form on its coordinates", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  checked <- character(0)
  for (method in c("lpm2", "scps")) {
    s <- sampling_design() |>
      draw(n = 40, method = method, mos = size, spread = c(lon, lat)) |>
      execute(frame, seed = 1)
    z <- s$y * s$.weight
    coords <- cbind(s$lon, s$lat)
    expect_equal(
      exact_variance(s),
      local_mean_by_hand(z, coords, 3),
      info = method
    )
    expect_equal(
      exact_variance(s, neighbors = 1),
      local_mean_by_hand(z, coords, 1),
      info = method
    )
    # The rows' order is not the form's.
    shuffled <- s[withr::with_seed(5, sample(nrow(s))), ]
    expect_equal(exact_variance(shuffled), exact_variance(s), info = method)
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("lpm2", "scps"))
})

test_that("a stratified spatial stage has one block per stratum", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "lpm2", spread = c(lon, lat)) |>
    execute(balanced_frame(), seed = 2)
  z <- s$y * s$.weight
  expected <- sum(vapply(
    split(seq_len(nrow(s)), s$region),
    function(i) {
      local_mean_by_hand(z[i], cbind(s$lon, s$lat)[i, ], 3)
    },
    0
  ))
  expect_equal(exact_variance(s), expected)
})

test_that("a pool smaller than its neighborhoods uses the units it has", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 2, method = "lpm2", spread = c(lon, lat)) |>
    execute(balanced_frame(), seed = 2)
  z <- s$y * s$.weight
  # Two units are each other's only neighbor: 2 (z_1 - z_2)^2 / 2 each.
  expected <- sum(vapply(split(z, s$region), function(v) (v[1] - v[2])^2, 0))
  expect_equal(exact_variance(s), expected)
})

test_that("a spatial stage within primary units has one block per unit", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- transform(balanced_frame(), psu = rep(1:20, each = 20))
  s <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6) |>
    add_stage() |>
    draw(n = 5, method = "lpm2", spread = c(lon, lat)) |>
    execute(frame, seed = 4)
  # Oracle: the two-stage estimator, N^2 (1 - f) s^2 / n on the estimated
  # unit totals plus N / n times each unit's local mean on y / pi_2.
  z2 <- s$y * s$.weight_2
  units <- split(seq_len(nrow(s)), s$psu)
  totals <- vapply(units, function(i) sum(z2[i]), 0)
  within <- vapply(
    units,
    function(i) local_mean_by_hand(z2[i], cbind(s$lon, s$lat)[i, ], 3),
    0
  )
  expected <- 20^2 *
    (1 - 6 / 20) *
    stats::var(totals) /
    6 +
    20 / 6 * sum(within)
  expect_equal(exact_variance(s), expected)
})

# Oracle: the Hidiroglou-Rao estimator by hand. The local mean form of
# phase 1 is z' A z with A vanishing on constants, so its phase-1 term is
# -1/2 sum over pairs of s2 of A_kl (z_k - z_l)^2 / q_kl, and phase 2 adds
# Sen-Yates-Grundy for SRSWOR.
test_that("a spatial first phase enters the two-phase form on pairs", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  s1 <- sampling_design() |>
    draw(n = 40, method = "lpm2", spread = c(lon, lat)) |>
    execute(frame, seed = 1)
  s2 <- execute(sampling_design() |> draw(n = 16), s1, seed = 2)
  coords <- cbind(s1$lon, s1$lat)
  d <- as.matrix(stats::dist(coords))
  n1 <- nrow(s1)
  a <- matrix(0, n1, n1)
  for (i in seq_len(n1)) {
    others <- d[i, -i]
    group <- c(i, seq_len(n1)[-i][others <= sort(others)[3]])
    m <- length(group)
    v <- -replace(numeric(n1), group, 1 / m)
    v[i] <- v[i] + 1
    a <- a + m / (m - 1) * tcrossprod(v)
  }
  z1 <- s1$y * s1$.weight
  stopifnot(isTRUE(all.equal(
    drop(crossprod(z1, a %*% z1)),
    local_mean_by_hand(z1, coords, 3)
  )))
  k <- match(s2$id, s1$id)
  q <- 16 / 40
  q2 <- 16 * 15 / (40 * 39)
  z <- z1[k]
  pairs <- utils::combn(length(k), 2)
  phase1 <- sum(
    -a[cbind(k[pairs[1, ]], k[pairs[2, ]])] *
      (z[pairs[1, ]] - z[pairs[2, ]])^2 /
      q2
  )
  phase2 <- sum((q^2 - q2) / q2 * (z[pairs[1, ]] / q - z[pairs[2, ]] / q)^2)
  expect_equal(exact_variance(s2), phase1 + phase2)
})

test_that("a cube stage keeps Brewer's approximation unless asked", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(balanced_frame(), seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  expect_equal(exact_variance(s), brewer_by_hand(z, p))
  expect_equal(
    exact_variance(s, balanced = "approximate"),
    brewer_by_hand(z, p)
  )
  expect_equal(
    exact_variance(s, balanced = "deville_tille"),
    deville_tille_by_hand(z, p, cbind(1, s$x1 / p, s$x2 / p))
  )
})

test_that("a cube balanced on its size alone is Deville's approximation", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size) |>
    execute(balanced_frame(), seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  c_k <- (1 - p) * 40 / 39
  expect_equal(
    exact_variance(s, balanced = "deville_tille"),
    sum(c_k * (z - sum(c_k * z) / sum(c_k))^2)
  )
})

test_that("a stratified cube is one block with a size column per stratum", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "cube", aux = c(x1, x2)) |>
    execute(balanced_frame(), seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  strata <- stats::model.matrix(~ region - 1, as.data.frame(s))
  # Six constraints for the forty units, four of them the stratum sizes.
  expect_equal(
    exact_variance(s, balanced = "deville_tille"),
    deville_tille_by_hand(z, p, cbind(strata, s$x1 / p, s$x2 / p))
  )
  expect_equal(
    exact_variance(s),
    sum(vapply(
      split(seq_len(nrow(s)), s$region),
      function(i) {
        brewer_by_hand(z[i], p[i])
      },
      0
    ))
  )
})

test_that("a bounded cube takes the cube's forms, its bound categories as balancing columns", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  frame$zone <- rep(c("north", "south", "east"), length.out = nrow(frame))
  # The categories' indicators sum to the size column, so the rank is
  # counted and not the columns.
  by_hand <- function(z, p, a) {
    n <- length(z)
    q <- qr(sqrt(1 - p) * a)$rank
    c_k <- (1 - p) * n / (n - q)
    sum(c_k * stats::lm.wfit(a, z, c_k)$residuals^2)
  }
  indicators <- function(x) outer(as.character(x), unique(x), "==") + 0
  s <- sampling_design() |>
    draw(
      n = 40,
      method = "cube",
      mos = size,
      aux = c(x1, bound(region), bound(zone))
    ) |>
    execute(frame, seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  a <- cbind(1, s$x1 / p, indicators(s$region), indicators(s$zone))
  expect_identical(qr(sqrt(1 - p) * a)$rank, 7L)
  expect_equal(exact_variance(s, balanced = "deville_tille"), by_hand(z, p, a))
  # The bounds change the estimate, and the default ignores them.
  expect_false(isTRUE(all.equal(by_hand(z, p, a), by_hand(z, p, a[, 1:2]))))
  expect_equal(exact_variance(s), brewer_by_hand(z, p))
  # Bounds alone, and within strata.
  alone <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "cube", aux = c(bound(zone))) |>
    execute(frame, seed = 2)
  p <- 1 / alone$.weight
  z <- alone$y * alone$.weight
  expect_equal(
    exact_variance(alone, balanced = "deville_tille"),
    by_hand(z, p, cbind(indicators(alone$region), indicators(alone$zone)))
  )
  # The form uses the bound variables from the rows.
  expect_error(
    exact_variance(dplyr::select(s, -zone), balanced = "deville_tille"),
    class = "samplyr_error_variance_columns_missing"
  )
  expect_equal(exact_variance(dplyr::select(s, -zone)), exact_variance(s))
  report <- variance_estimators(s)
  expect_identical(
    report$status[report$estimator == "Generalized bootstrap"],
    "approximate"
  )
})

test_that("a balanced first stage composes with the stage below it", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  households <- withr::with_seed(
    8,
    data.frame(
      id = rep(frame$id, each = 6),
      hh = seq_len(6 * nrow(frame)),
      x1 = rep(frame$x1, each = 6),
      size = rep(frame$size, each = 6),
      y = stats::rnorm(6 * nrow(frame), rep(frame$y, each = 6), 2)
    )
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 20, method = "cube", mos = size, aux = c(x1)) |>
    add_stage() |>
    draw(n = 3) |>
    execute(households, seed = 4)
  d <- as.data.frame(s)
  p1 <- 1 / d$.weight_1
  first <- !duplicated(d$id)
  totals <- as.numeric(rowsum(d$.weight * d$y, d$id, reorder = FALSE))
  # The stage was balanced on each cluster's sum of x1 over its six
  # households, which the frame gives.
  sums <- tapply(households$x1, households$id, sum)[as.character(d$id[first])]
  between <- deville_tille_by_hand(
    totals,
    p1[first],
    cbind(1, as.numeric(sums) / p1[first])
  )
  # Within each cluster, SRS of 3 of 6 on the final scale, times pi_i.
  within <- sum(vapply(
    split(seq_len(nrow(d)), d$id),
    function(i) {
      u <- d$.weight[i] * d$y[i]
      p1[i][1] * (1 - 3 / 6) * 3 / 2 * sum((u - mean(u))^2)
    },
    0
  ))
  expect_equal(
    exact_variance(s, balanced = "deville_tille", frame = households),
    between + within
  )
  # Without the frame the clusters' sums are unknown, and the form that
  # needs them is an error. The default form uses none.
  expect_error(
    exact_variance(s, balanced = "deville_tille"),
    regexp = "cluster sums",
    class = "samplyr_error_variance_columns_missing"
  )
  expect_no_error(exact_variance(s))
})

test_that("clusters of unequal size take their own sums, not a row's value", {
  skip_if_slow()
  skip_if_not_installed("survey")
  households <- withr::with_seed(3, {
    sizes <- sample(2:9, 80, TRUE)
    out <- data.frame(
      id = rep(1:80, sizes),
      x1 = stats::rgamma(sum(sizes), 3, 1)
    )
    out$y <- 5 * out$x1 + stats::rnorm(nrow(out))
    out
  })
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 20, method = "cube", aux = c(x1)) |>
    add_stage() |>
    draw(n = 2) |>
    execute(households, seed = 4)
  d <- as.data.frame(s)
  first <- !duplicated(d$id)
  p1 <- 1 / d$.weight_1
  sums <- as.numeric(tapply(households$x1, households$id, sum)[
    as.character(d$id[first])
  ])
  # A row's own value is not the cluster's sum here.
  expect_gt(max(abs(sums - d$x1[first])), 1)
  totals <- as.numeric(rowsum(d$.weight * d$y, d$id, reorder = FALSE))
  between <- deville_tille_by_hand(
    totals,
    p1[first],
    cbind(1, sums / p1[first])
  )
  from_rows <- deville_tille_by_hand(
    totals,
    p1[first],
    cbind(1, d$x1[first] / p1[first])
  )
  within <- sum(vapply(
    split(seq_len(nrow(d)), d$id),
    function(i) {
      u <- d$.weight[i] * d$y[i]
      m <- nrow(households[households$id == d$id[i][1], ])
      p1[i][1] * (1 - 2 / m) * 2 * sum((u - mean(u))^2)
    },
    0
  ))
  got <- exact_variance(s, balanced = "deville_tille", frame = households)
  expect_equal(got, between + within)
  expect_false(isTRUE(all.equal(got, from_rows + within)))
  # A frame without the clusters' column is not the frame of the draw, and
  # cannot give the sums without a digest.
  expect_error(
    exact_variance(
      s,
      balanced = "deville_tille",
      frame = households[c("x1", "y")]
    ),
    class = "samplyr_error_variance_frame_mismatch"
  )
  unrecorded <- sampling_design() |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 20, method = "cube", aux = c(x1)) |>
    add_stage() |>
    draw(n = 2) |>
    execute(households, seed = 4, frame_digest = "none")
  expect_error(
    suppressWarnings(
      exact_variance(
        unrecorded,
        balanced = "deville_tille",
        frame = households[c("x1", "y")]
      ),
      classes = "samplyr_warning_variance_frame_unverified"
    ),
    class = "samplyr_error_variance_columns_missing"
  )
})

## The landing phase

## The covariance of the balancing totals over redraws of the design,
## from the columns built here.
landing_covariance <- function(design, frame, columns, draws, seed = 1) {
  redraws <- as.data.frame(execute(
    design,
    frame,
    seed = seed,
    reps = draws,
    frame_digest = "none"
  ))
  stats::cov(rowsum(columns(redraws), redraws$.replicate))
}

## Deville-Tille plus b' V b, with the rank counted.
landing_by_hand <- function(z, p, a, v) {
  n <- length(z)
  decomposition <- qr(sqrt(1 - p) * a)
  kept <- decomposition$pivot[seq_len(decomposition$rank)]
  c_k <- (1 - p) * n / (n - decomposition$rank)
  fit <- stats::lm.wfit(a[, kept, drop = FALSE], z, c_k)
  sum(c_k * fit$residuals^2) +
    drop(fit$coefficients %*% v[kept, kept] %*% fit$coefficients)
}

test_that("the landing form adds the variance of the fitted part over redraws", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  design <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1, x2))
  s <- execute(design, frame, seed = 1)
  columns <- function(d) cbind(1, d$x1 * d$.weight, d$x2 * d$.weight)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  v <- landing_covariance(design, frame, columns, 200)
  want <- landing_by_hand(z, p, columns(as.data.frame(s)), v)
  got <- exact_variance(
    s,
    balanced = "landing",
    frame = frame,
    landing_draws = 200
  )
  expect_equal(got, want)
  expect_gt(got, exact_variance(s, balanced = "deville_tille"))
  # The same redraws give the same form, and Fay's replication uses it.
  expect_equal(
    exact_variance(s, balanced = "landing", frame = frame, landing_draws = 200),
    got
  )
  fay <- as_svrepdesign(
    s,
    type = "fay_gen_rep",
    variance_options = list(
      balanced = "landing",
      frame = frame,
      landing_draws = 200
    )
  )
  expect_equal(as.numeric(stats::vcov(survey::svytotal(~y, fay))), want)
  # Other redraws give another matrix.
  expect_false(isTRUE(all.equal(
    exact_variance(
      s,
      balanced = "landing",
      frame = frame,
      landing_draws = 200,
      seed = 7
    ),
    got
  )))
  expect_false(isTRUE(all.equal(
    exact_variance(s, balanced = "landing", frame = frame, landing_draws = 150),
    got
  )))
})

test_that("a cube balanced on its size alone has no landing variance", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size) |>
    execute(frame, seed = 1)
  expect_equal(
    exact_variance(s, balanced = "landing", frame = frame, landing_draws = 50),
    exact_variance(s, balanced = "deville_tille")
  )
})

test_that("the landing form follows strata, bounds and clusters", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  frame$zone <- rep(c("north", "south", "east"), length.out = nrow(frame))
  indicators <- function(x, levels) outer(as.character(x), levels, "==") + 0
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "cube", aux = c(x1, bound(zone)))
  s <- execute(design, frame, seed = 2)
  regions <- unique(s$region)
  zones <- unique(s$zone)
  columns <- function(d) {
    cbind(
      indicators(d$region, regions),
      d$x1 * d$.weight,
      indicators(d$zone, zones)
    )
  }
  v <- landing_covariance(design, frame, columns, 150)
  want <- landing_by_hand(
    s$y * s$.weight,
    1 / s$.weight,
    columns(as.data.frame(s)),
    v
  )
  expect_equal(
    exact_variance(s, balanced = "landing", frame = frame, landing_draws = 150),
    want
  )
  # A first stage of clusters, with the stage below it.
  households <- withr::with_seed(3, {
    sizes <- sample(2:9, 80, TRUE)
    out <- data.frame(
      id = rep(1:80, sizes),
      x1 = stats::rgamma(sum(sizes), 3, 1)
    )
    out$y <- 5 * out$x1 + stats::rnorm(nrow(out))
    out
  })
  staged <- sampling_design() |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 20, method = "cube", aux = c(x1)) |>
    add_stage() |>
    draw(n = 2)
  s <- execute(staged, households, seed = 4)
  d <- as.data.frame(s)
  first <- !duplicated(d$id)
  p1 <- 1 / d$.weight_1
  sums <- tapply(households$x1, households$id, sum)
  cluster_columns <- function(ids, weight) {
    cbind(1, as.numeric(sums[as.character(ids)]) * weight)
  }
  redraws <- as.data.frame(execute(
    staged,
    households,
    stages = 1,
    seed = 1,
    reps = 150,
    frame_digest = "none"
  ))
  one <- !duplicated(redraws[c(".replicate", "id")])
  v <- stats::cov(rowsum(
    cluster_columns(redraws$id[one], redraws$.weight_1[one]),
    redraws$.replicate[one]
  ))
  totals <- as.numeric(rowsum(d$.weight * d$y, d$id, reorder = FALSE))
  between <- landing_by_hand(
    totals,
    p1[first],
    cluster_columns(d$id[first], d$.weight_1[first]),
    v
  )
  within <- exact_variance(s, balanced = "deville_tille", frame = households) -
    deville_tille_by_hand(
      totals,
      p1[first],
      cluster_columns(d$id[first], d$.weight_1[first])
    )
  expect_equal(
    exact_variance(
      s,
      balanced = "landing",
      frame = households,
      landing_draws = 150
    ),
    between + within
  )
})

test_that("the landing form keeps the independent columns, wherever they stand", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # Balancing on the size measure itself repeats the size column, so the
  # second column is dropped and the third kept.
  frame <- balanced_frame()
  frame$size_again <- frame$size
  design <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(size_again, x1))
  s <- execute(design, frame, seed = 1)
  columns <- function(d) cbind(1, d$x1 * d$.weight)
  v <- landing_covariance(design, frame, columns, 150)
  want <- landing_by_hand(
    s$y * s$.weight,
    1 / s$.weight,
    columns(as.data.frame(s)),
    v
  )
  expect_equal(
    exact_variance(s, balanced = "landing", frame = frame, landing_draws = 150),
    want
  )
})

test_that("the landing form is an error where no redraw gives it", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  cube <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1))
  s <- execute(cube, frame, seed = 1)
  export <- function(x, ...) {
    as_svrepdesign(x, type = "gen_boot", variance_options = list(...))
  }
  expect_error(
    export(s, balanced = "landing"),
    regexp = "frame",
    class = "samplyr_error_variance_options"
  )
  expect_error(
    export(s, balanced = "landing", frame = "frame"),
    class = "samplyr_error_variance_options"
  )
  expect_error(
    export(s, balanced = "landing", frame = frame, landing_draws = 1),
    class = "samplyr_error_variance_options"
  )
  # A frame the design cannot be drawn on is an error as another frame, and
  # as a failed redraw when the sample has no digest to compare it with.
  expect_error(
    export(s, balanced = "landing", frame = frame["id"]),
    class = "samplyr_error_variance_frame_mismatch"
  )
  unrecorded <- execute(cube, frame, seed = 1, frame_digest = "none")
  expect_error(
    suppressWarnings(
      export(
        unrecorded,
        balanced = "landing",
        frame = frame["id"]
      ),
      classes = "samplyr_warning_variance_frame_unverified"
    ),
    class = "samplyr_error_variance_method_unsupported"
  )
  # A cube below the first stage.
  households <- data.frame(
    id = rep(frame$id, each = 6),
    x1 = rep(frame$x1, each = 6),
    y = rep(frame$y, each = 6)
  )
  below <- sampling_design() |>
    add_stage() |>
    cluster_by(id) |>
    draw(n = 20) |>
    add_stage() |>
    draw(n = 3, method = "cube", aux = c(x1)) |>
    execute(households, seed = 4)
  expect_error(
    export(below, balanced = "landing", frame = households),
    class = "samplyr_error_variance_method_unsupported"
  )
  # A second phase of a cube first phase.
  phase2 <- sampling_design() |> draw(n = 20) |> execute(s, seed = 2)
  expect_error(
    export(phase2, balanced = "landing", frame = frame),
    class = "samplyr_error_variance_method_unsupported"
  )
})

## The frame of the options against the frame of the draw

## Oracle: the frame of the draw is known here, and each altered copy
## differs from it in one stated way. A cube_wr stage of clusters was not
## compared, and another frame changed its variance without an error.
test_that("a frame that is not the frame of the draw is refused", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  households <- data.frame(
    id = rep(frame$id, each = 3),
    x1 = rep(frame$x1, each = 3) * rep(c(0.5, 1, 1.5), nrow(frame)),
    size = rep(frame$size, each = 3)
  )
  households$y <- 2 * households$x1 + households$id %% 7
  altered <- function(f, aux) {
    list(
      aux_rescaled = replace(f, aux, list(100 * f[[aux]])),
      size_reversed = replace(f, "size", list(rev(f$size))),
      rows_permuted = f[rev(seq_len(nrow(f))), ],
      rows_dropped = f[seq_len(nrow(f) - 5L), ],
      aux_as_integer = replace(f, aux, list(as.integer(round(f[[aux]]))))
    )
  }
  cases <- list(
    landing = list(
      design = sampling_design() |>
        draw(n = 40, method = "cube", mos = size, aux = c(x1)),
      frame = frame,
      form = "landing"
    ),
    cluster_sums = list(
      design = sampling_design() |>
        cluster_by(id) |>
        draw(n = 40, method = "cube", mos = size, aux = c(x1)),
      frame = households,
      form = "deville_tille"
    ),
    cluster_sums_wr = list(
      design = sampling_design() |>
        cluster_by(id) |>
        draw(n = 40, method = "cube_wr", mos = size, aux = c(x1)),
      frame = households,
      form = "deville_tille"
    )
  )
  checked <- character(0)
  for (name in names(cases)) {
    case <- cases[[name]]
    variance <- function(s, f) {
      exact_variance(s, balanced = case$form, frame = f, landing_draws = 20)
    }
    for (level in c("summary", "full")) {
      s <- execute(case$design, case$frame, seed = 1, frame_digest = level)
      reference <- variance(s, case$frame)
      # The same frame under another class is the same frame.
      expect_equal(variance(s, tibble::as_tibble(case$frame)), reference)
      expect_gt(reference, 1)
      copies <- altered(case$frame, "x1")
      for (change in names(copies)) {
        expect_error(
          variance(s, copies[[change]]),
          class = "samplyr_error_variance_frame_mismatch",
          label = paste(name, level, change)
        )
        checked <- c(checked, paste(name, level, change))
      }
    }
    # Without a digest the frame cannot be compared, which is said.
    unrecorded <- execute(
      case$design,
      case$frame,
      seed = 1,
      frame_digest = "none"
    )
    expect_warning(
      variance(unrecorded, case$frame),
      class = "samplyr_warning_variance_frame_unverified"
    )
  }
  expect_setequal(
    checked,
    as.vector(outer(
      as.vector(outer(names(cases), c("summary", "full"), paste)),
      c(
        "aux_rescaled",
        "size_reversed",
        "rows_permuted",
        "rows_dropped",
        "aux_as_integer"
      ),
      paste
    ))
  )
  # A frame that no stage uses is not compared.
  s <- execute(cases$landing$design, frame, seed = 1)
  expect_equal(exact_variance(s, frame = frame[1:5, ]), exact_variance(s))
})

test_that("the forms stop with an error on what they cannot use", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  cube <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(frame, seed = 1)
  expect_error(
    exact_variance(dplyr::select(cube, -x2), balanced = "deville_tille"),
    class = "samplyr_error_variance_columns_missing"
  )
  # Brewer's approximation reads no balancing value.
  expect_equal(exact_variance(dplyr::select(cube, -x2)), exact_variance(cube))
  spatial <- sampling_design() |>
    draw(n = 40, method = "lpm2", spread = c(lon, lat)) |>
    execute(frame, seed = 1)
  expect_error(
    exact_variance(dplyr::select(spatial, -lat)),
    class = "samplyr_error_variance_columns_missing"
  )
  expect_snapshot(exact_variance(dplyr::select(spatial, -lat)), error = TRUE)
  # Three units for the size and two balancing variables.
  few <- sampling_design() |>
    draw(n = 3, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(frame, seed = 1)
  expect_error(
    exact_variance(few, balanced = "deville_tille"),
    class = "samplyr_error_variance_balanced_rank"
  )
  # One unit in a stratum of a block over several strata.
  single <- suppressMessages(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = c(a = 1, b = 5, c = 5, d = 5), method = "cube", aux = c(x1)) |>
      execute(frame, seed = 1),
    classes = "samplyr_message_singleton_pool"
  )
  expect_error(
    exact_variance(single, balanced = "deville_tille"),
    class = "samplyr_error_variance_singleton"
  )
})

test_that("the new options are checked and kept from the other types", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1)) |>
    execute(balanced_frame(), seed = 1)
  for (bad in list(
    list(balanced = "exact"),
    list(balanced = NA),
    list(neighbors = 0),
    list(neighbors = 2.5),
    list(neighbors = c(2, 3)),
    list(neighbors = "3")
  )) {
    expect_error(
      as_svrepdesign(s, type = "fay_gen_rep", variance_options = bad),
      class = "samplyr_error_variance_options",
      info = names(bad)
    )
  }
  expect_no_error(as_svrepdesign(
    s,
    type = "fay_gen_rep",
    variance_options = list(balanced = "deville_tille", neighbors = 2)
  ))
})

## A spatial or balanced second phase

test_that("a spatial or balanced second phase adds its own form to the first phase's", {
  skip_if_slow()
  skip_if_not_installed("survey")
  sondage::register_method(
    "phase2_spat",
    "balanced",
    sample_fn = function(pik, spread = NULL, ...) {
      sondage::balanced_wor(pik, spread = spread, method = "lpm2")$sample
    },
    supports_aux = FALSE,
    supports_spread = TRUE,
    variance_family = "spatial",
    probabilities = "exact"
  )
  withr::defer(sondage::unregister_method("phase2_spat"))
  frame <- balanced_frame()
  phase1 <- execute(sampling_design() |> draw(n = 120), frame, seed = 1)
  w1 <- (1 - 120 / 400) / (120 - 1)
  q <- 30 / 120
  cases <- list(
    lpm2 = list(
      sampling_design() |> draw(n = 30, method = "lpm2", spread = c(lon, lat)),
      "approximate"
    ),
    registered = list(
      sampling_design() |>
        draw(n = 30, method = "balanced_phase2_spat", spread = c(lon, lat)),
      "approximate"
    ),
    cube = list(
      sampling_design() |> draw(n = 30, method = "cube", aux = c(x1)),
      "approximate"
    ),
    cube_dt = list(
      sampling_design() |> draw(n = 30, method = "cube", aux = c(x1)),
      "deville_tille"
    )
  )
  for (case in names(cases)) {
    s2 <- execute(cases[[case]][[1]], phase1, seed = 2)
    z <- s2$y * 400 / 120
    u <- z / q
    # Oracle (rung 1): the phase-1 SRS term on pairs of second-phase rows,
    # read as independent (q_kl = q^2), plus phase 2's own form on u.
    pairs <- utils::combn(nrow(s2), 2)
    phase1_term <- sum(w1 * (z[pairs[1, ]] - z[pairs[2, ]])^2 / q^2)
    own <- switch(
      case,
      lpm2 = ,
      registered = local_mean_by_hand(u, cbind(s2$lon, s2$lat), 3),
      cube = brewer_by_hand(u, rep(q, nrow(s2))),
      cube_dt = deville_tille_by_hand(u, rep(q, nrow(s2)), cbind(1, s2$x1))
    )
    balanced <- if (case == "cube_dt") "deville_tille" else "approximate"
    expect_equal(
      exact_variance(s2, balanced = balanced),
      phase1_term + own,
      info = case
    )
    for (report in list(
      variance_estimators(s2),
      variance_estimators(cases[[case]][[1]], phase1)
    )) {
      row <- report$call == 'as_svrepdesign(x, type = "fay_gen_rep")'
      expect_identical(report$status[row], "approximate", info = case)
      expect_true(
        any(grepl("as drawn independently", unlist(report$note[row]))),
        info = case
      )
    }
  }
  # A bounded cube keeps no two-phase form.
  frame$band <- cut(frame$x2, 3)
  phase1 <- execute(sampling_design() |> draw(n = 120), frame, seed = 1)
  bounded <- sampling_design() |>
    draw(n = 30, method = "cube", aux = c(bound(band)))
  s2 <- execute(bounded, phase1, seed = 2)
  expect_error(
    as_svrepdesign(s2, type = "fay_gen_rep"),
    class = "samplyr_error_genrep_unsupported"
  )
  report <- variance_estimators(s2)
  expect_identical(
    report$status[report$call == 'as_svrepdesign(x, type = "fay_gen_rep")'],
    "unsupported"
  )
})

## Under balanced = "deville_tille", a clustered cube stage reads its
## cluster sums on a frame. The two-phase and occasion forms passed no frame
## to the input of either phase, and the export stopped on missing columns
## for a cube at phase 1, at phase 2 or in the master of an occasion.
test_that("a clustered cube of a two-phase sample reads its cluster sums", {
  skip_if_not_installed("survey")
  pop <- data.frame(psu = rep(1:40, each = 5), id = 1:200)
  pop$x <- (pop$id * 7) %% 9 + 1
  pop$y <- pop$x * 2 + (pop$id %% 5) / 2
  variance <- function(s, ...) {
    d <- as_svrepdesign(
      s,
      type = "gen_boot",
      variance_options = list(exact_vcov = TRUE, ...)
    )
    as.numeric(stats::vcov(survey::svytotal(~y, d)))
  }
  quiet <- function(expr) suppressWarnings(suppressMessages(expr))
  cube <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 12, method = "cube", aux = x)
  # Oracle: a phase 1 that takes every cluster has no variance, so the
  # two-phase form is the form of the cube drawn on the phase-1 rows.
  p1 <- execute(sampling_design() |> cluster_by(psu) |> draw(n = 40), pop)
  rows1 <- as.data.frame(p1)[names(pop)]
  p2 <- quiet(execute(cube, p1, seed = 2))
  alone <- quiet(execute(cube, rows1, seed = 2))
  expect_identical(sort(unique(p2$psu)), sort(unique(alone$psu)))
  expect_equal(
    quiet(variance(p2, balanced = "deville_tille")),
    quiet(variance(alone, balanced = "deville_tille", frame = rows1))
  )
  # Oracle: a phase 2 that takes every unit adds no variance.
  c1 <- quiet(execute(cube, pop, seed = 3))
  all_rows <- sampling_design() |> draw(frac = 1, method = "bernoulli")
  c2 <- quiet(execute(all_rows, c1, seed = 4))
  expect_identical(nrow(c2), nrow(c1))
  expect_equal(
    quiet(variance(c2, balanced = "deville_tille", frame = pop)),
    quiet(variance(c1, balanced = "deville_tille", frame = pop))
  )
  # The frame of phase 1 is compared with the frame of its draw.
  wrong <- pop
  wrong$x <- rev(wrong$x)
  expect_error(
    quiet(variance(c2, balanced = "deville_tille", frame = wrong)),
    class = "samplyr_error_variance_frame_mismatch"
  )
  # The master of an occasion.
  master <- quiet(execute(cube, pop, seed = 3, panels = subrounds(2)))
  occasion <- execute(master, period = 1, subround = 1)
  expect_gt(
    quiet(variance(occasion, balanced = "deville_tille", frame = pop)),
    0
  )
  expect_error(
    quiet(variance(occasion, balanced = "deville_tille", frame = wrong)),
    class = "samplyr_error_variance_frame_mismatch"
  )
})
