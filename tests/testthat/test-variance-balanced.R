## Balanced and spatial stages under the generalized replicates

balanced_frame <- function() {
  withr::with_seed(3, {
    n <- 400
    frame <- data.frame(
      id = seq_len(n), region = rep(c("a", "b", "c", "d"), each = 100),
      size = stats::rgamma(n, 3, 1), lon = stats::runif(n),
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
  rep <- as_svrepdesign(s, type = "gen_boot",
    variance_options = list(exact_vcov = TRUE, ...))
  as.numeric(stats::vcov(survey::svytotal(~y, rep)))
}

## The local mean estimator from distances computed here, with the k
## nearest other units and every unit tied with the k-th.
local_mean_by_hand <- function(z, coords, k) {
  d <- as.matrix(stats::dist(coords))
  sum(vapply(seq_along(z), function(i) {
    others <- d[i, -i]
    group <- c(i, seq_along(z)[-i][others <= sort(others)[k]])
    m <- length(group)
    m / (m - 1) * (z[i] - mean(z[group]))^2
  }, 0))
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

test_that("a spatial stage takes the local mean form on its coordinates", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  checked <- character(0)
  for (method in c("lpm2", "scps")) {
    s <- sampling_design() |>
      draw(n = 40, method = method, mos = size, spread = c(lon, lat)) |>
      execute(frame, seed = 1)
    z <- s$y * s$.weight
    coords <- cbind(s$lon, s$lat)
    expect_equal(exact_variance(s), local_mean_by_hand(z, coords, 3),
      info = method)
    expect_equal(exact_variance(s, neighbors = 1),
      local_mean_by_hand(z, coords, 1), info = method)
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
  expected <- sum(vapply(split(seq_len(nrow(s)), s$region), function(i) {
    local_mean_by_hand(z[i], cbind(s$lon, s$lat)[i, ], 3)
  }, 0))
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

test_that("a cube stage keeps Brewer's approximation unless asked", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(balanced_frame(), seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  expect_equal(exact_variance(s), brewer_by_hand(z, p))
  expect_equal(exact_variance(s, balanced = "approximate"),
    brewer_by_hand(z, p))
  expect_equal(exact_variance(s, balanced = "deville_tille"),
    deville_tille_by_hand(z, p, cbind(1, s$x1 / p, s$x2 / p)))
})

test_that("a cube balanced on its size alone is Deville's approximation", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size) |>
    execute(balanced_frame(), seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  c_k <- (1 - p) * 40 / 39
  expect_equal(exact_variance(s, balanced = "deville_tille"),
    sum(c_k * (z - sum(c_k * z) / sum(c_k))^2))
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
  expect_equal(exact_variance(s, balanced = "deville_tille"),
    deville_tille_by_hand(z, p, cbind(strata, s$x1 / p, s$x2 / p)))
  expect_equal(exact_variance(s),
    sum(vapply(split(seq_len(nrow(s)), s$region), function(i) {
      brewer_by_hand(z[i], p[i])
    }, 0)))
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
    draw(n = 40, method = "cube", mos = size,
         aux = c(x1, bound(region), bound(zone))) |>
    execute(frame, seed = 1)
  p <- 1 / s$.weight
  z <- s$y * s$.weight
  a <- cbind(1, s$x1 / p, indicators(s$region), indicators(s$zone))
  expect_identical(qr(sqrt(1 - p) * a)$rank, 7L)
  expect_equal(exact_variance(s, balanced = "deville_tille"),
    by_hand(z, p, a))
  # The bounds change the estimate, and the default ignores them.
  expect_false(isTRUE(all.equal(by_hand(z, p, a),
    by_hand(z, p, a[, 1:2]))))
  expect_equal(exact_variance(s), brewer_by_hand(z, p))
  # Bounds alone, and within strata.
  alone <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 10, method = "cube", aux = c(bound(zone))) |>
    execute(frame, seed = 2)
  p <- 1 / alone$.weight
  z <- alone$y * alone$.weight
  expect_equal(exact_variance(alone, balanced = "deville_tille"),
    by_hand(z, p, cbind(indicators(alone$region), indicators(alone$zone))))
  # The form reads the bound variables from the rows.
  expect_error(
    exact_variance(dplyr::select(s, -zone), balanced = "deville_tille"),
    class = "samplyr_error_variance_columns_missing")
  expect_equal(exact_variance(dplyr::select(s, -zone)), exact_variance(s))
  report <- variance_estimators(s)
  expect_identical(
    report$status[report$estimator == "Generalized bootstrap"],
    "approximate")
})

test_that("a balanced first stage composes with the stage below it", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  households <- withr::with_seed(8, data.frame(
    id = rep(frame$id, each = 6), hh = seq_len(6 * nrow(frame)),
    x1 = rep(frame$x1, each = 6), size = rep(frame$size, each = 6),
    y = stats::rnorm(6 * nrow(frame), rep(frame$y, each = 6), 2)
  ))
  s <- sampling_design() |>
    add_stage() |> cluster_by(id) |>
    draw(n = 20, method = "cube", mos = size, aux = c(x1)) |>
    add_stage() |> draw(n = 3) |>
    execute(households, seed = 4)
  d <- as.data.frame(s)
  p1 <- 1 / d$.weight_1
  first <- !duplicated(d$id)
  totals <- as.numeric(rowsum(d$.weight * d$y, d$id, reorder = FALSE))
  between <- deville_tille_by_hand(totals, p1[first],
    cbind(1, d$x1[first] / p1[first]))
  # Within each cluster, SRS of 3 of 6 on the final scale, times pi_i.
  within <- sum(vapply(split(seq_len(nrow(d)), d$id), function(i) {
    u <- d$.weight[i] * d$y[i]
    p1[i][1] * (1 - 3 / 6) * 3 / 2 * sum((u - mean(u))^2)
  }, 0))
  expect_equal(exact_variance(s, balanced = "deville_tille"),
    between + within)
})

test_that("the forms refuse what they cannot read", {
  skip_if_not_installed("survey")
  frame <- balanced_frame()
  cube <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(frame, seed = 1)
  expect_error(
    exact_variance(dplyr::select(cube, -x2), balanced = "deville_tille"),
    class = "samplyr_error_variance_columns_missing")
  # Brewer's approximation reads no balancing value.
  expect_equal(exact_variance(dplyr::select(cube, -x2)), exact_variance(cube))
  spatial <- sampling_design() |>
    draw(n = 40, method = "lpm2", spread = c(lon, lat)) |>
    execute(frame, seed = 1)
  expect_error(exact_variance(dplyr::select(spatial, -lat)),
    class = "samplyr_error_variance_columns_missing")
  expect_snapshot(exact_variance(dplyr::select(spatial, -lat)), error = TRUE)
  # Three units for the size and two balancing variables.
  few <- sampling_design() |>
    draw(n = 3, method = "cube", mos = size, aux = c(x1, x2)) |>
    execute(frame, seed = 1)
  expect_error(exact_variance(few, balanced = "deville_tille"),
    class = "samplyr_error_variance_balanced_rank")
  # One unit in a stratum of a block over several strata.
  single <- suppressMessages(sampling_design() |>
    stratify_by(region) |>
    draw(n = c(a = 1, b = 5, c = 5, d = 5), method = "cube", aux = c(x1)) |>
    execute(frame, seed = 1))
  expect_error(exact_variance(single, balanced = "deville_tille"),
    class = "samplyr_error_variance_singleton")
})

test_that("the new options are checked and kept from the other types", {
  skip_if_not_installed("survey")
  s <- sampling_design() |>
    draw(n = 40, method = "cube", mos = size, aux = c(x1)) |>
    execute(balanced_frame(), seed = 1)
  for (bad in list(list(balanced = "exact"), list(balanced = NA),
                   list(neighbors = 0), list(neighbors = 2.5),
                   list(neighbors = c(2, 3)), list(neighbors = "3"))) {
    expect_error(
      as_svrepdesign(s, type = "fay_gen_rep", variance_options = bad),
      class = "samplyr_error_variance_options", info = names(bad))
  }
  expect_no_error(as_svrepdesign(s, type = "fay_gen_rep",
    variance_options = list(balanced = "deville_tille", neighbors = 2)))
})
