# Extracted from test-variance-strata.R:889

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
vs_file_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_file_with <- function(strata, stage = 1L) {
  doc <- jsonlite::fromJSON(
    design_json(vs_file_design()),
    simplifyVector = FALSE
  )
  doc$design$stages[[stage]]$strata <- strata
  as.character(jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null"))
}
vs_frame <- function() {
  data.frame(
    id = 1:40,
    region = rep(c("a", "b", "c", "d"), each = 10),
    pair = rep(c(1, 1, 2, 2), each = 10),
    y = 1:40
  )
}
vs_design <- function(n = 1) {
  sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = n)
}
vs_entry_points <- function(design, frame) {
  quiet <- function(expr) suppressMessages(suppressWarnings(expr))
  list(
    execute = function() quiet(execute(design, frame, seed = 1)),
    validate_frame = function() quiet(validate_frame(design, frame)),
    variance_estimators = function() quiet(variance_estimators(design, frame)),
    read_design = function() {
      quiet(execute(read_design(design_json(design)), frame, seed = 1))
    }
  )
}
vs_two_stage <- function(declared = TRUE) {
  design <- sampling_design() |> add_stage()
  design <- if (declared) {
    stratify_by(design, region, variance_strata = pair)
  } else {
    stratify_by(design, region)
  }
  design |>
    cluster_by(ea) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_psu <- function() {
  data.frame(
    ea = 1:8,
    region = rep(c("a", "b", "c", "d"), each = 2),
    pair = rep(c(1, 1, 2, 2), each = 2)
  )
}
vs_hh <- function() {
  data.frame(ea = rep(1:8, each = 5), hh = 1:40, y = 1:40)
}
vs_collapsed_variance <- function(t, group) {
  sum(vapply(
    split(t, group),
    function(v) length(v) / (length(v) - 1) * sum((v - mean(v))^2),
    numeric(1)
  ))
}
vs_frame_y <- function(groups) {
  h <- length(groups)
  data.frame(
    id = seq_len(10 * h),
    region = rep(letters[seq_len(h)], each = 10),
    pair = rep(groups, each = 10),
    y = (seq_len(10 * h))^1.5
  )
}
vs_variance <- function(design, type = NULL) {
  out <- if (is_null(type)) {
    as_svydesign(design)
  } else if (identical(type, "gen_boot")) {
    as_svrepdesign(
      design,
      type = type,
      variance_options = list(exact_vcov = TRUE)
    )
  } else {
    as_svrepdesign(design, type = type)
  }
  stats::vcov(survey::svytotal(~y, suppressWarnings(out)))[1]
}

# test -------------------------------------------------------------------------
skip_if_slow()
skip_if_not_installed("survey")
mos <- c(3, 5, 1, 1, 1, 3, 5, 3)
psu <- data.frame(
    ea = 1:8,
    region = rep(letters[1:4], each = 2),
    pair = rep(c(1, 1, 2, 2), each = 2),
    size = mos
  )
y <- c(
    1,
    2,
    4,
    3,
    7,
    8,
    2,
    2,
    5,
    9,
    1,
    4,
    6,
    6,
    3,
    8,
    12,
    10,
    4,
    1,
    2,
    7,
    5,
    9
  )
hh <- data.frame(ea = rep(1:8, each = 3), hh = 1:24, y = y)
design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(n = 1, method = "pps_brewer", mos = size) |>
    add_stage() |>
    draw(n = 2)
found <- list()
for (seed in 1:2000) {
    s <- suppressMessages(execute(design, list(psu, hh), seed = seed))
    key <- paste(sort(unique(s$ea)), collapse = ",")
    found[[key]] <- found[[key]] %||% s
    if (length(found) == 16L) {
      break
    }
  }
expect_length(found, 16L)
pik <- mos / rep(tapply(mos, psu$region, sum), each = 2)
subsets <- utils::combn(3, 2)
grid <- as.matrix(expand.grid(rep(list(1:3), 4)))
prob <- mean_v <- mean_t <- mean_t2 <- 0
for (s in found) {
    eas <- sort(unique(s$ea))
    variants <- vapply(
      seq_len(nrow(grid)),
      function(r) {
        out <- s$y
        for (j in 1:4) {
          out[s$ea == eas[j]] <- y[3 * (eas[j] - 1) + subsets[, grid[r, j]]]
        }
        out
      },
      numeric(nrow(s))
    )
    colnames(variants) <- paste0("v", seq_len(nrow(grid)))
    sv <- as_svydesign(s)
    sv$variables <- cbind(sv$variables, variants)
    est <- survey::svytotal(
      stats::reformulate(colnames(variants)),
      sv
    )
    p <- prod(pik[eas]) / 3^4
    prob <- prob + p * nrow(grid)
    mean_v <- mean_v + p * sum(diag(stats::vcov(est)))
    mean_t <- mean_t + p * sum(stats::coef(est))
    mean_t2 <- mean_t2 + p * sum(stats::coef(est)^2)
  }
Y <- as.vector(tapply(y, hh$ea, sum))
V2 <- as.vector(3^2 * (1 - 2 / 3) * tapply(y, hh$ea, stats::var) / 2)
pikl <- outer(pik, pik)
pikl[outer(psu$region, psu$region, "==")] <- 0
diag(pikl) <- pik
u <- uc_expectation(Y, V2, pik, pikl, psu$pair)
parts <- uc_bias_parts(Y, V2, pik, pikl, psu$region, psu$pair)
expect_equal(prob, 1)
expect_equal(mean_t, sum(y))
expect_equal(mean_t2 - mean_t^2, u$variance)
expect_equal(mean_v, u$expected)
expect_equal(mean_v - u$variance, parts[["between"]])
