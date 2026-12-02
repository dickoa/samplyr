# Extracted from test-variance-strata.R:558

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
skip_if_not_installed("survey")
psu <- data.frame(
    ea = 1:12,
    region = rep(c("a", "b", "c", "d"), each = 3),
    pair = rep(c(1, 1, 2, 2), each = 3),
    size = c(100, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3)
  )
hh <- data.frame(
    ea = rep(1:12, each = 5),
    hh = 1:60,
    y = (1:60 %% 7)^2 + 1:60
  )
design <- sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = pair) |>
    cluster_by(ea) |>
    draw(
      n = c(a = 2, b = 1, c = 1, d = 1),
      method = "pps_brewer",
      mos = size,
      certainty_size = 50
    ) |>
    add_stage() |>
    draw(n = 2)
s <- suppressMessages(execute(design, list(psu, hh), seed = 3))
expect_true(1L %in% s$ea)
d <- as.data.frame(s)
certain <- d$ea == 1L
t_psu <- tapply(d$y[!certain] * d$.weight[!certain], d$ea[!certain], sum)
grp <- tapply(d$pair[!certain], d$ea[!certain], unique)
y1 <- d$y[certain]
expected <- vs_collapsed_variance(t_psu, grp) +
    5^2 * (1 - 2 / 5) * stats::var(y1) / 2
for (type in list(NULL, "fay_gen_rep")) {
    expect_equal(vs_variance(s, type), expected, tolerance = 1e-10)
  }
