# Extracted from test-variance-strata.R:586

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
frame <- vs_frame_y(c(1, 1, 2, 2))
s <- suppressMessages(execute(vs_design(2), frame, seed = 1))
phase2 <- suppressMessages(execute(
    sampling_design() |> draw(n = 4),
    s,
    seed = 2
  ))
frame$in_a <- TRUE
frame$in_b <- frame$id > 20
a <- suppressMessages(execute(vs_design(2), frame, seed = 1))
b <- suppressMessages(execute(
    sampling_design() |> draw(n = 5),
    frame[frame$in_b, ],
    seed = 3
  ))
stack <- stack_frames(
    a = a,
    b = b,
    membership = c(a = "in_a", b = "in_b"),
    key = id
  )
refused <- character(0)
for (case in list(
    list("phase 2", function() as_svydesign(phase2)),
    list("phase 2 replicates", function() as_svrepdesign(phase2, type = "JKn")),
    list("stack", function() as_svydesign(stack)),
    list("stack replicates", function() as_svrepdesign(stack, type = "JKn"))
  )) {
    expect_error(
      suppressWarnings(case[[2]]()),
      class = "samplyr_error_variance_strata_unsupported",
      label = case[[1]]
    )
    refused <- c(refused, case[[1]])
  }
expect_length(refused, 4L)
pps <- sampling_design() |>
    stratify_by(region, variance_strata = pair) |>
    draw(n = 1, method = "pps_brewer", mos = y)
sp <- suppressMessages(execute(pps, vs_frame_y(c(1, 1, 2, 2)), seed = 1))
expect_error(
    as_svydesign(
      sp,
      pps = survey::ppsmat(joint_expectation(sp)[[1]]),
      variance = "YG"
    ),
    class = "samplyr_error_variance_strata_unsupported"
  )
