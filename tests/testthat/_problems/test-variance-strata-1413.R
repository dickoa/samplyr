# Extracted from test-variance-strata.R:1413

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
vs_later_frame <- function() {
  f <- data.frame(psu = rep(1:2, each = 12), sst = rep(rep(1:4, each = 3), 2))
  f$hh <- seq_len(24)
  f$pair <- (f$sst + 1) %/% 2
  f$y <- (f$hh * 7) %% 9 + 1
  f
}
vs_later_design <- function() {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    stratify_by(sst, variance_strata = pair) |>
    draw(n = 1)
}
vs_reused_frame <- function() {
  f <- data.frame(
    psu = rep(1:2, c(12, 13)),
    sst = c(rep(1:4, each = 3), rep(1, 4), rep(2:4, each = 3))
  )
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 7) %% 11 + f$hh / 4
  f$grp <- ifelse(
    f$psu == 1,
    ifelse(f$sst <= 2, "A", "B"),
    ifelse(f$sst == 1, "A", "B")
  )
  f
}
vs_reused_design <- function(take_a = 2) {
  takes <- data.frame(
    psu = rep(1:2, each = 4),
    sst = rep(1:4, 2),
    n = c(1, 1, 1, 1, take_a, 1, 1, 1)
  )
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(frac = 1) |>
    add_stage() |>
    stratify_by(psu, sst, variance_strata = grp) |>
    draw(n = takes)
}
vs_corrected_frame <- function() {
  seg <- data.frame(
    ea = rep(1:6, each = 8),
    seg = rep(1:8, 6),
    sst = rep(rep(1:4, each = 2), 6),
    pair = rep(rep(c(1, 1, 2, 2), each = 2), 6)
  )
  f <- merge(seg, data.frame(k = 1:3))
  f <- f[order(f$ea, f$seg, f$k), ]
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 5) %% 13 + f$ea
  f$region <- ifelse(f$ea <= 3, "n", "s")
  f
}
vs_corrected_design <- function(declared = TRUE) {
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage()
  design <- if (declared) {
    stratify_by(design, sst, variance_strata = pair)
  } else {
    stratify_by(design, sst)
  }
  design |>
    cluster_by(seg) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}
vs_corrected_variance <- function(s) {
  d <- as.data.frame(s)
  t <- d$y * d$.weight
  out <- 0
  for (h in unique(d$region)) {
    r <- d$region == h
    t_psu <- tapply(t[r], d$ea[r], sum)
    out <- out + (1 - 2 / 3) * vs_collapsed_variance(t_psu, rep(1, 2))
  }
  for (i in unique(d$ea)) {
    r <- d$ea == i
    t_seg <- tapply(t[r], d$seg[r], sum)
    g <- tapply(d$pair[r], d$seg[r], unique)
    out <- out + 2 / 3 * vs_collapsed_variance(t_seg, g)
  }
  out
}
vs_three_stage_frame <- function() {
  psu <- data.frame(
    ea = 1:9,
    region = c("a", "a", "b", "b", "c", "c", "d", "d", "e"),
    rpair = c(1, 1, 1, 1, 2, 2, 2, 2, 3),
    size = c(1, 2, 1, 1, 2, 1, 1, 1, 40)
  )
  seg <- data.frame(
    ea = rep(1:9, each = 8),
    seg = rep(1:8, 9),
    sst = rep(rep(1:4, each = 2), 9),
    spair = rep(rep(c("x", "x", "y", "y"), each = 2), 9)
  )
  f <- merge(merge(psu, seg), data.frame(k = 1:3))
  f <- f[order(f$ea, f$seg, f$k), ]
  f$hh <- seq_len(nrow(f))
  f$y <- (f$hh * 7) %% 17 + 2 * f$seg
  f
}
vs_three_stage_design <- function() {
  sampling_design() |>
    add_stage() |>
    stratify_by(region, variance_strata = rpair) |>
    cluster_by(ea) |>
    draw(
      n = c(a = 1, b = 1, c = 1, d = 1, e = 1),
      method = "pps_brewer",
      mos = size
    ) |>
    add_stage() |>
    stratify_by(sst, variance_strata = spair) |>
    cluster_by(seg) |>
    draw(n = 1) |>
    add_stage() |>
    draw(n = 2)
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
skip_if_not_installed("svrep")
quiet <- function(expr) suppressMessages(suppressWarnings(expr))
types <- c(
    "JK1",
    "JKn",
    "BRR",
    "Fay",
    "bootstrap",
    "subbootstrap",
    "mrbbootstrap",
    "rwyb",
    "gen_boot",
    "fay_gen_rep"
  )
cases <- list(
    paired = list(vs_later_design(), vs_later_frame()),
    reused = list(vs_reused_design(), vs_reused_frame()),
    corrected = list(vs_corrected_design(), vs_corrected_frame()),
    three = list(vs_three_stage_design(), vs_three_stage_frame())
  )
checked <- character(0)
for (case in names(cases)) {
    design <- cases[[case]][[1]]
    frame <- cases[[case]][[2]]
    s <- quiet(execute(design, frame, seed = 2))
    for (route in c("sample", "frame")) {
      report <- quiet(
        if (route == "sample") {
          variance_estimators(s)
        } else {
          variance_estimators(design, frame)
        }
      )
      expect_identical(
        report$status[report$estimator == "Taylor linearization"],
        "approximate",
        label = paste(case, route)
      )
      for (type in types) {
        row <- report[
          report$call == sprintf('as_svrepdesign(x, type = "%s")', type),
        ]
        exported <- tryCatch(
          {
            quiet(as_svrepdesign(s, type = type))
            TRUE
          },
          error = function(e) FALSE
        )
        # A sample without its frame may leave a refusal as a risk.
        agrees <- if (exported) {
          row$status != "refused"
        } else {
          row$status == "refused" ||
            (route == "sample" && !is.na(row$sample_risk))
        }
        expect_true(agrees, label = paste(case, route, type, row$status))
        checked <- c(checked, paste(case, route, type))
      }
    }
  }
expect_length(unique(checked), 80L)
report <- quiet(variance_estimators(vs_reused_design(), vs_reused_frame()))
row <- report[report$call == 'as_svrepdesign(x, type = "rwyb")', ]
expect_identical(row$status, "refused")
expect_identical(row$decided_by, "frame")
