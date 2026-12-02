# Extracted from test-stage-registers.R:1960

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
mos_registers <- function() {
  eas <- data.frame(
    ea = sprintf("e%02d", 1:20),
    stratum = rep(c("A", "B"), each = 10),
    mos = c(seq(60, 240, by = 20), seq(55, 235, by = 20))
  )
  segments <- data.frame(
    ea = rep(eas$ea, ifelse(eas$mos > 150, 3, 1))
  )
  segments$segment <- stats::ave(
    seq_along(segments$ea),
    segments$ea,
    FUN = seq_along
  )
  segments$segment_count <- 20 + 10 * segments$segment
  households <- segments[
    rep(seq_len(nrow(segments)), segments$segment_count + 5),
    c("ea", "segment")
  ]
  households$hh <- seq_len(nrow(households))
  rownames(households) <- NULL
  list(eas = eas, segments = segments, households = households)
}
mos_design <- function(segment_mos = "segment_count") {
  sampling_design() |>
    add_stage("EAs") |>
    stratify_by(stratum) |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_systematic", mos = mos) |>
    add_stage("Segments") |>
    cluster_by(segment) |>
    draw(n = 1, method = "pps_systematic", mos = .data[[segment_mos]]) |>
    add_stage("Households") |>
    draw(n = 10, method = "systematic")
}

# test -------------------------------------------------------------------------
schools <- mf_schools()
classes <- mf_classes()
students <- mf_students()
sample <- execute(mf_design(), schools, classes, students, seed = 7)
path <- withr::local_tempfile(fileext = ".json")
write_design(sample, path, frame = list(schools, classes, students))
payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
expect_identical(payload$format_version, 6L)
expect_identical(payload$execution$frames$mode, "separate_frames")
expect_identical(payload$execution$frames$count, 3L)
expect_length(payload$frame$fingerprints, 3L)
restored <- read_design(path)
expect_identical(attr(restored, "execution")$frames$n_supplied, 3L)
expect_identical(
    attr(restored, "execution")$frames$stage_frame_index,
    1:3
  )
bare <- withr::local_tempfile(fileext = ".json")
expect_warning(write_design(sample, bare), "without a frame fingerprint")
expect_identical(
    jsonlite::fromJSON(bare, simplifyVector = FALSE)$format_version,
    5L
  )
