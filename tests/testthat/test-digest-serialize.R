# Digest serialization (execution receipts) and the frame drift
# comparison surfaced through validate_frame().

serialize_fixture <- function(seed = 8) {
  sampling_design() |>
    add_stage("Clusters") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2, method = "pps_brewer", mos = mos) |>
    add_stage("Units") |>
    draw(n = 3) |>
    execute(test_frame, seed = seed)
}

test_that("the digest round-trips through design JSON", {
  s <- serialize_fixture()
  d0 <- samplyr::get_frame_digest(s)
  restored <- read_design(design_json(s, frame = test_frame))
  d1 <- attr(restored, "execution")$frame_digest

  expect_no_error(samplyr:::validate_frame_digest(d1))
  expect_identical(d1$version, d0$version)
  expect_identical(d1$status, d0$status)
  expect_identical(d1$privacy, d0$privacy)
  expect_length(d1$stages, 2)
  expect_identical(
    d1$frames[[1]]$fingerprint_exact,
    d0$frames[[1]]$fingerprint_exact
  )
  expect_identical(
    d1$frames[[1]]$fingerprint_roles,
    d0$frames[[1]]$fingerprint_roles
  )

  for (k in 1:2) {
    p0 <- d0$stages[[k]]$pools
    p1 <- d1$stages[[k]]$pools
    expect_identical(p1$pool_id, p0$pool_id)
    expect_identical(p1$N, p0$N)
    expect_identical(p1$n_realized, p0$n_realized)
    expect_equal(p1$n_expected, p0$n_expected, tolerance = 1e-12)
    expect_identical(p1$scope, p0$scope)
    expect_identical(
      d1$stages[[k]]$selected$unit_id,
      d0$stages[[k]]$selected$unit_id
    )
  }
  # `chance` keeps full precision, and stratum labels come back as character.
  expect_equal(
    d1$stages[[1]]$units$chance,
    d0$stages[[1]]$units$chance,
    tolerance = 1e-12
  )
  expect_identical(
    d1$stages[[1]]$pools$stratum,
    as.character(d0$stages[[1]]$pools$stratum)
  )
  # Continuation linkage keys survive.
  expect_identical(
    d1$stages[[1]]$selected$key,
    d0$stages[[1]]$selected$key
  )
  expect_identical(d1$version, 2L)
})

test_that("a v2 digest round-trips through a design file", {
  s <- serialize_fixture()
  path <- withr::local_tempfile(fileext = ".json")
  expect_invisible(write_design(s, path, frame = test_frame))
  restored <- read_design(path)
  digest <- attr(restored, "execution")$frame_digest

  expect_identical(digest$version, 2L)
  expect_no_error(samplyr:::validate_frame_digest(digest))
  original <- samplyr::get_frame_digest(s)
  expect_identical(digest$status, original$status)
  expect_identical(length(digest$stages), length(original$stages))
  expect_equal(
    lapply(digest$stages, function(stage) stage$pools$n_expected),
    lapply(original$stages, function(stage) stage$pools$n_expected)
  )
})

test_that("WR parent occurrences are kept by digest serialization", {
  frame <- data.frame(
    parent = rep(1:2, each = 5),
    unit = rep(1:5, 2),
    parent_mos = rep(c(1, 2), each = 5)
  )
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(parent) |>
    draw(n = 3, method = "pps_multinomial", mos = parent_mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 7)
  original <- samplyr::get_frame_digest(s)
  path <- withr::local_tempfile(fileext = ".json")

  expect_invisible(write_design(s, path, frame = frame))
  restored <- read_design(path)
  digest <- attr(restored, "execution")$frame_digest

  expect_true("parent_occurrence" %in% names(digest$stages[[2]]$pools))
  expect_identical(
    digest$stages[[2]]$pools$parent_unit,
    original$stages[[2]]$pools$parent_unit
  )
  expect_identical(
    digest$stages[[2]]$pools$parent_occurrence,
    original$stages[[2]]$pools$parent_occurrence
  )
})

test_that("quantile distributions and diagnostics round-trip", {
  s <- sampling_design() |>
    draw(n = 20, method = "cube", mos = mos, aux = c(y, bound(stratum))) |>
    execute(test_frame, seed = 62)
  d0 <- samplyr::get_frame_digest(s)
  d1 <- attr(
    read_design(suppressWarnings(
      design_json(s),
      classes = "samplyr_warning_no_fingerprint"
    )),
    "execution"
  )$frame_digest

  expect_equal(
    d1$stages[[1]]$chance_distribution$chance,
    d0$stages[[1]]$chance_distribution$chance,
    tolerance = 1e-12
  )
  expect_identical(
    d1$stages[[1]]$chance_distribution$n_units,
    d0$stages[[1]]$chance_distribution$n_units
  )
  expect_equal(
    d1$stages[[1]]$diagnostics$balance$realized,
    d0$stages[[1]]$diagnostics$balance$realized,
    tolerance = 1e-12
  )
  b1 <- d1$stages[[1]]$diagnostics$bounds
  expect_identical(sum(b1$satisfied), 4L)
})

test_that("a sample without a digest writes a receipt without one", {
  s <- sampling_design() |>
    draw(n = 10) |>
    execute(test_frame, seed = 1, frame_digest = "none")
  restored <- read_design(design_json(s, frame = test_frame))
  expect_null(attr(restored, "execution")$frame_digest)
  # The receipt itself is intact.
  expect_identical(attr(restored, "execution")$seed, 1L)
})

test_that("schema v1 is rejected before either pool spelling is decoded", {
  s <- serialize_fixture()
  json <- design_json(s, frame = test_frame)
  payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  payload$execution$frame_digest$version <- 1L
  new_key <- samplyr:::make_group_key(
    data.frame(region = "A", cluster = "cl01"),
    c("region", "cluster")
  )
  expect_match(new_key, "^2\\|V")
  payload$execution$frame_digest$stages[[1]]$selected[[1]]$key <- new_key
  v1_new_names <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    na = "null"
  )
  err <- expect_error(
    read_design(v1_new_names),
    class = "samplyr_error_digest_version"
  )
  expect_match(conditionMessage(err), "has version 1", fixed = TRUE)
  expect_match(conditionMessage(err), "execute the original design again")

  for (stage in seq_along(payload$execution$frame_digest$stages)) {
    rows <- payload$execution$frame_digest$stages[[stage]]$pools
    payload$execution$frame_digest$stages[[stage]]$pools <- lapply(
      rows,
      function(row) {
        row$expected_n <- row$n_expected
        row$n_expected <- NULL
        row
      }
    )
  }
  v1_old_names <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    na = "null"
  )
  expect_error(
    read_design(v1_old_names),
    class = "samplyr_error_digest_version"
  )
})

test_that("future digest versions fail without returning a partial design", {
  s <- serialize_fixture()
  payload <- jsonlite::fromJSON(
    design_json(s, frame = test_frame),
    simplifyVector = FALSE
  )
  payload$execution$frame_digest$version <- 99L
  tampered <- jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null")
  completed <- FALSE
  err <- expect_error(
    {
      read_design(tampered)
      completed <- TRUE
    },
    class = "samplyr_error_digest_version"
  )
  expect_false(completed)
  expect_match(conditionMessage(err), "newer version", ignore.case = TRUE)
})

test_that("a malformed stored digest version is reported with the malformed class", {
  s <- serialize_fixture()
  payload <- jsonlite::fromJSON(
    design_json(s, frame = test_frame),
    simplifyVector = FALSE
  )
  stored <- payload$execution$frame_digest
  stored$version <- "two"
  expect_error(
    samplyr:::decode_frame_digest(stored),
    class = "samplyr_error_digest_malformed"
  )
})

test_that("validate_frame is silent when the frame matches the digest", {
  s <- serialize_fixture()
  expect_no_message(validate_frame(s, test_frame))
  expect_true(validate_frame(s, test_frame))
})

test_that("added analysis columns do not report drift", {
  s <- serialize_fixture()
  frame2 <- test_frame
  frame2$outcome <- seq_len(nrow(frame2))
  expect_no_message(
    validate_frame(s, frame2),
    class = "samplyr_message_digest_drift"
  )
})

test_that("drift pool rows are the rows a comparison row by row finds", {
  by_row <- function(frame, st, scope_keys = NULL, key_of_pool = NULL) {
    lapply(seq_len(nrow(st$pools)), function(p) {
      rows <- if (is.null(scope_keys)) {
        seq_len(nrow(frame))
      } else {
        which(scope_keys == key_of_pool[p])
      }
      for (v in st$strata) {
        rows <- rows[
          as.character(frame[[v]][rows]) == as.character(st$pools[[v]][p])
        ]
      }
      rows
    })
  }
  both <- function(frame, st, scope_keys = NULL, key_of_pool = NULL) {
    rows_of <- drift_pool_rows(frame, st, scope_keys, key_of_pool)
    expect_identical(
      lapply(seq_len(nrow(st$pools)), rows_of),
      by_row(frame, st, scope_keys, key_of_pool)
    )
  }
  frame <- data.frame(
    region = c("N", "S", "N", "S", "N"),
    size = c(1, 1, 2, 1, 1)
  )
  st <- list(
    strata = c("region", "size"),
    pools = data.frame(region = c("N", "S", "E"), size = c(1, 1, 1), N = 1)
  )
  scope <- c("a", "a", "b", NA, "b")
  both(frame, st)
  both(frame, st, scope, c("b", "a", "a"))
  both(frame, list(strata = NULL, pools = st$pools), scope, c("a", "z", "b"))
  # A missing label leaves the row in the comparison as NA.
  frame$size[2] <- NA
  both(frame, st)
  both(frame, st, scope, c("b", "a", "a"))
})

test_that("the rows of chance by pool are the rows found by a comparison by id", {
  stg <- list(
    storage = "units",
    pools = data.frame(pool_id = 1:3),
    units = data.frame(pool_id = c(2L, 1L, 2L, 3L), chance = 1:4 / 10)
  )
  same <- function(stg, ids) {
    rows_of <- chance_rows_by_pool(stg)
    for (pid in ids) {
      expect_identical(
        stg$units[rows_of(pid), , drop = FALSE],
        stg$units[stg$units$pool_id == pid, , drop = FALSE]
      )
    }
  }
  same(stg, c(1:4, NA))
  stg$units$pool_id[1] <- NA
  same(stg, c(1:3, NA))
  # Quantile bins are read the same way.
  stg <- list(
    storage = "quantiles",
    pools = data.frame(pool_id = 1:2),
    chance_distribution = data.frame(pool_id = c(2L, 2L, 1L), chance = 1:3)
  )
  rows_of <- chance_rows_by_pool(stg)
  cd <- stg$chance_distribution
  expect_identical(
    cd[rows_of(2L), , drop = FALSE],
    cd[cd$pool_id == 2L, , drop = FALSE]
  )
})

test_that("validate_frame reports where the frame drifted", {
  withr::local_options(cli.width = 500)
  s <- serialize_fixture()
  frame3 <- test_frame[test_frame$cluster != "cl01", ]
  expect_message(
    validate_frame(s, frame3),
    class = "samplyr_message_digest_drift"
  )
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame3)),
    collapse = ""
  )
  expect_match(txt, "115 rows instead of the 120 recorded", fixed = TRUE)
  expect_match(txt, "stratum = A", fixed = TRUE)
  expect_match(txt, "5 units instead of the 6 recorded", fixed = TRUE)
  # The emptied stage-2 pool is named through its parent's key.
  expect_match(txt, "under cl01", fixed = TRUE)
  expect_match(txt, "0 units instead of the 5 recorded", fixed = TRUE)
})

test_that("drift severity follows the fingerprint argument", {
  s <- serialize_fixture()
  frame3 <- test_frame[test_frame$cluster != "cl01", ]
  expect_warning(
    validate_frame(s, frame3, fingerprint = "warn"),
    class = "samplyr_warning_digest_drift"
  )
  expect_no_message(
    validate_frame(s, frame3, fingerprint = "ignore"),
    class = "samplyr_message_digest_drift"
  )
})

test_that("a restored design compares through its stored digest", {
  s <- serialize_fixture()
  restored <- read_design(design_json(s, frame = test_frame))
  expect_no_message(
    validate_frame(restored, test_frame),
    class = "samplyr_message_digest_drift"
  )
  # Both the file fingerprint and the digest report the drift.
  frame3 <- test_frame[test_frame$cluster != "cl01", ]
  msgs <- testthat::capture_messages(validate_frame(restored, frame3))
  txt <- paste(msgs, collapse = "")
  expect_match(txt, "recorded when the design was saved", fixed = TRUE)
  expect_match(txt, "digest recorded at execution", fixed = TRUE)
})

test_that("an invalidated digest is not written and not compared", {
  s <- serialize_fixture()
  s$.weight <- s$.weight * 2
  restored <- suppressWarnings(
    read_design(design_json(s, frame = test_frame)),
    classes = "samplyr_warning_modified_sample"
  )
  expect_null(attr(restored, "execution")$frame_digest)
  expect_no_message(
    validate_frame(s, test_frame),
    class = "samplyr_message_digest_drift"
  )
})

test_that("modified strata values surface as pool drift", {
  withr::local_options(cli.width = 500)
  s <- serialize_fixture()
  frame4 <- test_frame
  frame4$stratum[frame4$stratum == "A"][1:5] <- "B"
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame4)),
    collapse = ""
  )
  expect_match(txt, "stratum = A", fixed = TRUE)
  expect_match(txt, "stratum = B", fixed = TRUE)
})

test_that("a shifted size measure is reported as a change of the first-order values", {
  withr::local_options(cli.width = 500)
  s <- serialize_fixture()
  frame5 <- test_frame
  # Same pool counts, different Brewer probabilities in stratum A only.
  frame5$mos[frame5$cluster == "cl01"] <-
    frame5$mos[frame5$cluster == "cl01"] * 2
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame5)),
    collapse = ""
  )
  expect_match(txt, "role-scoped fingerprint mismatch", fixed = TRUE)
  expect_match(
    txt,
    "Clusters: first-order values differ in 1 of 4",
    fixed = TRUE
  )
  # No pool counts moved, so no recount lines.
  expect_false(grepl("instead of the", txt, fixed = TRUE))
})

test_that("a rescaled size measure is reported with unchanged first-order values", {
  withr::local_options(cli.width = 500)
  s <- serialize_fixture()
  frame6 <- test_frame
  frame6$mos <- frame6$mos * 10
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame6)),
    collapse = ""
  )
  # The bytes changed but no inclusion probability did.
  expect_match(txt, "role-scoped fingerprint mismatch", fixed = TRUE)
  expect_match(txt, "first-order values are unchanged", fixed = TRUE)
  expect_false(grepl("first-order values differ", txt, fixed = TRUE))
})

test_that("the comparison of first-order values includes quantile element pools", {
  withr::local_options(cli.width = 500)
  s <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos) |>
    execute(test_frame, seed = 42)
  frame7 <- test_frame
  frame7$mos[1:5] <- frame7$mos[1:5] * 3
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame7)),
    collapse = ""
  )
  expect_match(txt, "first-order values differ in 1 of 1", fixed = TRUE)
})

test_that("the comparison of first-order values is skipped for designs rejected by the ex-ante builder", {
  withr::local_options(cli.width = 500)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 4, method = "pps_multinomial", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(test_frame, seed = 3)
  frame8 <- test_frame[-1, ]
  # Structural drift still reports, with no `chance` lines and no error.
  txt <- paste(
    testthat::capture_messages(validate_frame(s, frame8)),
    collapse = ""
  )
  expect_match(txt, "119 rows instead of the 120 recorded", fixed = TRUE)
  expect_false(grepl(
    "summarized the inclusion probabilities",
    txt,
    fixed = TRUE
  ))
})

test_that("the comparison of first-order values is reported for a restored design too", {
  withr::local_options(cli.width = 500)
  s <- serialize_fixture()
  restored <- read_design(design_json(s, frame = test_frame))
  frame9 <- test_frame
  frame9$mos[frame9$cluster == "cl01"] <-
    frame9$mos[frame9$cluster == "cl01"] * 2
  txt <- paste(
    testthat::capture_messages(validate_frame(restored, frame9)),
    collapse = ""
  )
  expect_match(
    txt,
    "Clusters: first-order values differ in 1 of 4",
    fixed = TRUE
  )
})

test_that("probabilities round-trips and is enforced past draw", {
  on.exit(sondage::unregister_method("rt_exact"), add = TRUE)
  sampler <- function(pik, n = NULL, prn = NULL, ...) {
    order(pik, decreasing = TRUE)[seq_len(n)]
  }
  sondage::register_method(
    "rt_exact",
    "wor",
    sample_fn = sampler,
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 10, method = "pps_rt_exact", mos = mos) |>
    execute(test_frame, seed = 57)
  bare_json <- design_json(
    sampling_design() |> draw(n = 10, method = "pps_rt_exact", mos = mos)
  )
  json <- design_json(s, frame = test_frame)
  restored <- read_design(json)
  expect_identical(restored$stages[[1]]$draw_spec$method_probabilities, "exact")

  # A re-registered method that contradicts the record is an error.
  sondage::unregister_method("rt_exact")
  sondage::register_method(
    "rt_exact",
    "wor",
    sample_fn = sampler,
    probabilities = "unknown"
  )
  expect_error(
    replay_design(restored, test_frame),
    class = "samplyr_error"
  )

  # A file declaring "unknown" bypasses draw(), so execute() re-checks it.
  payload <- jsonlite::fromJSON(bare_json, simplifyVector = FALSE)
  payload$tools$samplyr$design$stages[[1]]$method$probabilities <- "unknown"
  expect_error(
    read_design(jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null")),
    "probability quality disagree",
    class = "samplyr_error_design_file_malformed"
  )
  payload$design$stages[[1]]$draw$method$probability_quality <- "unknown"
  tampered <- read_design(
    jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null")
  )
  expect_identical(
    tampered$stages[[1]]$draw_spec$method_probabilities,
    "unknown"
  )
  expect_error(
    execute(tampered, test_frame, seed = 57),
    class = "samplyr_error_unknown_probabilities"
  )
})

test_that("frame_summary reads a restored design's receipt digest", {
  s <- serialize_fixture()
  restored <- read_design(design_json(s, frame = test_frame))

  expect_equal(frame_summary(restored), frame_summary(s))
  fs_restored <- frame_summary(restored, detail = "pool")
  fs_sample <- frame_summary(s, detail = "pool")
  expect_equal(fs_restored$N, fs_sample$N)
  expect_equal(fs_restored$n_realized, fs_sample$n_realized)
  expect_equal(
    as.character(fs_restored$stratum),
    as.character(fs_sample$stratum)
  )

  bare <- sampling_design() |> draw(n = 5)
  expect_error(frame_summary(bare), class = "samplyr_error_no_digest")
  expect_error(frame_summary(42), class = "samplyr_error")
})

test_that("restored pool summaries retain replicate rows", {
  s <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = 0.1, method = "bernoulli", on_empty = "silent") |>
    execute(test_frame, seed = 61, reps = 3)
  restored <- read_design(design_json(s, frame = test_frame))

  from_sample <- frame_summary(s, detail = "pool")
  from_receipt <- frame_summary(restored, detail = "pool")
  expect_equal(
    from_receipt[setdiff(names(from_receipt), "stratum")],
    from_sample[setdiff(names(from_sample), "stratum")]
  )
  expect_identical(
    as.character(from_receipt$stratum),
    as.character(from_sample$stratum)
  )
  expect_identical(nrow(from_receipt), 12L)
  expect_identical(from_receipt$replicate, rep(1:3, times = 4))
})

test_that("the probabilities tier round-trips with the digest", {
  s <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = mos) |>
    execute(test_frame, seed = 33)
  json <- design_json(s, frame = test_frame)
  restored <- read_design(json)
  d <- attr(restored, "execution")$frame_digest
  expect_identical(d$stages[[1]]$probabilities, "approximate")
  expect_identical(frame_summary(restored)$probabilities, "approximate")

  # A digest with no tier validates and reports NA.
  payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  stored <- payload$execution$frame_digest
  stored$stages[[1]]$probabilities <- NULL
  d_old <- samplyr:::decode_frame_digest(stored)
  expect_no_error(samplyr:::validate_frame_digest(d_old))
  expect_null(d_old$stages[[1]]$probabilities)
  fs_old <- samplyr:::frame_summary_stage(d_old$stages, "eligible")
  expect_identical(fs_old$probabilities, NA_character_)
})

test_that("resolved certainty is kept by write_design() and replay", {
  frame <- data.frame(id = seq_len(60), mos = c(500, 400, 300, rep(10, 57)))

  s <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 11, frame_digest = "full")

  path <- withr::local_tempfile(fileext = ".json")
  write_design(s, path, frame = frame)
  restored <- read_design(path)

  replayed <- replay_design(restored, frame)
  expect_identical(replayed$.certainty_1, s$.certainty_1)
  expect_setequal(replayed$id[replayed$.certainty_1], c(1, 2, 3))
})
