# Digest schema: constructors, validator, accessors, and
# frame_summary() on hand-built digests (helper-digest.R).

expect_digest_error <- function(digest, what) {
  expect_error(
    samplyr:::validate_frame_digest(digest),
    class = paste0("samplyr_error_digest_", what)
  )
}

## Constructors

test_that("constructors produce the documented shape", {
  d <- digest_fixture_constant()
  expect_named(d, c("version", "status", "privacy", "frames", "stages"))
  expect_identical(d$version, 2L)
  expect_identical(d$status, "complete")
  expect_identical(d$privacy$mode, "summary")
  expect_false(d$privacy$stable_keys)
  expect_false(d$privacy$labels_retained)
  expect_length(d$frames, 1)
  expect_identical(d$frames[[1]]$frame_id, 1L)
  expect_identical(d$frames[[1]]$n_rows, 120L)
  expect_length(d$stages, 1)
  expect_identical(d$stages[[1]]$stage_id, 1L)
  expect_identical(d$stages[[1]]$storage, "constant")
})

test_that("all hand-built fixtures pass validation", {
  for (name in names(digest_fixtures())) {
    d <- digest_fixtures()[[name]]
    expect_no_error(samplyr:::validate_frame_digest(d))
  }
})

## Validator: top-level structure

test_that("validator rejects a non-list digest", {
  expect_digest_error("not a digest", "malformed")
})

test_that("validator rejects a missing or malformed version", {
  d <- digest_fixture_constant()
  d$version <- NULL
  expect_digest_error(d, "malformed")
  d$version <- "one"
  expect_digest_error(d, "malformed")
})

test_that("validator requires the exact supported schema version", {
  d <- digest_fixture_constant()
  d$version <- 1L
  expect_digest_error(d, "version")

  d <- digest_fixture_constant()
  d$version <- 99L
  expect_digest_error(d, "version")
})

test_that("validator rejects an invalid status", {
  d <- digest_fixture_constant()
  d$status <- "stale"
  expect_digest_error(d, "field")
})

test_that("validator rejects an invalid privacy record", {
  d <- digest_fixture_constant()
  d$privacy$mode <- "secret"
  expect_digest_error(d, "field")
  d <- digest_fixture_constant()
  d$privacy$stable_keys <- NA
  expect_digest_error(d, "field")
})

## Validator: frame registry

test_that("validator requires at least one frame record", {
  d <- digest_fixture_constant()
  d$frames <- list()
  expect_digest_error(d, "malformed")
})

test_that("validator rejects duplicate frame ids", {
  d <- digest_fixture_constant()
  d$frames <- list(digest_frame_120(), digest_frame_120())
  expect_digest_error(d, "duplicate_id")
})

test_that("validator rejects an invalid frame scope", {
  d <- digest_fixture_constant()
  d$frames[[1]]$scope <- "everything"
  expect_digest_error(d, "field")
})

test_that("validator rejects malformed frame roles", {
  d <- digest_fixture_constant()
  d$frames[[1]]$roles <- c("stratum", "cluster")
  expect_digest_error(d, "field")
})

test_that("validator rejects a non-string fingerprint", {
  d <- digest_fixture_constant()
  d$frames[[1]]$fingerprint_exact <- 42
  expect_digest_error(d, "field")
})

## Validator: stage registry

test_that("validator requires at least one stage record", {
  d <- digest_fixture_constant()
  d$stages <- list()
  expect_digest_error(d, "malformed")
})

test_that("validator rejects duplicate stage ids", {
  d <- digest_fixture_units()
  d$stages[[2]]$stage_id <- 1L
  expect_digest_error(d, "duplicate_id")
})

test_that("validator rejects a frame_ref to an unknown frame", {
  d <- digest_fixture_constant()
  d$stages[[1]]$frame_ref <- 5L
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects invalid stage enums", {
  for (field in c("scope", "chance_kind", "order_kind", "storage")) {
    d <- digest_fixture_constant()
    d$stages[[1]][[field]] <- "bogus"
    expect_digest_error(d, "field")
  }
  d <- digest_fixture_constant()
  d$stages[[1]]$unit_level <- ""
  expect_digest_error(d, "field")
})

## Validator: pools

test_that("validator rejects pools with missing required columns", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$N <- NULL
  expect_digest_error(d, "malformed")
})

test_that("validator rejects duplicate pool ids", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$pool_id[2] <- 1L
  expect_digest_error(d, "duplicate_id")
})

test_that("validator rejects a stratum column absent from pools", {
  d <- digest_fixture_constant()
  d$stages[[1]]$strata <- "province"
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects a stratum column with a reserved name", {
  d <- digest_fixture_constant()
  d$stages[[1]]$strata <- "N"
  expect_digest_error(d, "field")
})

test_that("the stratum column errors count the columns, not the stage", {
  message_of <- function(digest, class) {
    err <- expect_error(samplyr:::validate_frame_digest(digest), class = class)
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  }
  d <- digest_fixture_constant()
  d$stages[[1]]$strata <- c("N", "n_target")
  expect_match(
    message_of(d, "samplyr_error_digest_field"),
    "Stage 1: stratum columns N and n_target have the name",
    fixed = TRUE
  )
  d <- digest_fixture_units()
  d$stages[[2]]$strata <- "pool_id"
  expect_match(
    message_of(d, "samplyr_error_digest_field"),
    "Stage 2: stratum column pool_id has the name",
    fixed = TRUE
  )
  d$stages[[2]]$strata <- "missing_name"
  expect_match(
    message_of(d, "samplyr_error_digest_broken_link"),
    "Stage 2: stratum column missing_name not found",
    fixed = TRUE
  )
})

test_that("validator rejects invalid pool scope and chance_status", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$scope[1] <- "bogus"
  expect_digest_error(d, "field")
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$chance_status[1] <- "guessed"
  expect_digest_error(d, "field")
})

test_that("validator rejects a negative pool size", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$N[1] <- -5L
  expect_digest_error(d, "field")
})

test_that("validator rejects inclusion probabilities above one", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$chance[1] <- 1.2
  expect_digest_error(d, "chance")
})

test_that("validator rejects negative expected hits", {
  d <- digest_fixture_wr()
  d$stages[[1]]$pools$chance[1] <- -0.2
  expect_digest_error(d, "chance")
})

test_that("the chance column of pools is allowed only under constant storage", {
  d <- digest_fixture_units()
  d$stages[[1]]$pools$chance <- 0.3
  expect_digest_error(d, "storage")
})

test_that("constant storage requires a chance value for each pool", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$chance <- NULL
  expect_digest_error(d, "storage")
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$chance[1] <- NA_real_
  expect_digest_error(d, "storage")
})

test_that("n_realized cannot exceed N without replacement", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$n_realized[1] <- 31L
  expect_digest_error(d, "allocation")
})

test_that("first-stage pools must not declare a parent", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$parent_unit[1] <- 1L
  expect_digest_error(d, "broken_link")
})

test_that("later-stage pools must declare a valid parent", {
  d <- digest_fixture_units()
  d$stages[[2]]$pools$parent_unit[1] <- NA_integer_
  expect_digest_error(d, "broken_link")
  d <- digest_fixture_units()
  d$stages[[2]]$pools$parent_unit[1] <- 999L
  expect_digest_error(d, "broken_link")
})

## Validator: units table

test_that("units storage requires a units table and vice versa", {
  d <- digest_fixture_units()
  d$stages[[1]]$units <- NULL
  expect_digest_error(d, "storage")
  d <- digest_fixture_constant()
  d$stages[[1]]$units <- digest_fixture_units()$stages[[1]]$units
  expect_digest_error(d, "storage")
})

test_that("validator rejects units with missing required columns", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$is_certainty <- NULL
  expect_digest_error(d, "malformed")
})

test_that("validator rejects duplicate unit ids", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$unit_id[2] <- 1L
  expect_digest_error(d, "duplicate_id")
})

test_that("validator rejects units referencing unknown pools", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$pool_id[1] <- 99L
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects duplicated unit_order within a pool", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$unit_order[2] <- 1L
  expect_digest_error(d, "field")
})

test_that("the chance of a unit may be NA only when the chance_status of its pool is unavailable", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$chance[1] <- NA_real_
  expect_digest_error(d, "chance")
})

test_that("validator rejects unit inclusion probabilities above one", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$chance[1] <- 1.5
  expect_digest_error(d, "chance")
})

test_that("validator rejects non-logical is_certainty", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$is_certainty <- "no"
  expect_digest_error(d, "field")
})

test_that("validator rejects misdeclared certainty", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$chance[1] <- 1
  expect_digest_error(d, "certainty")
  d <- digest_fixture_units()
  d$stages[[1]]$units$is_certainty[1] <- TRUE
  expect_digest_error(d, "certainty")
})

test_that("a correctly declared certainty unit passes", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$chance[1] <- 1
  d$stages[[1]]$units$is_certainty[1] <- TRUE
  d$stages[[1]]$pools$n_expected[1] <- 2.5
  expect_no_error(samplyr:::validate_frame_digest(d))
})

test_that("validator rejects negative descendant counts", {
  d <- digest_fixture_units()
  d$stages[[1]]$units$n_descendants[1] <- -1L
  expect_digest_error(d, "field")
})

## Validator: distribution of `chance`

test_that("quantile storage requires a distribution and vice versa", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$chance_distribution <- NULL
  expect_digest_error(d, "storage")
  d <- digest_fixture_constant()
  d$stages[[1]]$chance_distribution <-
    digest_fixture_quantiles()$stages[[1]]$chance_distribution
  expect_digest_error(d, "storage")
})

test_that("validator rejects quantiles outside [0, 1]", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$chance_distribution$quantile[1] <- -0.1
  expect_digest_error(d, "field")
})

test_that("validator rejects duplicated quantiles within a pool", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$chance_distribution$quantile[2] <-
    d$stages[[1]]$chance_distribution$quantile[3]
  expect_digest_error(d, "field")
})

test_that("the validator rejects a non-monotone quantile function of chance", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$chance_distribution$chance[5] <- 0.5
  expect_digest_error(d, "chance")
})

test_that("the first pool whose quantile function breaks names the error", {
  frame <- data.frame(
    h = rep(c("a", "b", "c"), each = 60),
    mos = rep(1 + (1:60) / 7, 3)
  )
  s <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 4, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 1)
  d <- get_frame_digest(s)
  expect_identical(d$stages[[1]]$storage, "quantiles")
  # Pools are judged in pool order, not in table order.
  dist <- d$stages[[1]]$chance_distribution
  ids <- sort(unique(dist$pool_id))
  dist <- dist[order(match(dist$pool_id, rev(ids)), dist$quantile), ]
  d$stages[[1]]$chance_distribution <- dist
  expect_no_error(samplyr:::validate_frame_digest(d))

  first <- which(dist$pool_id == ids[1])
  last <- which(dist$pool_id == ids[3])
  broken <- function(dup_rows, down_rows) {
    out <- d
    out$stages[[1]]$chance_distribution$quantile[dup_rows[2]] <-
      dist$quantile[dup_rows[3]]
    out$stages[[1]]$chance_distribution$chance[down_rows[2]] <- 0
    out
  }
  expect_digest_error(broken(last, first), "chance")
  expect_digest_error(broken(first, last), "field")
})

test_that("validator rejects distributions referencing unknown pools", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$chance_distribution$pool_id[1] <- 99L
  expect_digest_error(d, "broken_link")
})

## Validator: n_expected consistency

test_that("n_expected must match the constant representation", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$n_expected[1] <- 12
  expect_digest_error(d, "allocation")
})

test_that("n_expected must equal the sum of the chance values of units", {
  d <- digest_fixture_units()
  d$stages[[1]]$pools$n_expected[1] <- 3
  expect_digest_error(d, "allocation")
})

test_that("n_expected must match the quantile representation loosely", {
  d <- digest_fixture_quantiles()
  d$stages[[1]]$pools$n_expected <- 15
  expect_digest_error(d, "allocation")
})

## Validator: selected trace

test_that("pools with selections require a trace", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected <- NULL
  expect_digest_error(d, "trace")
})

test_that("a stage with no selections may omit the trace", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected <- NULL
  d$stages[[1]]$pools$n_realized <- 0L
  d$stages[[1]]$pools$n_expected <- 10
  expect_no_error(samplyr:::validate_frame_digest(d))
})

test_that("validator rejects a trace referencing unknown pools", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected$pool_id[1] <- 99L
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects a trace referencing unknown units", {
  d <- digest_fixture_units()
  d$stages[[1]]$selected$unit_id[1] <- 999L
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects a trace that misplaces a unit's pool", {
  d <- digest_fixture_units()
  d$stages[[1]]$selected$pool_id[1] <- 2L
  expect_digest_error(d, "broken_link")
})

test_that("validator rejects non-positive occurrences", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected$occurrence[1] <- 0L
  expect_digest_error(d, "trace")
})

test_that("without-replacement stages cannot record repeat hits", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected$occurrence[1] <- 2L
  expect_digest_error(d, "trace")
})

test_that("validator rejects duplicated selected occurrences", {
  d <- digest_fixture_wr()
  d$stages[[1]]$selected <- rbind(
    d$stages[[1]]$selected,
    d$stages[[1]]$selected[6, ]
  )
  expect_digest_error(d, "duplicate_id")
})

test_that("n_realized must match the trace for a single replicate", {
  d <- digest_fixture_constant()
  d$stages[[1]]$pools$n_realized[1] <- 9L
  expect_digest_error(d, "allocation")
})

test_that("validator rejects non-positive sample_row locators", {
  d <- digest_fixture_constant()
  d$stages[[1]]$selected$sample_row[1] <- 0L
  expect_digest_error(d, "trace")
})

test_that("validator rejects non-positive replicate numbers", {
  d <- digest_fixture_replicated()
  d$stages[[1]]$selected$replicate[1] <- 0L
  expect_digest_error(d, "trace")
})

test_that("replicated traces skip the per-pool n_realized check", {
  # Per-pool counts are replicate-specific, so an NA n_realized passes.
  d <- digest_fixture_replicated()
  expect_no_error(samplyr:::validate_frame_digest(d))
})

## Accessors

test_that("get_frame_digest returns NULL without a digest", {
  nodigest <- sampling_design() |>
    draw(n = 5) |>
    execute(test_frame, seed = 1, frame_digest = "none")
  expect_null(samplyr::get_frame_digest(nodigest))
  expect_null(samplyr::get_frame_digest(data.frame(x = 1)))
})

test_that("set_frame_digest attaches a validated digest", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  d <- samplyr::get_frame_digest(s)
  expect_identical(d$version, 2L)
  expect_identical(d$status, "complete")

  bad <- digest_fixture_constant()
  bad$status <- "bogus"
  expect_error(
    set_frame_digest(fix_srs, bad),
    class = "samplyr_error_digest_invalid"
  )
})

test_that("get_frame_digest requires the exact supported schema version", {
  d <- digest_fixture_constant()
  d$version <- 1L
  s <- set_frame_digest(fix_srs, d, validate = FALSE)
  expect_error(
    samplyr::get_frame_digest(s),
    class = "samplyr_error_digest_version"
  )

  d <- digest_fixture_constant()
  d$version <- 99L
  s <- set_frame_digest(fix_srs, d, validate = FALSE)
  expect_error(
    samplyr::get_frame_digest(s),
    class = "samplyr_error_digest_version"
  )
})

test_that("a modified sample reports an invalidated digest lazily", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  s$.weight <- s$.weight * 2
  expect_identical(samplyr::get_frame_digest(s)$status, "invalidated")
  expect_error(
    frame_summary(s),
    class = "samplyr_error_digest_invalidated"
  )
})

test_that("value-identical overwrites do not invalidate the digest", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  s$.weight <- s$.weight
  expect_identical(samplyr::get_frame_digest(s)$status, "complete")
})

test_that("adding analysis columns does not invalidate the digest", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  s$analysis_var <- seq_len(nrow(s))
  expect_identical(samplyr::get_frame_digest(s)$status, "complete")
  expect_no_error(frame_summary(s))
})

## frame_summary: errors

test_that("frame_summary requires a tbl_sample with a digest", {
  expect_error(frame_summary(data.frame(x = 1)), class = "samplyr_error")
  nodigest <- sampling_design() |>
    draw(n = 5) |>
    execute(test_frame, seed = 1, frame_digest = "none")
  expect_error(frame_summary(nodigest), class = "samplyr_error_no_digest")
})

test_that("frame_summary validates the stage argument", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  expect_error(frame_summary(s, stages = "one"), class = "samplyr_error")
  expect_error(frame_summary(s, stages = 3), class = "samplyr_error")
  expect_error(frame_summary(s, stages = Inf), class = "samplyr_error")
  expect_error(frame_summary(s, stages = NaN), class = "samplyr_error")
  expect_error(frame_summary(s, stages = NA_real_), class = "samplyr_error")
})

## frame_summary: stage detail

test_that("stage detail reports the selection chain", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  fs <- frame_summary(s)
  expect_s3_class(fs, "tbl_df")
  expect_named(
    fs,
    c(
      "stage",
      "unit_level",
      "scope",
      "chance_kind",
      "probabilities",
      "storage",
      "n_pools",
      "n_capped",
      "N",
      "n_target",
      "n_expected",
      "n_certainty",
      "n_moved",
      "n_tied",
      "n_realized",
      "realized_sampling_rate"
    )
  )
  expect_identical(nrow(fs), 1L)
  expect_identical(fs$n_pools, 4L)
  expect_equal(fs$N, 120)
  expect_equal(fs$n_realized, 40)
  expect_equal(fs$realized_sampling_rate, 1 / 3)
})

test_that("stage detail covers every stage of a multistage digest", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  fs <- frame_summary(s)
  expect_identical(nrow(fs), 2L)
  expect_identical(fs$storage, c("units", "constant"))
  expect_equal(fs$N, c(24, 40))
  expect_equal(fs$n_realized, c(8, 24))
  expect_equal(fs$realized_sampling_rate, c(8 / 24, 24 / 40))
})

test_that("universe scope suppresses eligible-only denominators", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  fs <- frame_summary(s, scope = "universe")
  # Stage 2 has only eligible units, so its universe denominator is unknown.
  expect_equal(fs$N, c(24, NA))
  expect_equal(fs$realized_sampling_rate, c(8 / 24, NA))
  expect_equal(fs$n_realized, c(8, 24))
})

test_that("conditional scope suppresses denominators on both bases", {
  s <- set_frame_digest(
    fix_srs,
    digest_fixture_units(stage2_scope = "conditional")
  )
  eligible <- frame_summary(s, scope = "eligible")
  universe <- frame_summary(s, scope = "universe")
  expect_true(is.na(eligible$N[2]))
  expect_true(is.na(eligible$realized_sampling_rate[2]))
  expect_true(is.na(universe$N[2]))
  expect_identical(eligible$scope[2], "conditional")
})

test_that("stage detail keeps expected and realized sizes distinct", {
  s <- set_frame_digest(fix_srs, digest_fixture_quantiles())
  fs <- frame_summary(s)
  expect_identical(fs$storage, "quantiles")
  expect_equal(fs$n_expected, 0.085 * 120)
  expect_equal(fs$n_realized, 10)
  s <- set_frame_digest(fix_srs, digest_fixture_wr())
  fs <- frame_summary(s)
  expect_identical(fs$chance_kind, "expected_hits")
  expect_equal(fs$n_realized, 10)
})

test_that("replicate-varying realized allocation reports NA, not a guess", {
  s <- set_frame_digest(fix_srs, digest_fixture_replicated())
  fs <- frame_summary(s)
  expect_true(is.na(fs$n_realized))
  expect_true(is.na(fs$realized_sampling_rate))
})

test_that("the stage argument filters the report", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  fs <- frame_summary(s, stages = 2)
  expect_identical(nrow(fs), 1L)
  expect_identical(fs$stage, 2L)
})

## frame_summary: pool detail

test_that("pool detail reports every pool with its strata", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  fs <- frame_summary(s, detail = "pool")
  expect_identical(nrow(fs), 12L)
  expect_identical(fs$replicate, rep(1L, 12))
  expect_true("stratum" %in% names(fs))
  expect_identical(
    as.character(fs$stratum[fs$stage == 1]),
    c("A", "B", "C", "D")
  )
  # Stage 2 is unstratified, and its parents are the selected stage-1 units.
  expect_true(all(is.na(fs$stratum[fs$stage == 2])))
  expect_identical(
    fs$parent_unit[fs$stage == 2],
    c(1L, 2L, 7L, 8L, 13L, 14L, 19L, 20L)
  )
  expect_equal(fs$realized_sampling_rate[fs$stage == 2], rep(3 / 5, 8))
})

test_that("pool detail is kept for a digest deeper than the attached design", {
  # A digest can record stages the attached design does not reach.
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  expect_no_error(frame_summary(s, detail = "pool"))

  rs <- samplyr:::stage_random_size(s, samplyr::get_frame_digest(s)$stages)
  expect_identical(rs[[2]], NA)
})

test_that("capped is NA where a shortfall cannot be read without the design", {
  # Without a design, only the absence of a shortfall is determinable.
  capped <- samplyr:::capped_from_shortfall(c(5, 10), c(10, 10), NA)
  expect_identical(capped, c(NA, FALSE))

  expect_identical(
    samplyr:::capped_from_shortfall(c(5, 10), c(10, 10), FALSE),
    c(TRUE, FALSE)
  )
  expect_identical(
    samplyr:::capped_from_shortfall(c(5, 10), c(10, 10), TRUE),
    c(FALSE, FALSE)
  )
})

test_that("pool detail reports the constant value of chance where one applies", {
  s <- set_frame_digest(fix_srs, digest_fixture_constant())
  fs <- frame_summary(s, detail = "pool")
  expect_equal(fs$chance, rep(1 / 3, 4))
  s <- set_frame_digest(fix_srs, digest_fixture_quantiles())
  fs <- frame_summary(s, detail = "pool")
  expect_true(is.na(fs$chance))
  expect_identical(fs$chance_status, "summarized")
})

test_that("pool-level realized sampling rates honor pool scope", {
  s <- set_frame_digest(
    fix_srs,
    digest_fixture_units(stage2_scope = "conditional")
  )
  fs <- frame_summary(s, detail = "pool")
  expect_true(all(is.na(fs$realized_sampling_rate[fs$stage == 2])))
  expect_equal(fs$realized_sampling_rate[fs$stage == 1], rep(2 / 6, 4))
})

## frame_summary: unit detail

test_that("unit detail reports the anonymous unit registry", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  fs <- frame_summary(s, detail = "unit")
  expect_named(
    fs,
    c(
      "stage",
      "pool_id",
      "unit_id",
      "unit_order",
      "chance",
      "is_certainty",
      "n_descendants",
      "is_selected",
      "n_hits"
    )
  )
  # Only stage 1 retained units. Stage 2 is constant storage.
  expect_identical(unique(fs$stage), 1L)
  expect_identical(nrow(fs), 24L)
  expect_identical(sum(fs$is_selected), 8L)
  expect_identical(
    fs$unit_id[fs$is_selected],
    c(1L, 2L, 7L, 8L, 13L, 14L, 19L, 20L)
  )
  expect_identical(fs$n_hits[fs$is_selected], rep(1L, 8))
  expect_identical(fs$n_descendants, rep(5L, 24))
})

test_that("unit detail errors for a stage without unit storage", {
  s <- set_frame_digest(fix_srs, digest_fixture_units())
  err <- expect_error(
    frame_summary(s, stages = 2, detail = "unit"),
    class = "samplyr_error_digest_no_units"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "^The digest of stage 2 does not"
  )

  # The stage ids give the plural, not the value of the first one.
  both <- digest_fixture_units()
  both$stages[[1]]$storage <- "constant"
  both$stages[[1]]$units <- NULL
  both$stages[[1]]$pools$chance <- 1 / 3
  s <- set_frame_digest(fix_srs, both, validate = FALSE)
  err <- expect_error(
    frame_summary(s, stages = 1:2, detail = "unit"),
    class = "samplyr_error_digest_no_units"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "^The digest of stages 1 and 2 do not"
  )
})

test_that("the errors on digest pools list and count the pools", {
  message_of <- function(digest) {
    err <- expect_error(
      samplyr:::validate_frame_digest(digest),
      class = "samplyr_error_digest_allocation"
    )
    gsub("\\s+", " ", cli::ansi_strip(conditionMessage(err)))
  }
  # Stage 1, two pools: the stage number used to give the plural.
  d <- digest_fixture_units()
  d$stages[[1]]$pools$n_realized[2:3] <- 7L
  expect_match(message_of(d), "N for pools 2 and 3 in a", fixed = TRUE)
  d <- digest_fixture_units()
  d$stages[[1]]$pools$n_expected[2:3] <- 3
  expect_match(
    message_of(d),
    "which is not the case for pools 2 and 3.",
    fixed = TRUE
  )
  expect_match(message_of(d), "Pool 2 has n_expected 3,", fixed = TRUE)
  # Quantile storage gives the mean of the quantiles times N.
  d <- digest_fixture_quantiles()
  d$stages[[1]]$pools$n_expected <- 10.5
  expect_no_error(samplyr:::validate_frame_digest(d))
  d$stages[[1]]$pools$n_expected <- 15
  expect_match(message_of(d), "the stored values give 10.2.", fixed = TRUE)
  d <- digest_fixture_units()
  d$stages[[1]]$pools$n_realized[2:3] <- 1L
  expect_match(message_of(d), "trace for pools 2 and 3.", fixed = TRUE)
  # Stage 2, one pool.
  d <- digest_fixture_units()
  d$stages[[2]]$pools$n_realized[2] <- 4L
  expect_match(message_of(d), "trace for pool 2.", fixed = TRUE)
})

test_that("unit detail is empty when no stage retained units", {
  s <- set_frame_digest(fix_srs, digest_fixture_quantiles())
  fs <- frame_summary(s, detail = "unit")
  expect_identical(nrow(fs), 0L)
  expect_named(
    fs,
    c(
      "stage",
      "pool_id",
      "unit_id",
      "unit_order",
      "chance",
      "is_certainty",
      "n_descendants",
      "is_selected",
      "n_hits"
    )
  )
})

test_that("every recorded frame must be referenced by a stage", {
  # Per-stage range checks alone would let every stage point at record 1.
  registers <- list(mf_schools(), mf_classes(), mf_students())
  digest <- samplyr::exante_digest(mf_design(), registers)
  expect_no_error(samplyr:::validate_frame_digest(digest))

  broken <- digest
  for (k in seq_along(broken$stages)) {
    broken$stages[[k]]$frame_ref <- 1L
  }
  err <- expect_error(
    samplyr:::validate_frame_digest(broken),
    class = "samplyr_error_digest_frame_ref"
  )
  expect_match(cli::ansi_strip(conditionMessage(err)), "referenced by no stage")

  # One orphan is as much a defect as two.
  one_orphan <- digest
  one_orphan$stages[[3]]$frame_ref <- 2L
  expect_error(
    samplyr:::validate_frame_digest(one_orphan),
    class = "samplyr_error_digest_frame_ref"
  )

  # A shared hierarchy is one record referenced by every stage.
  expect_no_error(
    samplyr:::validate_frame_digest(
      samplyr::exante_digest(mf_design(), mf_hierarchy())
    )
  )
})

test_that("a partial digest may record frames its dropped stages used", {
  # A replicated run keeps the common stage prefix and every frame record.
  registers <- list(mf_schools(), mf_classes(), mf_students())
  digest <- samplyr::exante_digest(mf_design(), registers)

  trimmed <- digest
  trimmed$stages <- trimmed$stages[1:2]
  trimmed$status <- "partial"
  expect_no_error(samplyr:::validate_frame_digest(trimmed))

  trimmed$status <- "complete"
  expect_error(
    samplyr:::validate_frame_digest(trimmed),
    class = "samplyr_error_digest_frame_ref"
  )
})

## Printing a digest

test_that("a returned digest prints one row per stage and stays a list", {
  withr::local_options(width = 80, cli.width = 80)
  frame <- data.frame(
    ea = rep(1:60, each = 25),
    hh = 1:1500,
    size = rep(5 + 1:60 %% 7, each = 25)
  )
  design <- sampling_design() |>
    add_stage(label = "EA") |>
    cluster_by(ea) |>
    draw(n = 6, method = "pps_chromy", mos = size) |>
    add_stage(label = "Household") |>
    draw(n = 4)
  first <- sampling_design() |>
    add_stage(label = "EA") |>
    cluster_by(ea) |>
    draw(n = 6, method = "pps_sps", mos = size)
  sample <- execute(design, frame, seed = 1)

  recorded <- get_frame_digest(sample)
  expect_s3_class(recorded, "samplyr_frame_digest")
  expect_type(recorded, "list")
  lines <- capture.output(out <- withVisible(print(recorded)))
  expect_false(out$visible)
  expect_identical(out$value, recorded)
  expect_lt(length(lines), 12)
  expect_match(lines, "status \"complete\"", fixed = TRUE, all = FALSE)
  expect_match(
    lines,
    "^ *1 +cluster +1 +60 +6 +expected hits, exact$",
    all = FALSE
  )
  expect_match(
    lines,
    "^ *2 +element +6 +150 +24 +inclusion probabilities, exact$",
    all = FALSE
  )

  # A preview has no selection, and a unit count of its own.
  preview <- exante_digest(first, frame)
  expect_s3_class(preview, "samplyr_frame_digest")
  lines <- capture.output(print(preview))
  expect_match(lines, "without a selection", all = FALSE)
  expect_no_match(lines, "selected")
  expect_match(
    lines,
    "^ *1 +cluster +1 +60 +inclusion probabilities, approximate$",
    all = FALSE
  )

  sample$.weight <- sample$.weight * 2
  expect_match(
    capture.output(print(get_frame_digest(sample))),
    "status \"invalidated\"",
    fixed = TRUE,
    all = FALSE
  )

  expect_identical(capture.output(print(recorded)), format(recorded))
  expect_error(format(recorded, digits = 2), class = "rlib_error_dots_nonempty")

  # A part of a digest prints as the list it is.
  expect_identical(format(recorded["status"]), c(status = "complete"))
  expect_identical(
    capture.output(print(recorded["status"])),
    capture.output(print(list(status = "complete")))
  )
  expect_no_error(capture.output(print(recorded[0])))
  expect_null(get_frame_digest(frame))
})

test_that("the class of a returned digest is not stored or written", {
  frame <- data.frame(id = 1:50, g = rep(c("a", "b"), 25))
  design <- sampling_design() |>
    stratify_by(g) |>
    draw(n = 5)
  sample <- execute(design, frame, seed = 1)
  stored <- attr(sample, "metadata")$frame_digest
  expect_identical(class(stored), "list")
  expect_identical(stored, unclass(get_frame_digest(sample)))

  # Executions that build on an earlier record store a plain list too.
  panels <- execute(design, frame, seed = 1, panels = 2)
  expect_identical(class(attr(panels, "metadata")$frame_digest), "list")
  stack <- execute(design, frame, seed = 1, reps = 2)
  expect_identical(class(attr(stack, "metadata")$frame_digest), "list")

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = frame)
  receipt <- attr(read_design(path), "execution")$frame_digest
  expect_false(inherits(receipt, "samplyr_frame_digest"))
})
