test_that("on_capped is kept by a write and a read, and is warn when absent", {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3, on_capped = "error")
  path <- withr::local_tempfile(fileext = ".json")
  write_design(design, path)
  restored <- read_design(path)
  expect_identical(restored$stages[[1]]$draw_spec$on_capped, "warn")
  expect_identical(restored$stages[[2]]$draw_spec$on_capped, "error")
  # Only the strict stage writes the field, so a default design file stays
  # readable by a reader that predates it.
  expect_identical(sum(grepl('"on_capped"', readLines(path), fixed = TRUE)), 1L)

  text <- paste(readLines(path), collapse = "\n")
  # Drop the field with the comma before it, so the JSON stays valid.
  text <- gsub(',\\s*"on_capped": "[a-z]+"', "", text, perl = TRUE)
  expect_false(grepl("on_capped", text, fixed = TRUE))
  writeLines(text, path)
  absent <- read_design(path)
  expect_identical(absent$stages[[2]]$draw_spec$on_capped, "warn")
})

## write_design() / read_design() / design_json()

test_that("a simple design is the same after a write and a read", {
  design <- sampling_design(title = "Simple") |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 40)

  path <- withr::local_tempfile(fileext = ".json")
  expect_invisible(write_design(design, path))
  restored <- read_design(path)

  expect_s3_class(restored, "sampling_design")
  expect_equal(restored$title, "Simple")
  expect_equal(restored$stages[[1]]$strata$vars, "stratum")
  expect_equal(restored$stages[[1]]$strata$alloc, "proportional")
  expect_equal(restored$stages[[1]]$draw_spec$n, 40)

  s1 <- execute(design, test_frame, seed = 42)
  s2 <- execute(restored, test_frame, seed = 42)
  expect_equal(s2$id, s1$id)
  expect_equal(s2$.weight, s1$.weight)
})

test_that("a path ending in .gz is written compressed and reads back the same", {
  design <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2)
  sample <- execute(design, test_frame, seed = 42)

  plain <- withr::local_tempfile(fileext = ".json")
  packed <- withr::local_tempfile(fileext = ".json.gz")
  write_design(sample, plain, frame = test_frame)
  write_design(sample, packed, frame = test_frame)

  expect_identical(readBin(packed, "raw", 2L), as.raw(c(0x1f, 0x8b)))
  expect_identical(readLines(gzfile(packed)), readLines(plain))
  expect_identical(read_design(packed), read_design(plain))
  replayed <- replay_design(read_design(packed), test_frame)
  expect_identical(replayed$cluster, sample$cluster)
  expect_identical(replayed$.weight, sample$.weight)
})

test_that("balanced method alias serializes as canonical cube", {
  design <- sampling_design() |>
    draw(n = 10, method = "balanced", aux = y)
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )
  restored <- read_design(design_json(design))

  expect_identical(restored$stages[[1]]$draw_spec$method, "cube")
  expect_identical(
    payload$design$stages[[1]]$draw$method$id,
    "cube_balanced"
  )
  expect_identical(
    payload$tools$samplyr$design$stages[[1]]$method$name,
    "cube"
  )
})

test_that("a multi-stage design is the same after a write and a read", {
  strata <- c("A", "B", "C", "D")
  design <- sampling_design(title = "Complex") |>
    add_stage(label = "Clusters") |>
    stratify_by(
      stratum,
      alloc = "optimal",
      variance = data.frame(stratum = strata, var = c(1.2, 0.8, 1, 1)),
      cost = data.frame(stratum = strata, cost = c(1, 2, 1, 2))
    ) |>
    cluster_by(cluster) |>
    draw(
      n = 8,
      method = "pps_brewer",
      mos = mos,
      min_n = 1,
      control = c(desc(mos), stratum)
    ) |>
    add_stage(label = "Units") |>
    draw(n = 2, on_empty = "warn")

  path <- withr::local_tempfile(fileext = ".json")
  write_design(design, path)
  restored <- read_design(path)

  expect_length(restored$stages, 2)
  stage1 <- restored$stages[[1]]
  expect_equal(stage1$label, "Clusters")
  expect_equal(stage1$strata$alloc, "optimal")
  expect_equal(stage1$strata$variance$var, c(1.2, 0.8, 1, 1))
  expect_equal(stage1$strata$cost$cost, c(1, 2, 1, 2))
  expect_equal(stage1$clusters$vars, "cluster")
  expect_equal(stage1$draw_spec$mos, "mos")
  expect_equal(stage1$draw_spec$min_n, 1)
  expect_equal(restored$stages[[2]]$draw_spec$on_empty, "warn")

  s1 <- execute(design, test_frame, seed = 7)
  s2 <- execute(restored, test_frame, seed = 7)
  expect_equal(s2$id, s1$id)
  expect_equal(s2$.weight, s1$.weight)
})

test_that("sample sizes as named vectors and data frames are kept by a write and a read", {
  design_named <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(A = 5, B = 10, C = 5, D = 10))

  restored <- read_design(design_json(design_named))
  expect_equal(
    restored$stages[[1]]$draw_spec$n,
    c(A = 5, B = 10, C = 5, D = 10)
  )

  design_df <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = data.frame(stratum = c("A", "B"), n = c(5L, 7L)))

  restored_df <- read_design(design_json(design_df))
  n_spec <- restored_df$stages[[1]]$draw_spec$n
  expect_s3_class(n_spec, "data.frame")
  expect_equal(n_spec$stratum, c("A", "B"))
  expect_equal(n_spec$n, c(5, 7))
})

test_that("a date-time stratum key reads back from a design file", {
  t0 <- as.POSIXct("2026-01-01", tz = "UTC")
  frame <- data.frame(id = 1:300, tm = t0 + rep(c(0, 0.5, 7200), each = 100))
  keys <- unique(frame$tm)
  designs <- list(
    n = sampling_design() |>
      stratify_by(tm) |>
      draw(n = data.frame(tm = keys, n = 2:4)),
    n_whole = sampling_design() |>
      stratify_by(tm) |>
      draw(n = data.frame(tm = keys, n = c(2, Inf, 3))),
    frac = sampling_design() |>
      stratify_by(tm) |>
      draw(frac = data.frame(tm = keys, frac = c(0.02, 0.03, 0.04))),
    variance = sampling_design() |>
      stratify_by(
        tm,
        alloc = "neyman",
        variance = data.frame(tm = keys, var = 1:3)
      ) |>
      draw(n = 9)
  )
  for (name in names(designs)) {
    json <- design_json(designs[[name]])
    # Midnight is the date alone and the half second is kept.
    expect_match(json, '"2026-01-01"', fixed = TRUE, label = name)
    expect_match(json, '"2026-01-01 00:00:00.5"', fixed = TRUE, label = name)
    expect_match(json, '"2026-01-01 02:00:00"', fixed = TRUE, label = name)
    direct <- execute(designs[[name]], frame, seed = 1)
    restored <- execute(read_design(json), frame, seed = 1)
    expect_identical(restored$id, direct$id, label = name)
    expect_identical(restored$.weight, direct$.weight, label = name)
  }
  expect_identical(nrow(execute(designs$n, frame, seed = 1)), 9L)
})

test_that("control expressions are kept by a write and a read, and the order is the same", {
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      n = 12,
      method = "systematic",
      control = c(stratum, desc(mos), serp(cluster, y))
    )

  json <- design_json(design)
  payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  control_json <- payload$design$stages[[1]]$draw$control

  expect_equal(payload$format_version, 6)
  expect_equal(
    control_json,
    list(
      list(type = "ascending", variables = list("stratum")),
      list(type = "descending", variables = list("mos")),
      list(type = "serpentine", variables = list("cluster", "y"))
    )
  )
  expect_false(grepl("serp\\(", json))
  expect_false(grepl("desc\\(", json))

  restored <- read_design(json)
  control <- restored$stages[[1]]$draw_spec$control
  expect_length(control, 3)
  expect_true(all(vapply(control, rlang::is_quosure, logical(1))))
  expect_equal(
    vapply(control, rlang::as_label, character(1)),
    c("stratum", "desc(mos)", "serp(cluster, y)")
  )

  s1 <- execute(design, test_frame, seed = 11)
  s2 <- execute(restored, test_frame, seed = 11)
  expect_equal(s2$id, s1$id)
})

test_that("write_design() rejects control expressions outside the allowlist", {
  design <- sampling_design() |>
    draw(n = 5, control = c(mos * 2))

  expect_error(
    design_json(design),
    "Cannot serialize the control expression",
    class = "samplyr_error_serialize_unsupported"
  )
})

test_that("read_design() rejects unknown declarative control types", {
  design <- sampling_design() |>
    draw(n = 5, method = "systematic", control = c(mos))
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )
  payload$design$stages[[1]]$draw$control[[1]]$type <- "system"
  bad <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")

  expect_error(
    read_design(bad),
    "draw/control/0/type",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("namespaced control calls are rejected when writing", {
  design <- sampling_design() |>
    draw(n = 5, method = "systematic", control = c(dplyr::desc(mos)))

  expect_error(
    design_json(design),
    "Cannot serialize the control expression",
    class = "samplyr_error_serialize_unsupported"
  )
})

test_that("control variables are always treated as data", {
  design <- sampling_design() |>
    draw(n = 5, method = "systematic", control = c(mos))
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )
  literal_name <- 'system("echo pwned")'
  payload$design$stages[[1]]$draw$control[[1]]$variables <- list(literal_name)
  json <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")

  restored <- read_design(json)
  expr <- rlang::quo_get_expr(
    restored$stages[[1]]$draw_spec$control[[1]]
  )
  expect_true(rlang::is_symbol(expr))
  expect_identical(as.character(expr), literal_name)
})

test_that("sampling methods have a portable descriptor and samplyr mapping", {
  design <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = mos)
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )

  common <- payload$design$stages[[1]]$draw$method
  expect_equal(
    common$id,
    "generalized_brewer_probability_proportional_to_size"
  )
  expect_equal(common$family, "probability_proportional_to_size")
  expect_equal(common$algorithm, "generalized_brewer")
  expect_equal(common$replacement, "without_replacement")
  expect_equal(common$sample_size, "fixed")
  expect_equal(common$probability_type, "unequal")
  expect_equal(common$standards[[1]]$vocabulary, "DDI SamplingProcedure")
  expect_equal(common$standards[[1]]$code, "Probability")

  native <- payload$tools$samplyr$design$stages[[1]]$method
  expect_equal(native$name, "pps_brewer")
  expect_equal(payload$tools$samplyr$language$name, "R")
})

test_that("portable frame metadata is separated from R metadata", {
  design <- sampling_design() |>
    draw(n = 2)
  frame <- data.frame(
    id = 1:4,
    group = factor(c("a", "a", "b", "b")),
    date = as.Date("2026-01-01") + 0:3
  )
  payload <- jsonlite::fromJSON(
    design_json(design, frame = frame),
    simplifyVector = FALSE
  )

  portable <- payload$frame$fingerprint
  expect_equal(portable$row_count, 4)
  expect_equal(
    vapply(portable$columns, `[[`, character(1), "type"),
    c("integer", "categorical", "date")
  )
  expect_null(portable$name)
  expect_null(portable$hash)

  native <- payload$tools$samplyr$frame
  expect_equal(native$source$kind, "r_expression")
  expect_equal(native$source$value, "frame")
  expect_equal(native$hash$algorithm, "rlang::hash")
  expect_equal(native$columns[[2]]$class, list("factor"))
})

test_that("all built-in methods have unique common mappings", {
  dictionary <- sampling_method_dictionary()

  expect_setequal(names(dictionary), builtin_methods)
  ids <- vapply(dictionary, `[[`, character(1), "id")
  expect_identical(anyDuplicated(ids), 0L)
  expect_true(all(vapply(
    dictionary,
    function(x) {
      all(
        c(
          "id",
          "family",
          "algorithm",
          "replacement",
          "sample_size",
          "probability_type",
          "ddi"
        ) %in%
          names(x)
      )
    },
    logical(1)
  )))

  published <- jsonlite::fromJSON(
    system.file(
      "schema",
      "sampling-methods-v3.json",
      package = "samplyr",
      mustWork = TRUE
    ),
    simplifyVector = FALSE
  )
  expect_equal(published$id, method_vocabulary_id)
  expect_equal(published$version, method_vocabulary_version)
  published_names <- vapply(
    published$methods,
    function(x) x$implementations$samplyr,
    character(1)
  )
  published_ids <- vapply(published$methods, `[[`, character(1), "id")
  expect_equal(
    setNames(published_ids, published_names)[names(dictionary)],
    ids
  )
})

test_that("common-only methods from another tool map into samplyr", {
  design <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = mos)
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )
  payload$tools$samplyr <- NULL
  payload$tools$other_sampler <- list(
    version = "1.0",
    language = list(name = "Python", version = "3.14")
  )
  foreign_json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null"
  )

  restored <- read_design(foreign_json)
  expect_identical(
    restored$stages[[1]]$draw_spec$method,
    "pps_brewer"
  )

  reencoded <- jsonlite::fromJSON(
    design_json(restored),
    simplifyVector = FALSE
  )
  expect_equal(reencoded$tools$other_sampler, payload$tools$other_sampler)
  expect_equal(
    reencoded$tools$samplyr$design$stages[[1]]$method$name,
    "pps_brewer"
  )
})

test_that("common and samplyr method metadata cannot contradict", {
  design <- sampling_design() |>
    draw(n = 5, method = "pps_brewer", mos = mos)
  payload <- jsonlite::fromJSON(
    design_json(design),
    simplifyVector = FALSE
  )
  payload$tools$samplyr$design$stages[[1]]$method$name <- "srswor"
  bad <- jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null")

  expect_error(
    read_design(bad),
    "methods disagree",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("write_design() warns when the sample was executed without a seed", {
  design <- sampling_design() |>
    draw(n = 10)
  smpl <- execute(design, test_frame)

  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(smpl, path, frame = test_frame),
    "without a seed",
    class = "samplyr_warning_receipt_no_seed"
  )

  receipt <- attr(read_design(path), "execution")
  expect_null(receipt$seed)
  expect_equal(receipt$n_selected, 10)
})

test_that("write_design() warns when a receipt has no frame fingerprint", {
  sample <- sampling_design() |>
    draw(n = 10) |>
    execute(test_frame, seed = 3)
  path <- withr::local_tempfile(fileext = ".json")

  expect_warning(
    write_design(sample, path),
    "without a frame fingerprint",
    class = "samplyr_warning_no_fingerprint"
  )
})

test_that("the fingerprints written with frame cover every call of a chain", {
  phase1 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 30) |>
    execute(bfa_eas, seed = 7)
  phase2 <- sampling_design() |> draw(n = 60) |> execute(phase1, seed = 8)
  # The digest describes phase 2 only, so the receipt requires the frame.
  expect_warning(
    design_json(phase2),
    "without a frame fingerprint",
    class = "samplyr_warning_no_fingerprint"
  )
  receipt <- read_design(design_json(phase2, frame = bfa_eas))
  expect_error(
    replay_design(receipt, bfa_eas[-(1:2000), ]),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_identical(replay_design(receipt, bfa_eas)$ea_id, phase2$ea_id)
})

test_that("design files record frame requirements and fingerprint", {
  design <- sampling_design() |>
    add_stage(label = "PSU") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 4, method = "pps_brewer", mos = mos, control = c(y)) |>
    add_stage() |>
    draw(n = 2)

  restored <- read_design(design_json(design, frame = test_frame))
  info <- attr(restored, "frame_info")

  reqs <- vapply(info$required_variables, `[[`, character(1), "name")
  roles <- vapply(info$required_variables, `[[`, character(1), "role")
  expect_setequal(reqs, c("stratum", "cluster", "mos", "y"))
  expect_setequal(roles, c("strata", "clusters", "mos", "control"))

  fp <- info$fingerprint
  expect_equal(fp$name, "test_frame")
  expect_equal(fp$nrow, nrow(test_frame))
  col_names <- vapply(fp$columns, `[[`, character(1), "name")
  expect_equal(col_names, names(test_frame))

  # the content hash sees columns by name, not the wrapper or its order
  expect_equal(fp$hash, frame_content_hash(test_frame))
  expect_equal(fp$hash, frame_content_hash(as.data.frame(test_frame)))
  expect_equal(
    fp$hash,
    frame_content_hash(test_frame[, rev(names(test_frame))])
  )
  edited <- test_frame
  edited$y[1] <- edited$y[1] + 1
  expect_false(identical(fp$hash, frame_content_hash(edited)))
})

test_that("saving a tbl_sample records a receipt that reproduces the sample", {
  design <- sampling_design() |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 20)
  sample <- execute(design, test_frame, seed = 99)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = test_frame)
  restored <- read_design(path)

  receipt <- attr(restored, "execution")
  expect_equal(receipt$seed, 99)
  expect_equal(unlist(receipt$stages_executed), 1L)
  expect_equal(receipt$n_selected, nrow(sample))

  recorded_environment <- attr(
    restored,
    "design_tools"
  )$samplyr$execution$environment
  expect_equal(
    recorded_environment,
    attr(sample, "metadata")$execution_environment
  )
  expect_named(
    recorded_environment$rng,
    c("kind", "normal_kind", "sample_kind")
  )

  replay <- execute(restored, test_frame, seed = receipt$seed)
  expect_equal(replay$id, sample$id)
  expect_equal(replay$.weight, sample$.weight)
})

test_that("the execution record names the loaded versions as before", {
  recorded <- capture_execution_environment()$packages
  for (pkg in c("samplyr", "sondage", "svyplan")) {
    expect_identical(recorded[[pkg]], as.character(utils::packageVersion(pkg)))
  }
  # A version with a dash is written with dots, as packageVersion() does.
  skip_if_not_installed("Matrix")
  loadNamespace("Matrix")
  expect_identical(
    loaded_version("Matrix"),
    as.character(utils::packageVersion("Matrix"))
  )
})

test_that("read_design() validates format and version", {
  expect_error(
    read_design('{"format": "something/else", "format_version": 1}'),
    "The file has format \"something/else\"",
    class = "samplyr_error_design_file_malformed"
  )
  expect_error(
    read_design('{"format_version": 1}'),
    "not a samplyr design file",
    class = "samplyr_error_design_file_malformed"
  )
  expect_error(
    read_design('{"format": "samplyr/design", "format_version": 999}'),
    "must be 6",
    class = "samplyr_error_design_file_unsupported"
  )
  expect_error(
    read_design('{"format": "samplyr/design", "format_version": 6}'),
    "design.stages",
    class = "samplyr_error_design_file_malformed"
  )
  expect_error(
    read_design("not json at all {"),
    "not valid JSON",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("read_design() rejects an allocation input that stratify_by() rejects", {
  frame <- data.frame(id = 1:300, h = rep(c("a", "b", "c"), each = 100))
  by_h <- function(col, values) {
    stats::setNames(data.frame(c("a", "b", "c"), values), c("h", col))
  }
  designs <- list(
    var = sampling_design() |>
      stratify_by(h, alloc = "neyman", variance = by_h("var", 1:3)) |>
      draw(n = 9),
    cost = sampling_design() |>
      stratify_by(
        h,
        alloc = "optimal",
        variance = by_h("var", 1:3),
        cost = by_h("cost", 1:3)
      ) |>
      draw(n = 9),
    cv = sampling_design() |>
      stratify_by(
        h,
        alloc = "power",
        cv = by_h("cv", c(0.1, 0.2, 0.3)),
        importance = by_h("importance", 1:3)
      ) |>
      draw(n = 9),
    importance = sampling_design() |>
      stratify_by(
        h,
        alloc = "proportional",
        importance = by_h("importance", 1:3)
      ) |>
      draw(n = 9)
  )
  second <- c(var = "2", cost = "2", cv = "0.2", importance = "2")
  for (col in names(designs)) {
    json <- design_json(designs[[col]])
    # The previews read the file's table as execute() does.
    expect_true(validate_frame(read_design(json), frame), label = col)
    lost <- sub(
      paste0('"', col, '":', second[[col]], "}"),
      paste0('"', col, '":null}'),
      json,
      fixed = TRUE
    )
    expect_false(identical(lost, json), label = col)
    expect_error(
      read_design(lost),
      paste0('The "', col, '" column of'),
      fixed = TRUE,
      class = "samplyr_error_aux_non_finite_values",
      label = col
    )
  }
})

test_that("read_design() rejects URLs and does not read remote files", {
  expect_error(
    read_design("https://example.com/design.json"),
    "not a URL",
    class = "samplyr_error_serialize_argument"
  )
  expect_error(
    read_design("http://example.com/design.json"),
    "not a URL",
    class = "samplyr_error_serialize_argument"
  )
  expect_error(
    read_design("ftp://example.com/design.json"),
    "not a URL",
    class = "samplyr_error_serialize_argument"
  )
  # Windows drive paths are not URL-shaped
  expect_error(
    read_design("C:/no/such/design.json"),
    "existing file",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("read_design() errors cleanly on a missing file", {
  expect_error(
    read_design("no/such/design.json"),
    "not valid JSON or a path to an existing file",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("write_design() validates its inputs", {
  design <- sampling_design() |>
    draw(n = 5)

  expect_error(
    write_design(list(), "x.json"),
    "must be a",
    class = "samplyr_error_design_expected"
  )
  expect_error(
    write_design(design, c("a", "b")),
    "single file path",
    class = "samplyr_error_serialize_argument"
  )
  path <- withr::local_tempfile(fileext = ".json")
  expect_error(
    write_design(design, path, frame = "not a frame"),
    "must be a data frame",
    class = "samplyr_error_frame_not_data_frame"
  )
})

## Complete receipts and replay_design()

# The replay contract: full equality of the returned sample except
# the execution timestamp.
sans_timestamp <- function(x) {
  meta <- attr(x, "metadata")
  meta$executed_at <- NULL
  attr(x, "metadata") <- meta
  x
}

sample_data <- function(x) {
  out <- as.data.frame(x)
  attributes(out) <- attributes(out)[c("names", "class", "row.names")]
  out
}

test_that("replay_design() reproduces a panelized sample including .panel", {
  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(test_frame, seed = 11, panels = 4)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = test_frame)
  restored <- read_design(path)

  receipt <- attr(restored, "execution")
  expect_equal(receipt$panels, 4L)

  replay <- replay_design(restored, test_frame)
  expect_true(".panel" %in% names(replay))
  expect_identical(sample_data(replay), sample_data(sample))
})

test_that("replay_design() reproduces a partial-stage execution", {
  stage1 <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    add_stage("Units") |>
    draw(n = 2) |>
    execute(test_frame, stages = 1, seed = 5)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(stage1, path, frame = test_frame)

  replay <- replay_design(read_design(path), test_frame)
  expect_identical(get_stages_executed(replay), 1L)
  expect_identical(sample_data(replay), sample_data(stage1))
})

test_that("replay_design() reproduces a replicated execution", {
  reps <- sampling_design() |>
    draw(n = 5) |>
    execute(test_frame, seed = 3, reps = 4)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(reps, path, frame = test_frame)
  receipt <- attr(read_design(path), "execution")
  expect_equal(receipt$reps, 4L)
  expect_equal(
    unlist(receipt$replicate_seeds),
    c(721735354L, 1653298151L, 438540986L, 535251819L)
  )

  replay <- replay_design(read_design(path), test_frame)
  expect_identical(replay$.replicate, reps$.replicate)
  expect_identical(sample_data(replay), sample_data(reps))
})

test_that("replay_design() accepts a tbl_sample directly", {
  sample <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 12) |>
    execute(test_frame, seed = 21, panels = 3)

  replay <- replay_design(sample, test_frame)
  expect_identical(sans_timestamp(replay), sans_timestamp(sample))
})

test_that("replay_design() restores the execution-time RNG configuration", {
  old_kind <- RNGkind()
  on.exit(do.call(RNGkind, as.list(old_kind)), add = TRUE)

  RNGkind(kind = "L'Ecuyer-CMRG")
  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(test_frame, seed = 31)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = test_frame)

  RNGkind(kind = "Mersenne-Twister")
  caller_kind <- RNGkind()
  replay <- replay_design(read_design(path), test_frame)

  expect_identical(sample_data(replay), sample_data(sample))
  expect_identical(RNGkind(), caller_kind)
})

test_that("replay_design() warns when execution versions differ", {
  sample <- sampling_design() |>
    draw(n = 10) |>
    execute(test_frame, seed = 4)
  payload <- jsonlite::fromJSON(
    design_json(sample, frame = test_frame),
    simplifyVector = FALSE
  )
  payload$tools$samplyr$execution$environment$packages$samplyr <- "0.0.0"
  # The writer's settings, since default digits truncate the digest's values.
  json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )

  expect_warning(
    replay_design(read_design(json), test_frame),
    "samplyr: recorded 0.0.0",
    class = "samplyr_warning_replay_environment"
  )
})

test_that("replay_design() requires recorded custom methods", {
  toy_method <- function(pik, n = NULL, prn = NULL, ...) {
    order(pik, decreasing = TRUE)[seq_len(n)]
  }
  sondage::register_method(
    "serialize_wor",
    "wor",
    sample_fn = toy_method,
    probabilities = "exact"
  )
  on.exit(
    if (sondage::is_registered_method("serialize_wor")) {
      sondage::unregister_method("serialize_wor")
    },
    add = TRUE
  )

  sample <- sampling_design() |>
    draw(n = 10, method = "pps_serialize_wor", mos = mos) |>
    execute(test_frame, seed = 8)
  json <- design_json(sample, frame = test_frame)
  sondage::unregister_method("serialize_wor")

  expect_error(
    replay_design(read_design(json), test_frame),
    class = "samplyr_error_replay_method_unregistered"
  )
})

test_that("a continuation receipt replays every call behind it", {
  stage1 <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    add_stage("Units") |>
    draw(n = 2) |>
    execute(test_frame, stages = 1, seed = 5)
  full <- execute(stage1, test_frame, seed = 6)

  path <- withr::local_tempfile(fileext = ".json")
  expect_no_warning(write_design(full, path, frame = test_frame))
  receipt <- attr(read_design(path), "execution")
  expect_true(isTRUE(receipt$chained))
  expect_identical(receipt$transition, "continuation")
  expect_length(receipt[["earlier_calls"]], 1L)
  expect_identical(receipt[["earlier_calls"]][[1]]$seed, 5L)

  expect_identical(
    lapply(
      as.data.frame(replay_design(read_design(path), test_frame)),
      identity
    ),
    lapply(as.data.frame(full), identity)
  )
  expect_identical(
    lapply(as.data.frame(replay_design(full, test_frame)), identity),
    lapply(as.data.frame(full), identity)
  )
})

test_that("a receipt without its earlier calls cannot be replayed, and the error lists the steps", {
  skip_if_slow()
  # A file written before receipts recorded their earlier calls.
  strip_calls <- function(path) {
    payload <- jsonlite::fromJSON(path, simplifyVector = FALSE)
    payload$execution[c("earlier_calls", "transition")] <- NULL
    jsonlite::write_json(
      payload,
      path,
      auto_unbox = TRUE,
      digits = NA,
      null = "null",
      pretty = TRUE
    )
    path
  }

  # A continuation: replay the earlier receipt, then use the error's seed.
  design <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    add_stage("Units") |>
    draw(n = 2)
  stage1 <- execute(design, test_frame, stages = 1, seed = 5)
  first_path <- withr::local_tempfile(fileext = ".json")
  write_design(stage1, first_path, frame = test_frame)
  full <- execute(stage1, test_frame, seed = 6)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(full, path, frame = test_frame)
  strip_calls(path)

  refusal <- tryCatch(
    replay_design(read_design(path), test_frame),
    error = identity
  )
  expect_s3_class(refusal, "samplyr_error_receipt_chained")
  expect_identical(refusal$seed, 6L)
  expect_identical(refusal$stages, 2L)
  expect_match(conditionMessage(refusal), "seed = 6, stages = 2", fixed = TRUE)
  earlier <- replay_design(read_design(first_path), test_frame)
  again <- execute(
    earlier,
    test_frame,
    seed = refusal$seed,
    stages = refusal$stages
  )
  expect_identical(
    lapply(as.data.frame(again), identity),
    lapply(as.data.frame(full), identity)
  )

  # A second phase: replay the first, then run the phase design on it.
  phase1 <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 6) |>
    execute(test_frame, seed = 3)
  phase1_path <- withr::local_tempfile(fileext = ".json")
  write_design(phase1, phase1_path, frame = test_frame)
  design2 <- sampling_design() |> draw(n = 5)
  phase2 <- execute(design2, phase1, seed = 4)
  phase2_path <- withr::local_tempfile(fileext = ".json")
  write_design(phase2, phase2_path, frame = test_frame)
  strip_calls(phase2_path)
  refusal <- tryCatch(
    replay_design(read_design(phase2_path), phase1),
    error = identity
  )
  expect_match(
    conditionMessage(refusal),
    "execute(design, earlier, seed = 4)",
    fixed = TRUE
  )
  earlier <- replay_design(read_design(phase1_path), test_frame)
  again <- execute(design2, earlier, seed = refusal$seed)
  expect_identical(
    lapply(as.data.frame(again), identity),
    lapply(as.data.frame(phase2), identity)
  )
})

test_that("a continuation of a modified sample cannot be replayed", {
  stage1 <- sampling_design() |>
    add_stage("Clusters") |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    add_stage("Units") |>
    draw(n = 2) |>
    execute(test_frame, stages = 1, seed = 5)
  edited <- stage1[stage1$cluster != stage1$cluster[1], ]
  full <- suppressWarnings(
    execute(edited, test_frame, seed = 6),
    classes = "samplyr_warning_modified_sample"
  )

  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(full, path, frame = test_frame),
    "was modified after its execution",
    class = "samplyr_warning_receipt_chained"
  )
  receipt <- attr(read_design(path), "execution")
  expect_null(receipt[["earlier_calls"]])
  expect_true(receipt$earlier_modified)
  # The continuation's own rows are as executed.
  expect_null(receipt$modified)
  refusal <- tryCatch(
    replay_design(read_design(path), test_frame),
    error = identity
  )
  expect_s3_class(refusal, "samplyr_error_receipt_chained")
  expect_match(
    conditionMessage(refusal),
    "Keep that modified sample",
    fixed = TRUE
  )
  # Following the advice on the kept sample reproduces the result.
  again <- suppressWarnings(
    execute(
      edited,
      test_frame,
      seed = refusal$seed,
      stages = refusal$stages
    ),
    classes = "samplyr_warning_modified_sample"
  )
  expect_identical(
    lapply(as.data.frame(again), identity),
    lapply(as.data.frame(full), identity)
  )
})

test_that("a two-phase receipt contains the design of the first phase", {
  phase1 <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 6) |>
    execute(test_frame, seed = 1)
  phase2 <- sampling_design() |>
    cluster_by(cluster) |>
    draw(n = 3) |>
    execute(phase1, seed = 2)

  path <- withr::local_tempfile(fileext = ".json")
  expect_no_warning(write_design(phase2, path, frame = test_frame))
  receipt <- attr(read_design(path), "execution")
  expect_true(isTRUE(receipt$chained))
  expect_identical(receipt$transition, "phase")
  earlier <- receipt[["earlier_calls"]][[1]]
  expect_identical(earlier$transition, "start")
  expect_identical(earlier$design$stages[[1]]$draw$n, 6L)

  replayed <- replay_design(read_design(path), test_frame)
  expect_identical(
    lapply(as.data.frame(replayed), identity),
    lapply(as.data.frame(phase2), identity)
  )
  # The first phase is rebuilt too, with its own design.
  expect_identical(
    lapply(
      as.data.frame(attr(replayed, "metadata")$prev_phase$sample),
      identity
    ),
    lapply(as.data.frame(phase1), identity)
  )
})

test_that("a sample is rejected as the frame of a call that was drawn from a frame", {
  phase1 <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 30) |>
    execute(bfa_eas, seed = 7)
  phase2 <- sampling_design() |> draw(n = 60) |> execute(phase1, seed = 8)
  two_stage <- sampling_design() |>
    add_stage() |>
    cluster_by(region) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 5)
  stage1 <- execute(two_stage, bfa_eas, stages = 1, seed = 1)
  continued <- execute(stage1, bfa_eas, seed = 2)
  # A one-call receipt, a new phase and a continuation all start on a frame.
  cases <- list(
    single = list(x = phase1, frame = phase1),
    phase = list(x = phase2, frame = phase1),
    continuation = list(x = continued, frame = stage1)
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    expect_error(
      design_json(case$x, frame = case$frame),
      class = "samplyr_error_replay_phase_frame",
      label = name
    )
    receipt <- read_design(design_json(case$x, frame = bfa_eas))
    expect_error(
      replay_design(receipt, case$frame),
      class = "samplyr_error_replay_phase_frame",
      label = name
    )
    expect_identical(
      replay_design(receipt, bfa_eas)$ea_id,
      case$x$ea_id,
      label = name
    )
  }
  expect_error(
    replay_design(phase1, phase1),
    class = "samplyr_error_replay_phase_frame"
  )
  # A design file is not a record of a call, so a sample is its frame.
  expect_no_error(design_json(sampling_design() |> draw(n = 5), frame = phase1))
})

chain_design <- function() {
  sampling_design() |>
    add_stage("Clusters") |>
    stratify_by(stratum) |>
    cluster_by(cluster) |>
    draw(n = 2) |>
    add_stage("Units") |>
    draw(n = 2)
}

expect_replays <- function(x, frame, replay_frame = frame) {
  path <- withr::local_tempfile(
    fileext = ".json",
    .local_envir = parent.frame()
  )
  write_design(x, path, frame = frame)
  from_file <- replay_design(read_design(path), replay_frame)
  from_memory <- replay_design(x, replay_frame)
  expect_identical(
    lapply(as.data.frame(from_file), identity),
    lapply(as.data.frame(x), identity)
  )
  expect_identical(
    lapply(as.data.frame(from_memory), identity),
    lapply(as.data.frame(x), identity)
  )
  invisible(path)
}

test_that("a replicated continuation replays every replicate from one first stage", {
  stage1 <- execute(chain_design(), test_frame, stages = 1, seed = 3)
  continued <- execute(stage1, test_frame, seed = 9, reps = 3)
  path <- expect_replays(continued, test_frame)

  receipt <- attr(read_design(path), "execution")
  expect_true(isTRUE(receipt$chained))
  expect_identical(receipt$transition, "continuation")
  # Every replicate continues the same eight clusters.
  expect_setequal(
    unique(as.character(continued$cluster)),
    unique(as.character(stage1$cluster))
  )
})

test_that("chains of phases and continuations replay call by call", {
  skip_if_slow()
  phase1 <- execute(chain_design(), test_frame, seed = 1)
  phase2 <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 4) |>
    execute(phase1, seed = 2)
  phase3 <- sampling_design() |>
    draw(n = 5) |>
    execute(phase2, seed = 3)
  path <- expect_replays(phase3, test_frame)
  calls <- attr(read_design(path), "execution")[["earlier_calls"]]
  expect_identical(
    vapply(calls, function(cl) cl$transition, character(1)),
    c("start", "phase")
  )

  replicated_phase <- sampling_design() |>
    draw(n = 6) |>
    execute(phase1, seed = 4, reps = 2)
  expect_replays(replicated_phase, test_frame)

  replicated_start <- execute(
    chain_design(),
    test_frame,
    stages = 1,
    seed = 5,
    reps = 2
  )
  expect_replays(execute(replicated_start, test_frame, seed = 6), test_frame)

  # A phase drawn from a continuation, then continued itself.
  stage1 <- execute(chain_design(), test_frame, stages = 1, seed = 7)
  continued <- execute(stage1, test_frame, seed = 8)
  mixed <- sampling_design() |>
    add_stage() |>
    cluster_by(cluster) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 1)
  mixed1 <- execute(mixed, continued, stages = 1, seed = 10)
  mixed2 <- execute(mixed1, continued, seed = 11)
  expect_replays(mixed2, list(test_frame, test_frame, continued))
})

test_that("a phase drawn from a modified sample replays from that sample", {
  phase1 <- execute(chain_design(), test_frame, seed = 1)
  kept <- phase1[phase1$stratum != "A", ]
  phase2 <- suppressWarnings(
    sampling_design() |> draw(n = 5) |> execute(kept, seed = 2),
    classes = "samplyr_warning_modified_sample"
  )

  path <- withr::local_tempfile(fileext = ".json")
  write_design(phase2, path, frame = kept)
  receipt <- attr(read_design(path), "execution")
  expect_identical(receipt$transition, "phase")
  expect_length(receipt[["earlier_calls"]], 0L)

  replayed <- suppressWarnings(
    replay_design(read_design(path), kept),
    classes = "samplyr_warning_modified_sample"
  )
  expect_identical(
    lapply(as.data.frame(replayed), identity),
    lapply(as.data.frame(phase2), identity)
  )
  expect_error(
    replay_design(read_design(path), phase1),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_error(
    replay_design(
      read_design(path),
      as.data.frame(kept),
      fingerprint = "ignore"
    ),
    class = "samplyr_error_replay_phase_frame"
  )
})

test_that("an earlier call without a seed is named at write and at replay", {
  stage1 <- execute(chain_design(), test_frame, stages = 1)
  continued <- execute(stage1, test_frame, seed = 2)

  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(continued, path, frame = test_frame),
    class = "samplyr_warning_receipt_no_seed"
  )
  expect_error(
    replay_design(read_design(path), test_frame),
    "Call 1 of 2 was run without a seed",
    class = "samplyr_error_receipt_no_seed"
  )
})

test_that("only the calls of a chain that use random numbers require a seed", {
  eas <- data.frame(ea = 1:40, u = (1:40 - 0.5) / 40)
  hh <- data.frame(ea = rep(1:40, each = 6), hid = 1:240)
  design <- function(...) {
    sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      draw(n = 5, ...) |>
      add_stage() |>
      draw(n = 2)
  }
  path <- withr::local_tempfile(fileext = ".json")

  # A first stage drawn on permanent random numbers uses no seed.
  first <- execute(design(prn = u), eas, stages = 1)
  second <- execute(first, hh, seed = 4)
  write_design(second, path, frame = list(eas, hh))
  expect_identical(
    replay_design(read_design(path), list(eas, hh))$hid,
    second$hid
  )

  # The last call without a seed.
  first <- execute(design(), eas, stages = 1, seed = 3)
  second <- execute(first, hh)
  suppressWarnings(write_design(second, path, frame = list(eas, hh)))
  expect_error(
    replay_design(read_design(path), list(eas, hh)),
    "The last call was run without a seed",
    class = "samplyr_error_receipt_no_seed"
  )
})

test_that("panels assigned by an earlier call are kept, not declared again", {
  stage1 <- execute(
    chain_design(),
    test_frame,
    stages = 1,
    seed = 3,
    panels = 2
  )
  continued <- execute(stage1, test_frame, seed = 4)
  expect_replays(continued, test_frame)
  expect_identical(
    replay_design(continued, test_frame)$.panel,
    continued$.panel
  )
})

test_that("each earlier call replays under its own RNG kind", {
  skip_if_slow()
  in_kind <- function(code) {
    old <- RNGkind()
    on.exit(RNGkind(old[[1]], old[[2]], old[[3]]))
    RNGkind("L'Ecuyer-CMRG")
    code
  }
  stage1 <- in_kind(execute(chain_design(), test_frame, stages = 1, seed = 3))
  default_stage1 <- execute(chain_design(), test_frame, stages = 1, seed = 3)
  expect_false(identical(stage1$cluster, default_stage1$cluster))

  continued <- execute(stage1, test_frame, seed = 4)
  expect_replays(continued, test_frame)
})

test_that("a chain replayed on other frames warns at the first call that differs", {
  stage1 <- execute(chain_design(), test_frame, stages = 1, seed = 3)
  continued <- execute(stage1, test_frame, seed = 4)
  smaller <- test_frame[test_frame$stratum != "D", ]
  seen <- character(0)
  withCallingHandlers(
    replay_design(continued, smaller, fingerprint = "ignore"),
    samplyr_warning_replay_rows = function(w) {
      seen <<- c(seen, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(seen, 2L)
  expect_match(seen[[1]], "Call 1 of 2", fixed = TRUE)
  expect_match(seen[[2]], "Call 2 of 2", fixed = TRUE)
})

test_that("modified samples are flagged in the receipt", {
  sample <- sampling_design() |>
    draw(n = 20) |>
    execute(test_frame, seed = 9)
  filtered <- dplyr::filter(sample, y > 0)

  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(filtered, path, frame = test_frame),
    "modified after execution",
    class = "samplyr_warning_modified_sample"
  )
  expect_true(isTRUE(attr(read_design(path), "execution")$modified))

  # Replay reproduces the original, full execution
  replay <- replay_design(read_design(path), test_frame)
  expect_identical(nrow(replay), nrow(sample))
})

test_that("replay_design() rejects missing receipts and seedless receipts", {
  design <- sampling_design() |> draw(n = 5)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(design, path)
  expect_error(
    replay_design(read_design(path), test_frame),
    class = "samplyr_error_no_receipt"
  )

  seedless <- execute(design, test_frame)
  suppressWarnings(
    write_design(seedless, path, frame = test_frame),
    classes = "samplyr_warning_receipt_no_seed"
  )
  expect_error(
    replay_design(read_design(path), test_frame),
    class = "samplyr_error_receipt_no_seed"
  )
})

test_that("replay_design() is strict by default when the frame differs", {
  sample <- sampling_design() |>
    draw(frac = 0.2) |>
    execute(test_frame, seed = 13)

  path <- withr::local_tempfile(fileext = ".json")
  write_design(sample, path, frame = test_frame)
  restored <- read_design(path)

  other <- rbind(test_frame, test_frame)
  expect_error(
    replay_design(restored, other),
    class = "samplyr_error_replay_frame_mismatch"
  )

  warns <- character(0)
  withCallingHandlers(
    replay_design(restored, other, fingerprint = "warn"),
    warning = function(w) {
      warns <<- c(warns, cli::ansi_strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("differs from the frame", warns)))
  expect_true(any(grepl("receipt recorded", warns)))

  # fingerprint = "ignore" skips the frame comparison
  warns2 <- character(0)
  withCallingHandlers(
    replay_design(restored, other, fingerprint = "ignore"),
    warning = function(w) {
      warns2 <<- c(warns2, cli::ansi_strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  expect_false(any(grepl("differs from the frame", warns2)))
})

test_that("built-in probability tiers are serialized and back-filled", {
  design <- sampling_design() |>
    draw(n = 10, method = "pps_sps", mos = mos)
  json <- design_json(design)
  payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  expect_identical(
    payload$tools$samplyr$design$stages[[1]]$method$probabilities,
    "approximate"
  )
  expect_identical(
    read_design(json)$stages[[1]]$draw_spec$method_probabilities,
    "approximate"
  )

  # A built-in with no recorded tier gets it from the method name.
  payload$tools$samplyr$design$stages[[1]]$method$probabilities <- NULL
  restored <- read_design(
    jsonlite::toJSON(payload, auto_unbox = TRUE, na = "null")
  )
  expect_identical(
    restored$stages[[1]]$draw_spec$method_probabilities,
    "approximate"
  )
})

test_that("replay rejects a different implementation with the same name", {
  on.exit(sondage::unregister_method("impl_swap"), add = TRUE)
  first_k <- function(pik, n = NULL, prn = NULL, ...) seq_len(n)
  sondage::register_method(
    "impl_swap",
    "wor",
    sample_fn = first_k,
    probabilities = "exact"
  )
  s <- sampling_design() |>
    draw(n = 3, method = "pps_impl_swap", mos = mos) |>
    execute(test_frame, seed = 5)
  expect_identical(s$id, sprintf("u%03d", 1:3))
  json <- design_json(s, frame = test_frame)
  restored <- read_design(json)

  # The same code, formatted differently, fingerprints identically.
  sondage::unregister_method("impl_swap")
  same_code <- function(pik, n = NULL, prn = NULL, ...) seq_len(n) # same tree
  sondage::register_method(
    "impl_swap",
    "wor",
    sample_fn = same_code,
    probabilities = "exact"
  )
  replayed <- replay_design(restored, test_frame)
  expect_identical(replayed$id, s$id)
  expect_identical(replayed$.weight, s$.weight)

  # A different function under identical registry metadata is an error.
  sondage::unregister_method("impl_swap")
  last_k <- function(pik, n = NULL, prn = NULL, ...) {
    rev(seq_along(pik))[seq_len(n)]
  }
  sondage::register_method(
    "impl_swap",
    "wor",
    sample_fn = last_k,
    probabilities = "exact"
  )
  expect_error(
    replay_design(restored, test_frame),
    class = "samplyr_error_replay_method_mismatch"
  )
})

## A shared-weight component the format cannot write

# A design file contains one design and one receipt, so writing a shared-weight
# component would describe the source selection alone. Such a component, and a
# collection the format cannot describe, are an error at every entry point.

# A collection carrying overlaps resolved from registers, which is the
# collection-level thing the format still cannot write.
serialize_unwritable_stack <- function() {
  population <- data.frame(
    id = 1:6,
    in_a = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    in_b = c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  )
  registers <- list(
    a = population[population$in_a, , drop = FALSE],
    b = population[population$in_b, , drop = FALSE]
  )
  # Take-all draws record no seed, so the independence warning is not given.
  component <- function(rows) {
    sampling_design() |>
      draw(n = nrow(rows)) |>
      execute(rows)
  }
  stack_frames(
    a = component(registers$a),
    b = component(registers$b),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = exante_overlaps(registers, by = c(id = "id"))
  )
}

# A collection whose first component has shared weights. A component entry
# is a design document, and replay cannot use one link table per component.
serialize_shared_component_stack <- function() {
  households <- data.frame(hh = paste0("h", 1:20), stringsAsFactors = FALSE)
  people <- data.frame(
    person = paste0("p", 1:40),
    hh = rep(paste0("h", 1:20), each = 2),
    in_a = TRUE,
    in_b = rep(c(FALSE, TRUE), 20),
    stringsAsFactors = FALSE
  )
  shared <- share_weights(
    sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(households, seed = 3),
    targets = people,
    links = people,
    by = c(hh = "hh"),
    to = c(person = "person"),
    within = hh,
    multiplicity = complete_links()
  )
  in_b <- people[people$in_b, , drop = FALSE]
  list(
    households = households,
    in_b = in_b,
    shared = shared,
    stack = stack_frames(
      a = shared,
      b = sampling_design() |>
        draw(n = 10, method = "srswor") |>
        execute(in_b, seed = 4),
      membership = c(a = "in_a", b = "in_b"),
      key = person
    )
  )
}

test_that("a component with shared weights is rejected by every function", {
  fixture <- serialize_shared_component_stack()
  frames <- fixture$stack
  registers <- list(a = fixture$households, b = fixture$in_b)
  path <- withr::local_tempfile(fileext = ".json")

  expect_error(
    design_json(frames),
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_error(
    write_design(frames, path),
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_error(
    replay_design(frames, registers),
    class = "samplyr_error_serialize_weight_contract"
  )

  # Catchable as the complete weight-contract family too.
  expect_error(design_json(frames), class = "samplyr_error_weight_contract")

  # Each verb names itself, though all share one helper.
  expect_error(
    design_json(frames),
    "`design_json\\(\\)` is not defined",
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_error(
    write_design(frames, path),
    "`write_design\\(\\)` is not defined",
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_error(
    replay_design(frames, registers),
    "`replay_design\\(\\)` is not",
    class = "samplyr_error_serialize_weight_contract"
  )
})

test_that("the shared-weight error comes before the receipt warnings", {
  frames <- serialize_shared_component_stack()$stack

  # The gate runs before encoding, which would warn about the receipt.
  expect_no_warning(
    expect_error(
      design_json(frames),
      class = "samplyr_error_serialize_weight_contract"
    )
  )
})

test_that("a collection that the format cannot describe is rejected by every function", {
  frames <- serialize_unwritable_stack()
  path <- withr::local_tempfile(fileext = ".json")

  expect_error(
    design_json(frames),
    class = "samplyr_error_serialize_unsupported"
  )
  expect_error(
    write_design(frames, path),
    class = "samplyr_error_serialize_unsupported"
  )
  expect_error(
    replay_design(frames, bfa_eas),
    class = "samplyr_error_serialize_unsupported"
  )
})

test_that("a rejected write_design() writes no file", {
  path <- withr::local_tempfile(fileext = ".json")
  expect_false(file.exists(path))

  # The error is raised while the JSON is built, before writeLines().
  expect_error(
    write_design(serialize_shared_component_stack()$stack, path),
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_false(file.exists(path))

  expect_error(
    write_design(serialize_unwritable_stack(), path),
    class = "samplyr_error_serialize_unsupported"
  )
  expect_false(file.exists(path))
})

test_that("ordinary objects are not affected by these errors", {
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4)
  expect_s3_class(design_json(design), "json")

  sample <- sampling_design() |>
    draw(n = 3) |>
    execute(test_frame, seed = 11)
  json <- design_json(sample, frame = test_frame)
  expect_identical(replay_design(read_design(json), test_frame)$id, sample$id)

  # A wrong argument gets the dispatch message, not one about collections.
  expect_error(
    design_json(42),
    "must be a <sampling_design> or a <tbl_sample>",
    class = "samplyr_error_design_expected"
  )
  expect_error(
    replay_design(42, test_frame),
    "must be a <sampling_design>",
    class = "samplyr_error_design_expected"
  )
})

## The frame collection format

# A collection gets its own format identifier. Each component entry is a
# complete samplyr/design document with two fields added, so the design
# encoder and decoder read components unchanged.

stack_population <- function() {
  data.frame(
    id = 1:40,
    y = (1:40) * 1.5,
    in_a = rep(TRUE, 40),
    in_b = rep(c(FALSE, TRUE), each = 20),
    pa = 0.25,
    pb = rep(c(0, 0.4), each = 20)
  )
}

stack_registers <- function(population = stack_population()) {
  list(a = population, b = population[population$in_b, , drop = FALSE])
}

# Seeded rather than take-all: a receipt with no seed cannot be replayed, and
# replay is what these tests are about.
stack_fixture <- function(overlaps = NULL, registers = stack_registers()) {
  stack_frames(
    a = sampling_design() |>
      draw(n = 10, method = "srswor") |>
      execute(registers$a, seed = 11),
    b = sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(registers$b, seed = 22),
    membership = c(a = "in_a", b = "in_b"),
    key = id,
    overlaps = overlaps
  )
}

test_that("a frame collection writes its own format, not a design file", {
  frames <- stack_fixture()
  registers <- stack_registers()
  payload <- jsonlite::fromJSON(
    design_json(frames, frame = registers),
    simplifyVector = FALSE
  )

  expect_identical(payload$format, "samplyr/frame-stack")
  expect_identical(payload$format_version, 1L)
  expect_identical(payload$key, "id")
  expect_length(payload$components, 2L)

  # A design document plus two fields, so decode_design_payload() reads it.
  expect_identical(
    vapply(payload$components, function(x) x$name, character(1)),
    c("a", "b")
  )
  expect_identical(
    vapply(payload$components, function(x) x$membership, character(1)),
    c("in_a", "in_b")
  )
  expect_identical(payload$components[[1]]$format, "samplyr/design")
  expect_identical(payload$components[[1]]$execution$seed, 11L)
  expect_identical(payload$components[[2]]$execution$seed, 22L)
})

test_that("a collection round trips through a file to an identical collection", {
  frames <- stack_fixture()
  registers <- stack_registers()
  path <- withr::local_tempfile(fileext = ".json")
  write_design(frames, path, frame = registers)

  restored <- read_design(path)
  expect_s3_class(restored, "frame_stack_design")
  expect_identical(names(restored), c("a", "b"))
  expect_identical(attr(restored, "key"), "id")
  expect_identical(attr(restored, "membership"), c(a = "in_a", b = "in_b"))
  expect_s3_class(restored[[1]], "sampling_design")

  replayed <- replay_design(restored, frame = registers)
  expect_s3_class(replayed, "frame_stack")
  expect_identical(as.data.frame(replayed), as.data.frame(frames))
  expect_identical(attr(replayed, "membership"), attr(frames, "membership"))
  expect_identical(attr(replayed, "key"), attr(frames, "key"))
})

test_that("a collection in the session replays without a file", {
  frames <- stack_fixture()
  replayed <- replay_design(frames, frame = stack_registers())
  expect_identical(as.data.frame(replayed), as.data.frame(frames))
})

test_that("declared overlaps are written with the collection", {
  overlaps <- declared_overlaps(a = "pa", b = "pb", scale = "probabilities")
  frames <- stack_fixture(overlaps = overlaps)
  registers <- stack_registers()

  restored <- read_design(design_json(frames, frame = registers))
  expect_identical(attr(restored, "overlaps"), overlaps)

  replayed <- replay_design(restored, frame = registers)
  expect_identical(attr(replayed, "overlaps"), overlaps)

  # An absent specification stays visible rather than inferred.
  bare <- read_design(design_json(stack_fixture(), frame = registers))
  expect_null(attr(bare, "overlaps"))
})

test_that("resolved overlaps are rejected rather than written empty", {
  registers <- stack_registers()
  frames <- stack_fixture(
    overlaps = exante_overlaps(registers, by = c(id = "id"))
  )

  # The resolved record has no class, so `cols` distinguishes it.
  spec <- attr(frames, "overlaps")
  expect_false(inherits(spec, "samplyr_exante_overlap_spec"))
  expect_null(spec$cols)
  expect_false(is.null(spec$resolved))

  expect_error(
    design_json(frames, frame = registers),
    class = "samplyr_error_serialize_unsupported"
  )
  expect_error(
    replay_design(frames, frame = registers),
    class = "samplyr_error_serialize_unsupported"
  )
  expect_error(
    design_json(frames, frame = registers),
    "exante_overlaps",
    class = "samplyr_error_serialize_unsupported"
  )
})

test_that("the resolved-overlaps error comes before the components are encoded", {
  frames <- serialize_unwritable_stack()

  # The gate runs before the component loop, which would warn per receipt.
  expect_no_warning(
    expect_error(
      design_json(frames),
      class = "samplyr_error_serialize_unsupported"
    )
  )
})

test_that("a collection requires one named register per component", {
  frames <- stack_fixture()
  registers <- stack_registers()

  expect_error(
    design_json(frames, frame = registers$a),
    class = "samplyr_error_serialize_frame_stack_frame"
  )
  expect_error(
    design_json(frames, frame = list(registers$a, registers$b)),
    class = "samplyr_error_serialize_frame_stack_frame"
  )
  expect_error(
    design_json(frames, frame = list(a = registers$a)),
    class = "samplyr_error_serialize_frame_stack_frame"
  )
  expect_error(
    design_json(frames, frame = c(registers, list(c = registers$a))),
    class = "samplyr_error_serialize_frame_stack_frame"
  )

  # Saving without registers is legal, replaying without them is not.
  expect_s3_class(
    suppressWarnings(
      design_json(frames),
      classes = "samplyr_warning_no_fingerprint"
    ),
    "json"
  )
  expect_error(
    replay_design(frames, frame = NULL),
    class = "samplyr_error_serialize_frame_stack_frame"
  )
})

test_that("registers are matched to components by name, not position", {
  frames <- stack_fixture()
  registers <- stack_registers()
  reversed <- registers[c("b", "a")]

  # Matching by position would replay the wrong rows without an error.
  expect_identical(
    as.data.frame(replay_design(frames, frame = reversed)),
    as.data.frame(replay_design(frames, frame = registers))
  )
  expect_identical(
    design_json(frames, frame = reversed),
    design_json(frames, frame = registers)
  )
})

test_that("a collection with a shared-weight component is rejected", {
  households <- data.frame(
    hh = paste0("h", 1:20),
    stringsAsFactors = FALSE
  )
  people <- data.frame(
    person = paste0("p", 1:40),
    hh = rep(paste0("h", 1:20), each = 2),
    in_a = TRUE,
    in_b = rep(c(FALSE, TRUE), 20),
    stringsAsFactors = FALSE
  )
  shared <- share_weights(
    sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(households, seed = 3),
    targets = people,
    links = people,
    by = c(hh = "hh"),
    to = c(person = "person"),
    within = hh,
    multiplicity = complete_links()
  )
  in_b <- people[people$in_b, , drop = FALSE]
  frames <- stack_frames(
    a = shared,
    b = sampling_design() |>
      draw(n = 10, method = "srswor") |>
      execute(in_b, seed = 4),
    membership = c(a = "in_a", b = "in_b"),
    key = person
  )

  # The error is the component's, not one about collections.
  expect_error(
    design_json(frames),
    class = "samplyr_error_serialize_weight_contract"
  )
  expect_error(
    replay_design(frames, frame = list(a = households, b = in_b)),
    class = "samplyr_error_serialize_weight_contract"
  )

  # Every component is checked before any runs, so the short register is silent.
  reversed <- stack_frames(
    b = sampling_design() |>
      draw(n = 10, method = "srswor") |>
      execute(in_b, seed = 4),
    a = shared,
    membership = c(b = "in_b", a = "in_a"),
    key = person
  )
  expect_identical(names(reversed), c("b", "a"))
  expect_no_warning(
    expect_error(
      replay_design(
        reversed,
        frame = list(b = in_b[1:3, , drop = FALSE], a = households)
      ),
      class = "samplyr_error_serialize_weight_contract"
    )
  )
})

test_that("the two formats do not read each other", {
  registers <- stack_registers()
  stack_file <- design_json(stack_fixture(), frame = registers)
  sample_file <- design_json(
    sampling_design() |>
      draw(n = 5, method = "srswor") |>
      execute(registers$a, seed = 9),
    frame = registers$a
  )

  # The format identifier keeps each reader to its own format.
  expect_s3_class(read_design(stack_file), "frame_stack_design")
  expect_s3_class(read_design(sample_file), "sampling_design")
  expect_false(inherits(read_design(sample_file), "frame_stack_design"))

  payload <- jsonlite::fromJSON(stack_file, simplifyVector = FALSE)
  payload$format_version <- 2L
  expect_error(
    read_design(jsonlite::toJSON(payload, auto_unbox = TRUE)),
    "format version",
    class = "samplyr_error_design_file_unsupported"
  )
})

test_that("a collection file without its collection fields is rejected", {
  skip_if_slow()
  intact <- jsonlite::fromJSON(
    suppressWarnings(
      design_json(stack_fixture()),
      classes = "samplyr_warning_no_fingerprint"
    ),
    simplifyVector = FALSE
  )
  # The encoder's options, since length-one digest entries need them.
  reread <- function(payload) {
    read_design(jsonlite::toJSON(
      payload,
      auto_unbox = TRUE,
      dataframe = "rows",
      digits = NA,
      na = "null",
      null = "null"
    ))
  }
  expect_s3_class(reread(intact), "frame_stack_design")

  # None of these may be filled in with a guess.
  without_key <- intact
  without_key$key <- NULL
  expect_error(
    reread(without_key),
    "key",
    class = "samplyr_error_design_file_malformed"
  )

  without_name <- intact
  without_name$components[[2]]$name <- NULL
  expect_error(
    reread(without_name),
    "name",
    class = "samplyr_error_design_file_malformed"
  )

  without_membership <- intact
  without_membership$components[[1]]$membership <- NULL
  expect_error(
    reread(without_membership),
    "membership",
    class = "samplyr_error_design_file_malformed"
  )

  duplicated_name <- intact
  duplicated_name$components[[2]]$name <- "a"
  expect_error(
    reread(duplicated_name),
    "name",
    class = "samplyr_error_design_file_malformed"
  )

  without_components <- intact
  without_components$components <- list()
  expect_error(
    reread(without_components),
    "components",
    class = "samplyr_error_design_file_malformed"
  )

  # A partial overlap mapping is an error rather than dropped to none.
  declared <- jsonlite::fromJSON(
    suppressWarnings(
      design_json(
        stack_fixture(
          overlaps = declared_overlaps(
            a = "pa",
            b = "pb",
            scale = "probabilities"
          )
        )
      ),
      classes = "samplyr_warning_no_fingerprint"
    ),
    simplifyVector = FALSE
  )
  expect_s3_class(reread(declared), "frame_stack_design")
  declared$overlaps$cols$b <- NULL
  expect_error(
    reread(declared),
    "overlaps",
    class = "samplyr_error_design_file_malformed"
  )
})

## The shared-weight sample format

# The file records the source selection and the transformation's arguments.
# The links and the target register are supplied again at replay, like a
# frame, so no unit-level data and no linkage is ever written.

shared_source_register <- function() {
  data.frame(hh = paste0("h", 1:20), stringsAsFactors = FALSE)
}

shared_target_register <- function() {
  data.frame(
    person = paste0("p", 1:40),
    hh = rep(paste0("h", 1:20), each = 2),
    importance = rep(c(1, 2), 20),
    household_total = 3,
    # Differs from the one link each person has, so a replay that counted
    # the links instead would change the weights.
    population_links = rep(c(1, 2), 20),
    stringsAsFactors = FALSE
  )
}

shared_sample_fixture <- function(...) {
  people <- shared_target_register()
  share_weights(
    sampling_design() |>
      draw(n = 8, method = "srswor") |>
      execute(shared_source_register(), seed = 3),
    targets = people,
    links = people,
    by = c(hh = "hh"),
    to = c(person = "person"),
    ...
  )
}

test_that("a shared-weight sample writes its source and its call, not its data", {
  shared <- shared_sample_fixture(
    within = hh,
    multiplicity = complete_links()
  )
  json <- design_json(shared, frame = shared_source_register())
  payload <- jsonlite::fromJSON(json, simplifyVector = FALSE)

  expect_identical(payload$format, "samplyr/shared-sample")
  expect_identical(payload$format_version, 1L)
  expect_identical(
    names(payload),
    c(
      "format",
      "format_version",
      "transformation",
      "source"
    )
  )

  # The source is an ordinary design document.
  expect_identical(payload$source$format, "samplyr/design")
  expect_identical(payload$source$execution$seed, 3L)

  spec <- payload$transformation
  expect_identical(spec$algorithm, "generalized_weight_share")
  expect_identical(spec$by, list(hh = "hh"))
  expect_identical(spec$to, list(person = "person"))
  expect_identical(spec$within$mode, "cluster")
  expect_identical(spec$within$col, "hh")
  expect_identical(spec$multiplicity$mode, "complete_links")
  expect_identical(spec$target_scope, "reached")

  # No target unit and no link appears in the file, only column names.
  people <- shared_target_register()
  expect_false(any(vapply(
    people$person,
    grepl,
    logical(1),
    x = json,
    fixed = TRUE
  )))
  expect_false(any(vapply(
    unique(people$hh),
    grepl,
    logical(1),
    x = json,
    fixed = TRUE
  )))
  expect_true(grepl("person", json, fixed = TRUE))
})

test_that("every within and multiplicity mode replays to the same sample", {
  skip_if_slow()
  register <- shared_source_register()
  people <- shared_target_register()
  modes <- list(
    supplied = list(within = quote(hh), multiplicity = quote(population_links)),
    cluster = list(within = quote(hh), multiplicity = quote(complete_links())),
    singleton = list(within = NULL, multiplicity = quote(complete_links())),
    extended = list(
      within = quote(extend_links(hh)),
      multiplicity = quote(complete_links())
    ),
    weighted = list(
      within = quote(hh),
      multiplicity = quote(weighted_links(importance, total = household_total))
    ),
    complete_weighted = list(
      within = quote(hh),
      multiplicity = quote(
        weighted_links(importance, total = complete_links())
      )
    ),
    population = list(
      within = quote(hh),
      multiplicity = quote(complete_links()),
      target_scope = "population"
    )
  )

  for (nm in names(modes)) {
    args <- modes[[nm]]
    shared <- rlang::inject(shared_sample_fixture(!!!args))
    replayed <- replay_design(
      read_design(design_json(shared, frame = register)),
      frame = register,
      links = people,
      targets = people
    )
    expect_identical(replayed$person, shared$person, info = nm)
    expect_identical(replayed$.weight, shared$.weight, info = nm)
    expect_identical(names(replayed), names(shared), info = nm)
    # The transformation record survives too.
    expect_identical(
      attr(replayed, "metadata")$weight_share$call,
      attr(shared, "metadata")$weight_share$call,
      info = nm
    )
  }
})

test_that("a shared-weight sample in the session replays without a file", {
  register <- shared_source_register()
  people <- shared_target_register()
  shared <- shared_sample_fixture(within = hh, multiplicity = complete_links())

  replayed <- replay_design(
    shared,
    frame = register,
    links = people,
    targets = people
  )
  expect_identical(replayed$.weight, shared$.weight)

  supplied <- shared_sample_fixture(
    within = hh,
    multiplicity = population_links
  )
  replayed <- replay_design(
    supplied,
    frame = register,
    links = people,
    targets = people
  )
  expect_identical(replayed$.weight, supplied$.weight)
})

test_that("replay reports which of the three inputs was wrong", {
  register <- shared_source_register()
  people <- shared_target_register()
  shared <- shared_sample_fixture(within = hh, multiplicity = complete_links())
  restored <- read_design(design_json(shared, frame = register))

  expect_error(
    replay_design(restored, frame = register, links = people),
    class = "samplyr_error_replay_argument"
  )
  expect_error(
    replay_design(restored, frame = register, targets = people),
    class = "samplyr_error_replay_argument"
  )

  # A wrong register is caught before the transformation is re-applied.
  expect_error(
    replay_design(
      restored,
      frame = register[1:10, , drop = FALSE],
      links = people,
      targets = people
    ),
    class = "samplyr_error_replay_frame_mismatch"
  )

  # Saved without `frame`, only the source checkpoint guards the register.
  bigger <- data.frame(
    hh = paste0("h", 1:30),
    stringsAsFactors = FALSE
  )
  wider_people <- data.frame(
    person = paste0("p", 1:60),
    hh = rep(paste0("h", 1:30), each = 2),
    importance = rep(c(1, 2), 30),
    household_total = 3,
    stringsAsFactors = FALSE
  )
  unfingerprinted <- read_design(suppressWarnings(
    design_json(shared),
    classes = "samplyr_warning_no_fingerprint"
  ))
  # Without a fingerprint, the recorded digest is what notices the frame.
  expect_warning(
    expect_error(
      replay_design(
        unfingerprinted,
        frame = bigger,
        links = wider_people,
        targets = wider_people
      ),
      class = "samplyr_error_replay_weight_share_mismatch"
    ),
    class = "samplyr_warning_replay_digest"
  )
  expect_error(
    suppressWarnings(
      replay_design(
        unfingerprinted,
        frame = bigger,
        links = wider_people,
        targets = wider_people
      ),
      classes = "samplyr_warning_replay_digest"
    ),
    "replayed selection",
    class = "samplyr_error_replay_weight_share_mismatch"
  )

  # A clean but different link table is seen by the result integrity only.
  relinked <- people
  relinked$hh <- rev(relinked$hh)
  expect_error(
    replay_design(
      restored,
      frame = register,
      links = relinked,
      targets = people
    ),
    "links.+or.+targets",
    class = "samplyr_error_replay_weight_share_mismatch"
  )
})

test_that("links and targets are rejected for objects without shared weights", {
  register <- shared_source_register()
  people <- shared_target_register()
  sample <- sampling_design() |>
    draw(n = 3, method = "srswor") |>
    execute(register, seed = 1)

  expect_error(
    replay_design(sample, register, links = people),
    class = "samplyr_error_replay_argument"
  )
  expect_error(
    replay_design(sample, register, targets = people),
    class = "samplyr_error_replay_argument"
  )
  # Singular and plural both, since cli needs a quantity for each bullet.
  expect_error(
    replay_design(sample, register, links = people, targets = people),
    "are not used",
    class = "samplyr_error_replay_argument"
  )
  expect_error(
    replay_design(sample, register, links = people),
    "is not used",
    class = "samplyr_error_replay_argument"
  )
})

test_that("a transformation that this version of samplyr cannot replay is rejected", {
  register <- shared_source_register()
  shared <- shared_sample_fixture(within = hh, multiplicity = complete_links())
  payload <- jsonlite::fromJSON(
    design_json(shared, frame = register),
    simplifyVector = FALSE
  )
  reread <- function(p) {
    read_design(jsonlite::toJSON(
      p,
      auto_unbox = TRUE,
      dataframe = "rows",
      digits = NA,
      na = "null",
      null = "null"
    ))
  }
  expect_s3_class(reread(payload), "shared_sample_design")

  # The algorithm name and version are read before anything else.
  wrong_algorithm <- payload
  wrong_algorithm$transformation$algorithm <- "some_other_method"
  expect_error(
    reread(wrong_algorithm),
    class = "samplyr_error_weight_share_record_unsupported"
  )

  newer <- payload
  newer$transformation$version <- 2L
  expect_error(
    reread(newer),
    class = "samplyr_error_weight_share_record_unsupported"
  )

  newer_format <- payload
  newer_format$format_version <- 2L
  expect_error(
    reread(newer_format),
    "format version",
    class = "samplyr_error_design_file_unsupported"
  )

  # No part of the call can be inferred, so a missing one is not defaulted.
  for (field in c("by", "to", "within", "multiplicity", "target_scope")) {
    broken <- payload
    broken$transformation[[field]] <- NULL
    expect_error(
      reread(broken),
      "transformation",
      class = "samplyr_error_design_file_malformed",
      info = field
    )
  }
})

test_that("the three formats stay distinguishable", {
  register <- shared_source_register()
  shared_file <- design_json(
    shared_sample_fixture(within = hh, multiplicity = complete_links()),
    frame = register
  )
  design_file <- design_json(
    sampling_design() |>
      draw(n = 3, method = "srswor") |>
      execute(register, seed = 1),
    frame = register
  )

  expect_s3_class(read_design(shared_file), "shared_sample_design")
  expect_s3_class(read_design(design_file), "sampling_design")
  expect_false(inherits(read_design(design_file), "shared_sample_design"))

  # The accessors work on the source selection it contains.
  restored <- read_design(shared_file)
  expect_s3_class(restored, "sampling_design")
  expect_length(restored$stages, 1L)
})

## Replay checks its result against the recorded digest

test_that("a replay that draws with other probabilities warns", {
  frame <- data.frame(
    id = 1:40,
    st = rep(c("a", "b"), each = 20),
    x = seq(1, 10, length.out = 40)
  )
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_brewer", mos = x)
  sample <- execute(design, frame, seed = 1)
  expect_no_warning(replay_design(sample, frame))

  # As if the recording had resolved the design differently.
  recorded <- sample
  digest <- attr(recorded, "metadata")$frame_digest
  digest$stages[[1]]$pools$n_expected[2] <- 4
  attr(recorded, "metadata")$frame_digest <- digest
  cnd <- expect_warning(
    replay_design(recorded, frame),
    class = "samplyr_warning_replay_digest"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(cnd)),
    "stage 1: n_expected",
    fixed = TRUE
  )
  # The caller opted out of frame checks.
  expect_no_warning(replay_design(recorded, frame, fingerprint = "ignore"))
})

test_that("a design saved without its frame warns when replayed on another", {
  frame <- data.frame(id = 1:40, st = rep(c("a", "b"), each = 20))
  design <- sampling_design() |> stratify_by(st) |> draw(n = 3)
  sample <- execute(design, frame, seed = 1)
  path <- tempfile(fileext = ".json")
  suppressWarnings(
    write_design(sample, path),
    classes = "samplyr_warning_no_fingerprint"
  )
  restored <- read_design(path)
  expect_no_warning(replay_design(restored, frame))

  wider <- data.frame(id = 1:50, st = rep(c("a", "b"), each = 25))
  cnd <- expect_warning(
    replay_design(restored, wider),
    class = "samplyr_warning_replay_digest"
  )
  expect_match(
    cli::ansi_strip(conditionMessage(cnd)),
    "stage 1: N",
    fixed = TRUE
  )
})

test_that("a replay compares unequal inclusion probabilities in the recorded capture mode", {
  frame <- data.frame(
    id = 1:20,
    st = rep(c("a", "b"), each = 10),
    x = c(1:10, (1:10)^2)
  )
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 2, method = "pps_brewer", mos = x)

  for (mode in c("summary", "full")) {
    sample <- execute(design, frame, seed = 1, frame_digest = mode)
    path <- tempfile(fileext = ".json")
    write_design(sample, path, frame = frame)
    replayed <- expect_no_warning(replay_design(read_design(path), frame))
    expect_identical(attr(replayed, "metadata")$frame_digest$privacy$mode, mode)

    # Same expected sizes and units, other probabilities.
    recorded <- sample
    digest <- attr(recorded, "metadata")$frame_digest
    field <- if (mode == "summary") "chance_distribution" else "units"
    digest$stages[[1]][[field]]$chance <- rev(
      digest$stages[[1]][[field]]$chance
    )
    attr(recorded, "metadata")$frame_digest <- digest
    cnd <- expect_warning(
      replay_design(recorded, frame),
      class = "samplyr_warning_replay_digest"
    )
    expect_match(
      cli::ansi_strip(conditionMessage(cnd)),
      if (mode == "summary") {
        "stage 1: distribution of first-order values"
      } else {
        "stage 1: unit-level values"
      },
      fixed = TRUE
    )
  }
})

test_that("a replay of phase 2 from the base frame rejects a reordered phase 1", {
  p1 <- sampling_design() |>
    draw(n = 20) |>
    execute(bfa_eas, seed = 1)
  p2_ok <- sampling_design() |>
    draw(n = 5) |>
    execute(p1, seed = 2)

  expect_identical(replay_design(p2_ok, bfa_eas)$ea_id, p2_ok$ea_id)
  path_ok <- withr::local_tempfile(fileext = ".json")
  write_design(p2_ok, path_ok, frame = bfa_eas)
  expect_identical(
    replay_design(read_design(path_ok), bfa_eas)$ea_id,
    p2_ok$ea_id
  )

  p1_reord <- dplyr::arrange(p1, dplyr::desc(ea_id))
  p2_reord <- sampling_design() |>
    draw(n = 5) |>
    execute(p1_reord, seed = 2)

  expect_error(
    replay_design(p2_reord, bfa_eas),
    class = "samplyr_error_replay_phase_frame"
  )
  expect_error(
    replay_design(p2_reord, p1),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_identical(replay_design(p2_reord, p1_reord)$ea_id, p2_reord$ea_id)

  path_reord <- withr::local_tempfile(fileext = ".json")
  write_design(p2_reord, path_reord, frame = p1_reord)
  expect_error(
    replay_design(read_design(path_reord), bfa_eas),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_error(
    replay_design(read_design(path_reord), bfa_eas, fingerprint = "ignore"),
    class = "samplyr_error_replay_phase_frame"
  )
  expect_identical(
    replay_design(read_design(path_reord), p1_reord)$ea_id,
    p2_reord$ea_id
  )
})

test_that("a design with nothing declared yet writes its stage as an object", {
  for (design in list(
    sampling_design(),
    sampling_design() |> draw(n = 3) |> add_stage()
  )) {
    json <- design_json(design)
    restored <- read_design(json)
    expect_identical(length(restored$stages), length(design$stages))
    expect_identical(design_json(restored), json)
  }
})

test_that("a map of sizes by stratum rejects a null entry", {
  json <- design_json(
    sampling_design() |> stratify_by(region) |> draw(n = c(Centre = 5, Est = 3))
  )
  edited <- sub("\"Est\":3", "\"Est\":null", json, fixed = TRUE)
  expect_true(grepl("\"Est\":null", edited, fixed = TRUE))
  expect_error(
    read_design(edited),
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("a table's rows are read by their names in any order", {
  json <- design_json(
    sampling_design() |>
      stratify_by(region) |>
      draw(n = data.frame(region = c("Centre", "Est"), n = c(5, 3)))
  )
  swapped <- sub(
    "{\"region\":\"Est\",\"n\":3}",
    "{\"n\":3,\"region\":\"Est\"}",
    json,
    fixed = TRUE
  )
  expect_false(identical(swapped, json))
  n <- read_design(swapped)$stages[[1]]$draw_spec$n
  expect_identical(as.character(n$region), c("Centre", "Est"))
  expect_identical(as.numeric(n$n), c(5, 3))
})

test_that("a missing path and extra print arguments are rejected with a class", {
  expect_error(
    write_design(sampling_design() |> draw(n = 2), NA_character_),
    class = "samplyr_error_serialize_argument"
  )
  expect_error(
    print(subrounds(3), extra = 1),
    class = "rlib_error_dots_nonempty"
  )
  sample <- sampling_design() |>
    draw(n = 2) |>
    execute(data.frame(id = 1:5), seed = 1)
  expect_error(
    print(summary(sample), extra = 1),
    class = "rlib_error_dots_nonempty"
  )
})

test_that("a supplied multiplicity is named when a shared design prints", {
  supplied <- shared_sample_fixture(
    within = hh,
    multiplicity = population_links
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(supplied, path, frame = shared_source_register())
  expect_output(
    print(read_design(path)),
    "\nmultiplicity  supplied per target in population_links\n",
    fixed = TRUE
  )
})

## Take-all strata

test_that("a stratum selected in full is kept by a design file and a replay", {
  frame <- data.frame(
    id = 1:105,
    size = rep(c("S", "M", "L"), c(60, 30, 15))
  )
  for (n in list(
    c(S = 6, M = 6, L = Inf),
    data.frame(size = c("S", "M", "L"), n = c(6, 6, Inf)),
    c(S = Inf, M = Inf, L = Inf)
  )) {
    design <- sampling_design() |> stratify_by(size) |> draw(n = n)
    json <- design_json(design)
    expect_match(json, '"Inf"', fixed = TRUE)
    read <- read_design(json)
    stored <- read$stages[[1]]$draw_spec$n
    expect_equal(
      if (is.data.frame(stored)) stored$n else stored,
      if (is.data.frame(n)) n$n else n
    )
    s <- execute(design, frame, seed = 3)
    expect_identical(sort(execute(read, frame, seed = 3)$id), sort(s$id))
    path <- tempfile(fileext = ".json")
    write_design(s, path, frame = frame)
    expect_identical(
      sort(replay_design(read_design(path), frame)$id),
      sort(s$id)
    )
  }
  json <- design_json(
    sampling_design() |> stratify_by(size) |> draw(n = c(S = 6, L = Inf))
  )
  expect_error(
    read_design(sub('"Inf"', '"all"', json, fixed = TRUE)),
    class = "samplyr_error_design_file_malformed"
  )
})

## A call that never read the random stream

prn_frame <- function() {
  set.seed(9)
  data.frame(
    id = 1:200,
    u = runif(200),
    x = rpois(200, 20) + 1,
    g = rep(c("a", "b"), 100)
  )
}

test_that("a PRN sample drawn without a seed replays from its receipt", {
  frame <- prn_frame()
  designs <- list(
    sampling_design() |> stratify_by(g) |> draw(n = 20, prn = u),
    sampling_design() |>
      stratify_by(g) |>
      draw(n = 20, method = "pps_sps", mos = x, prn = u),
    sampling_design() |>
      stratify_by(g) |>
      draw(n = 20, method = "pps_poisson", mos = x, prn = u)
  )
  for (design in designs) {
    s <- suppressWarnings(execute(design, frame))
    expect_false(attr(s, "metadata")$random_stream)
    path <- withr::local_tempfile(fileext = ".json")
    expect_no_warning(write_design(s, path, frame = frame))
    expect_match(
      paste(readLines(path), collapse = ""),
      '"random_stream": false'
    )
    replayed <- replay_design(read_design(path), frame)
    expect_identical(sort(replayed$id), sort(s$id))
  }
})

test_that("a call that used random numbers requires its seed", {
  frame <- prn_frame()
  plain <- execute(sampling_design() |> draw(n = 20), frame)
  expect_true(attr(plain, "metadata")$random_stream)
  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_design(plain, path, frame = frame),
    class = "samplyr_warning_receipt_no_seed"
  )
  expect_error(
    replay_design(read_design(path), frame),
    class = "samplyr_error_receipt_no_seed"
  )

  # Panels assign by random numbers, even under a PRN.
  schedule <- data.frame(
    panel = rep(1:2, 2),
    period = rep(1:2, each = 2),
    active = TRUE
  )
  paneled <- execute(
    sampling_design() |> draw(n = 20, prn = u),
    frame,
    panels = schedule
  )
  expect_true(attr(paneled, "metadata")$random_stream)

  seeded <- execute(sampling_design() |> draw(n = 20, prn = u), frame, seed = 3)
  expect_null(attr(seeded, "metadata")$random_stream)
})

test_that("a receipt without the record is rejected, as for a call that read it", {
  frame <- prn_frame()
  s <- execute(sampling_design() |> draw(n = 20, prn = u), frame)
  json <- design_json(s, frame = frame)
  stripped <- sub('"random_stream":\\s*false,\\s*', "", json)
  expect_false(identical(stripped, json))
  expect_error(
    replay_design(read_design(stripped), frame),
    class = "samplyr_error_receipt_no_seed"
  )
})

test_that("each call of a chain records its use of the stream", {
  set.seed(9)
  eas <- data.frame(ea = 1:40, u = runif(40))
  hh <- data.frame(ea = rep(1:40, each = 6), hid = 1:240, v = runif(240))
  by_prn <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5, prn = u) |>
    add_stage() |>
    draw(n = 2, prn = v)
  by_srs <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 5, prn = u) |>
    add_stage() |>
    draw(n = 2)
  replays <- function(s) {
    path <- withr::local_tempfile(
      fileext = ".json",
      .local_envir = parent.frame()
    )
    suppressWarnings(write_design(s, path))
    replay_design(read_design(path), list(eas, hh))
  }

  both <- execute(execute(by_prn, eas, stages = 1), hh)
  expect_identical(sort(replays(both)$hid), sort(both$hid))

  seeded <- execute(execute(by_srs, eas, stages = 1), hh, seed = 4)
  expect_identical(sort(replays(seeded)$hid), sort(seeded$hid))

  unseeded <- execute(execute(by_srs, eas, stages = 1), hh)
  expect_true(attr(unseeded, "metadata")$random_stream)
  expect_error(replays(unseeded), class = "samplyr_error_receipt_no_seed")
})

test_that("a design file restores every double exactly, in its shortest form", {
  frame <- data.frame(id = 1:270, m = (1:270) %% 9 + 1)
  for (design in list(
    sampling_design() |> draw(frac = 1 / 27),
    sampling_design() |> draw(frac = 1 / 3, method = "bernoulli")
  )) {
    sample <- execute(design, frame, seed = 3)
    path <- withr::local_tempfile(fileext = ".json")
    write_design(sample, path, frame = frame)
    read <- read_design(path)
    expect_identical(
      read$stages[[1]]$draw_spec$frac,
      design$stages[[1]]$draw_spec$frac
    )
    expect_identical(replay_design(read, frame)$.weight, sample$.weight)
  }
  x <- c(0.1, 1 / 27, 1 / 3, 2, 1e-20, 123456789.123456789, 1e22, 1e-5, pi)
  json <- json_shortest_numbers(jsonlite::toJSON(
    list(x = x, s = "a 0.10000000000000001 b"),
    digits = I(17),
    auto_unbox = TRUE
  ))
  expect_identical(jsonlite::fromJSON(json)$x, x)
  expect_match(json, "[0.1,", fixed = TRUE)
  expect_match(json, "\"a 0.10000000000000001 b\"", fixed = TRUE)
  expect_s3_class(json, "json")
})

test_that("a shortened number reads back the same through the design reader", {
  # jsonlite reads a few 15- and 16-digit decimals one unit in the last
  # place away from as.numeric(), so the reader decides.
  x <- 0.89990673190914094
  design <- sampling_design() |> draw(frac = x)
  expect_identical(
    read_design(design_json(design))$stages[[1]]$draw_spec$frac,
    x
  )
  set.seed(37)
  v <- c(rnorm(50000), 10^runif(5000, -300, 300), 5e-324, -1.7e308)
  json <- json_shortest_numbers(jsonlite::toJSON(v, digits = I(17)))
  expect_identical(jsonlite::fromJSON(json), v)
})
