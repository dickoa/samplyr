schema_json <- function(x) {
  jsonlite::toJSON(
    x,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  )
}

schema_document <- function(method = "srswor") {
  design <- if (method %in% equal_prob_methods) {
    sampling_design() |> draw(n = 2, method = method)
  } else if (method %in% c("lpm2", "scps")) {
    sampling_design() |> draw(n = 2, method = method, spread = c(x, y))
  } else {
    sampling_design() |> draw(n = 2, method = method, mos = mos)
  }
  jsonlite::fromJSON(design_json(design), simplifyVector = FALSE)
}

schema_wrappers <- function() {
  source <- schema_document()
  list(
    design = source,
    stack = list(
      format = "samplyr/frame-stack",
      format_version = 1L,
      key = "id",
      components = list(
        c(list(name = "a", membership = "in_a"), source),
        c(list(name = "b", membership = "in_b"), source)
      )
    ),
    shared = list(
      format = "samplyr/shared-sample",
      format_version = 1L,
      source = source,
      transformation = list(
        algorithm = "generalized_weight_share",
        version = 1L,
        by = list(hh = "hh"),
        to = list(person = "person"),
        within = list(mode = "cluster", col = "hh"),
        multiplicity = list(
          mode = "complete_links",
          scale = NULL,
          col = NULL,
          total_col = NULL
        ),
        target_scope = "population"
      )
    )
  )
}

# Written by format 3, moved to format 4 by renaming `n_per_psu` to
# `take_2`, then to formats 5 and 6 by their numbers alone, since format 5
# only adds fields to an occasion and format 6 the variance strata of a
# stage, and to method vocabulary 3 by renaming `probabilities` to
# `probability_type`. Kept verbatim otherwise, so it reads as a file the
# writer did not produce.
frozen_v6_document <- function() {
  r"---({
  "format": "samplyr/design",
  "format_version": 6,
  "schema": {
    "method_vocabulary": {
      "id": "samplyr/common-sampling-method",
      "version": 3
    }
  },
  "design": {
    "title": "Legacy certainty plan",
    "stages": [
      {
        "strata": {
          "vars": [
            "stratum"
          ]
        },
        "clusters": {
          "vars": [
            "psu_id"
          ]
        },
        "draw": {
          "n": {
            "A": 7,
            "B": 6
          },
          "method": {
            "id": "systematic_probability_proportional_to_size",
            "family": "probability_proportional_to_size",
            "algorithm": "systematic",
            "replacement": "without_replacement",
            "sample_size": "fixed",
            "probability_type": "unequal",
            "probability_quantity": "inclusion_probability",
            "probability_quality": "exact",
            "standards": [
              {
                "vocabulary": "DDI SamplingProcedure",
                "version": "1.1.4",
                "code": "Probability",
                "uri": "http://rdf-vocabulary.ddialliance.org/cv/SamplingProcedure/1.1.4/0d2765b"
              }
            ]
          },
          "mos": "N",
          "round": "up",
          "certainty_overflow": "error",
          "certainty_plan": {
            "role": "select",
            "register": [
              {
                "psu_id": "A01",
                "stratum": "A",
                "N": 600,
                "certainty": true,
                "take_2": 26
              },
              {
                "psu_id": "A02",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A03",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A04",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A05",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A06",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A07",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A08",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B01",
                "stratum": "B",
                "N": 450,
                "certainty": true,
                "take_2": 19
              },
              {
                "psu_id": "B02",
                "stratum": "B",
                "N": 220,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B03",
                "stratum": "B",
                "N": 165,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B04",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B05",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B06",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B07",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B08",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              }
            ],
            "n_psu_draw": {
              "A": 6,
              "B": 5
            },
            "take_2": {
              "A": 10,
              "B": 10
            },
            "strata_var": "stratum",
            "id_var": "psu_id",
            "svyplan_version": "0.13.0"
          },
          "on_empty": "error"
        }
      },
      {
        "draw": {
          "method": {
            "id": "simple_random_without_replacement",
            "family": "equal_probability",
            "algorithm": "simple_random",
            "replacement": "without_replacement",
            "sample_size": "fixed",
            "probability_type": "equal",
            "probability_quantity": "inclusion_probability",
            "probability_quality": "exact",
            "standards": [
              {
                "vocabulary": "DDI SamplingProcedure",
                "version": "1.1.4",
                "code": "Probability.SimpleRandom",
                "uri": "http://rdf-vocabulary.ddialliance.org/cv/SamplingProcedure/1.1.4/38e8e88"
              }
            ]
          },
          "round": "up",
          "certainty_overflow": "error",
          "certainty_plan": {
            "role": "take",
            "register": [
              {
                "psu_id": "A01",
                "stratum": "A",
                "N": 600,
                "certainty": true,
                "take_2": 26
              },
              {
                "psu_id": "A02",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A03",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A04",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A05",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A06",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A07",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "A08",
                "stratum": "A",
                "N": 200,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B01",
                "stratum": "B",
                "N": 450,
                "certainty": true,
                "take_2": 19
              },
              {
                "psu_id": "B02",
                "stratum": "B",
                "N": 220,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B03",
                "stratum": "B",
                "N": 165,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B04",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B05",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B06",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B07",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              },
              {
                "psu_id": "B08",
                "stratum": "B",
                "N": 153,
                "certainty": false,
                "take_2": 10
              }
            ],
            "n_psu_draw": {
              "A": 6,
              "B": 5
            },
            "take_2": {
              "A": 10,
              "B": 10
            },
            "strata_var": "stratum",
            "id_var": "psu_id",
            "svyplan_version": "0.13.0"
          },
          "on_empty": "error"
        }
      }
    ]
  },
  "frame": {
    "required_variables": [
      {
        "name": "stratum",
        "role": "strata",
        "stage": 1
      },
      {
        "name": "psu_id",
        "role": "clusters",
        "stage": 1
      },
      {
        "name": "N",
        "role": "mos",
        "stage": 1
      }
    ]
  }
}
)---"
}

test_that("the frozen version 6 document remains executable", {
  s <- execute(
    read_design(frozen_v6_document()),
    certainty_element_frame(),
    seed = 12
  )
  # The document has its classification, which a plan refitted
  # by a later svyplan need not repeat.
  stored <- read_design(frozen_v6_document())$stages[[
    1
  ]]$draw_spec$certainty_plan$register
  expect_setequal(
    unique(s$psu_id[s$.certainty_1]),
    stored$psu_id[stored$certainty]
  )
  # The document predates on_capped, so it keeps the take-all policy.
  restored <- read_design(frozen_v6_document())
  expect_true(all(vapply(
    restored$stages,
    function(stage) identical(stage$draw_spec$on_capped, "warn"),
    logical(1)
  )))
})

test_that("unreleased design format versions are rejected", {
  for (version in c(1L, 2L, 3L)) {
    p <- schema_document()
    p$format_version <- version
    expect_error(
      read_design(schema_json(p)),
      class = "samplyr_error_design_file_unsupported"
    )
  }
})

test_that("structural failures are reported before native construction", {
  intact <- schema_document()
  local_mocked_bindings(new_sampling_design = function(...) {
    stop("constructor reached")
  })
  cases <- list(
    function(p) {
      p$design$stages[[1]]$draw$minn_n <- 1
      p
    },
    function(p) {
      p$design$stages[[1]]$draw$n <- "two"
      p
    },
    function(p) {
      p$design$stages[[1]]$draw$method <- NULL
      p
    },
    function(p) {
      p$design$stages[[1]]$draw$method$replacement <- "with_replacement"
      p
    },
    function(p) {
      p$execution <- list(seed = "12")
      p
    },
    function(p) {
      p$frame <- list(fingerprint = list(row_count = "ten"))
      p
    },
    function(p) {
      p$tools$samplyr$execution <- list(
        environment = list(rng = list(kinnd = "x"))
      )
      p
    }
  )
  for (change in cases) {
    expect_error(
      read_design(schema_json(change(intact))),
      class = "samplyr_error_design_file_malformed"
    )
  }
  p <- cases[[1]](intact)
  expect_error(
    read_design(schema_json(p)),
    "minn_n",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("unknown core fields are rejected in every document format", {
  for (p in schema_wrappers()) {
    p$typo <- TRUE
    expect_error(
      read_design(schema_json(p)),
      "typo",
      class = "samplyr_error_design_file_malformed"
    )
  }
  p <- schema_wrappers()$stack
  p$components[[2]]$design$stages[[1]]$draww <- list(n = 3)
  expect_error(
    read_design(schema_json(p)),
    "draww",
    class = "samplyr_error_design_file_malformed"
  )
  p <- schema_wrappers()$shared
  p$transformation$within$coll <- "household"
  expect_error(
    read_design(schema_json(p)),
    "coll",
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("required extensions are rejected at every execution boundary", {
  for (p in schema_wrappers()) {
    p$required_extensions <- list("example.org/adaptive-selection/1")
    expect_error(
      read_design(schema_json(p)),
      "required_extensions",
      class = "samplyr_error_design_file_unsupported"
    )
  }
  p <- schema_wrappers()$stack
  p$components[[2]]$required_extensions <- list("example.org/selection/1")
  expect_error(
    read_design(schema_json(p)),
    "components\\[1\\].required_extensions",
    class = "samplyr_error_design_file_unsupported"
  )
  p <- schema_wrappers()$shared
  p$source$required_extensions <- list("example.org/selection/1")
  expect_error(
    read_design(schema_json(p)),
    "source.required_extensions",
    class = "samplyr_error_design_file_unsupported"
  )
})

test_that("namespaced annotations are kept by the three document round trips", {
  annotations <- list(
    example = list(
      note = "reviewed",
      empty = setNames(list(), character()),
      values = list(1, 2),
      flag = TRUE
    )
  )
  for (p in schema_wrappers()) {
    p$annotations <- annotations
    p$tools$other_sampler <- list(version = "1.0", label = "external")
    restored <- read_design(schema_json(p))
    result <- jsonlite::fromJSON(design_json(restored), simplifyVector = FALSE)
    expect_equal(result$annotations, annotations)
    expect_equal(result$tools$other_sampler, p$tools$other_sampler)
    expect_identical(result$format, p$format)
    expect_no_error(read_design(schema_json(result)))
  }
  p <- schema_wrappers()$shared
  p$annotations <- list(wrapper = list(note = "outer"))
  p$source$annotations <- list(source = list(note = "inner"))
  result <- jsonlite::fromJSON(
    design_json(read_design(schema_json(p))),
    simplifyVector = FALSE
  )
  expect_equal(result$annotations, p$annotations)
  expect_equal(result$source$annotations, p$source$annotations)
})

test_that("vocabulary 3 exposes first-order meaning without native metadata", {
  skip_if_slow()
  for (method in builtin_methods) {
    p <- schema_document(method)
    descriptor <- p$design$stages[[1]]$draw$method
    expect_equal(p$schema$method_vocabulary$version, 3)
    expect_identical(
      descriptor$probability_quality,
      if (method %in% c("pps_sps", "pps_pareto")) "approximate" else "exact"
    )
    expect_identical(
      descriptor$probability_quantity,
      if (
        method %in%
          c(
            "srswr",
            "pps_multinomial",
            "pps_chromy",
            "pps_systematic_mr",
            "cube_wr"
          )
      ) {
        "expected_hits"
      } else {
        "inclusion_probability"
      }
    )
    p$tools <- NULL
    restored <- read_design(schema_json(p))
    expect_identical(restored$stages[[1]]$draw_spec$method, method)
    expect_identical(
      restored$stages[[1]]$draw_spec$method_probabilities,
      descriptor$probability_quality
    )
  }
})

test_that("a built-in method with registered-method fields is rejected", {
  p <- schema_document("pps_brewer")
  p$tools$samplyr$design$stages[[1]]$method$registry_type <- "wr"
  cnd <- expect_error(
    read_design(schema_json(p)),
    class = "samplyr_error_design_file_malformed"
  )
  expect_match(conditionMessage(cnd), "registry_type")
  p <- schema_document("bernoulli")
  p$tools$samplyr$design$stages[[1]]$method$fixed_size <- TRUE
  p$tools$samplyr$design$stages[[1]]$method$variance_family <- "srs"
  cnd <- expect_error(
    read_design(schema_json(p)),
    class = "samplyr_error_design_file_malformed"
  )
  expect_match(conditionMessage(cnd), "fixed_size.*variance_family")
  p <- schema_document("pps_brewer")
  expect_identical(
    read_design(schema_json(p))$stages[[1]]$draw_spec$method,
    "pps_brewer"
  )
})

test_that("contradictory or missing probability facets cannot be downgraded", {
  p <- schema_document("pps_sps")
  p$design$stages[[1]]$draw$method$probability_quality <- "exact"
  expect_error(
    read_design(schema_json(p)),
    "probability_quality",
    class = "samplyr_error_design_file_malformed"
  )
  p <- schema_document("pps_sps")
  p$tools$samplyr$design$stages[[1]]$method$probabilities <- "exact"
  cnd <- expect_error(
    read_design(schema_json(p)),
    "probability quality disagree",
    class = "samplyr_error_design_file_malformed"
  )
  expect_identical(condition_header(cnd), "read_design")
  p <- schema_document("pps_sps")
  p$design$stages[[1]]$draw$method$probability_quantity <- NULL
  expect_error(
    read_design(schema_json(p)),
    "probability_quantity",
    class = "samplyr_error_design_file_malformed"
  )
  p <- schema_document("pps_sps")
  p$schema$method_vocabulary$version <- 1L
  expect_error(
    read_design(schema_json(p)),
    class = "samplyr_error_design_file_unsupported"
  )
})

test_that("duplicate JSON keys cannot create parser-dependent designs", {
  json <- as.character(design_json(sampling_design() |> draw(n = 2)))
  json <- sub('"n":2', '"n":2,"n":4', json, fixed = TRUE)
  expect_error(
    read_design(json),
    "appears more than once",
    class = "samplyr_error_design_file_malformed"
  )
  expect_error(read_design("[]"), class = "samplyr_error_design_file_malformed")
})

test_that("only document frame digest contents bypass the duplicate-key walk", {
  duplicate <- list(value = 1, value = 2)
  source <- schema_document()
  source$execution <- list(frame_digest = list(stages = list(duplicate)))
  stack <- schema_wrappers()$stack
  stack$components[[1]] <- c(list(name = "a", membership = "in_a"), source)
  shared <- schema_wrappers()$shared
  shared$source <- stack
  for (p in list(source, stack, shared)) {
    expect_no_error(check_json_duplicate_keys(p))
  }

  # The exemption is about document roles, not names or dotted paths.
  fake <- list(execution = list(frame_digest = duplicate))
  for (metadata in list(
    fake,
    source,
    list("execution.frame_digest" = duplicate)
  )) {
    p <- schema_document()
    p$annotations <- list("example.org" = metadata)
    expect_error(
      check_json_duplicate_keys(p),
      class = "samplyr_error_design_file_malformed"
    )
  }
  source$execution <- list(frame_digest = list(), frame_digest = list())
  expect_error(
    check_json_duplicate_keys(source),
    class = "samplyr_error_design_file_malformed"
  )
  source$execution <- list(frame_digest = list(), seed = 1, seed = 2)
  expect_error(
    check_json_duplicate_keys(source),
    class = "samplyr_error_design_file_malformed"
  )
  shared$source$components[[2]]$design$stages[[1]]$draw$n <- duplicate
  expect_error(
    check_json_duplicate_keys(shared),
    class = "samplyr_error_design_file_malformed"
  )
})

test_that("native contract validation does not require samplyr constructors", {
  for (p in schema_wrappers()) {
    expect_length(serialization_contract_errors(p), 0)
    p$unknown_selection_rule <- "ignored?"
    expect_gt(length(serialization_contract_errors(p)), 0)
  }
})

test_that("a broken installed contract is an internal error", {
  expect_error(
    serialization_contract_errors(list(), format = "not-a-format"),
    class = "samplyr_error_internal"
  )
})

test_that("the expected hits of a cube sample drawn with replacement are kept in a file", {
  design <- sampling_design() |> draw(n = 5, method = "cube_wr")
  text <- design_json(design)
  expect_identical(read_design(text)$stages[[1]]$draw_spec$method, "cube_wr")

  payload <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  method <- payload$design$stages[[1]]$draw$method
  expect_identical(method$probability_quantity, "expected_hits")
  payload$design$stages[[1]]$draw$method$probability_quantity <-
    "inclusion_probability"
  expect_error(
    read_design(schema_json(payload)),
    regexp = "must be valid and consistent",
    class = "samplyr_error_design_file_malformed"
  )
})

## Text of a file in messages

# cli evaluates the code between braces of a message template. Every key and
# every string of a document is replaced in turn by a call that counts its
# evaluations, and the document is read, printed, validated, executed and
# replayed. A string kept as a value must appear unchanged, and never run.
test_that("text of a design file is never evaluated", {
  skip_if_slow()
  frame <- data.frame(id = 1:24, h = rep(c("a", "b"), 12), x = 1:24)
  design <- sampling_design(title = "t") |>
    stratify_by(h, alloc = "equal") |>
    draw(n = 6)
  sample <- suppressWarnings(execute(design, frame, seed = 1))
  documents <- lapply(
    list(
      design = design_json(design, frame = frame),
      sample = design_json(sample, frame = frame)
    ),
    jsonlite::fromJSON,
    simplifyVector = FALSE
  )

  # The counter is found from any environment, as a base function would be.
  ran <- 0L
  assign(
    "samplyr_probe",
    function() {
      ran <<- ran + 1L
      "x"
    },
    envir = globalenv()
  )
  withr::defer(rm("samplyr_probe", envir = globalenv()))
  probe <- "{samplyr_probe()}"
  cli::format_inline(probe)
  expect_identical(ran, 1L)
  ran <- 0L

  paths_of <- function(x, path = integer(0)) {
    if (!is.list(x)) {
      return(if (is.character(x)) list(path))
    }
    c(
      if (length(path) > 0L) list(path),
      unlist(
        lapply(seq_along(x), function(i) paths_of(x[[i]], c(path, i))),
        recursive = FALSE
      )
    )
  }
  use <- function(document) {
    file <- withr::local_tempfile(fileext = ".json")
    writeLines(schema_json(document), file)
    quiet <- function(expr) {
      try(suppressWarnings(suppressMessages(expr)), silent = TRUE)
    }
    restored <- quiet(read_design(file))
    if (inherits(restored, "try-error")) {
      return(FALSE)
    }
    utils::capture.output(quiet(print(restored)))
    quiet(validate_frame(restored, frame))
    quiet(replay_design(restored, frame))
    quiet(replay_design(restored, frame, fingerprint = "ignore"))
    TRUE
  }

  tried <- 0L
  for (nm in names(documents)) {
    document <- documents[[nm]]
    for (path in paths_of(document)) {
      edited <- list()
      if (is.character(document[[path]])) {
        edited$value <- document
        edited$value[[path]] <- probe
      }
      parent <- path[-length(path)]
      keys <- names(if (length(parent)) document[[parent]] else document)
      if (!is.null(keys)) {
        keys[path[length(path)]] <- probe
        edited$key <- document
        if (length(parent)) {
          names(edited$key[[parent]]) <- keys
        } else {
          names(edited$key) <- keys
        }
      }
      for (kind in names(edited)) {
        use(edited[[kind]])
        tried <- tried + 1L
        expect_identical(
          ran,
          0L,
          info = paste(nm, kind, paste(path, collapse = "."))
        )
        ran <- 0L
      }
    }
  }
  expect_gt(tried, 200L)
})

test_that("a frame whose column names contain braces is reported", {
  frame <- data.frame(id = 1:10, x = 1:10)
  names(frame)[2] <- "a{b}"
  file <- withr::local_tempfile(fileext = ".json")
  sample <- sampling_design() |> draw(n = 3) |> execute(frame, seed = 1)
  write_design(sample, file, frame = frame)
  restored <- read_design(file)
  error <- expect_error(
    replay_design(restored, frame["id"]),
    class = "samplyr_error_replay_frame_mismatch"
  )
  expect_match(conditionMessage(error), "a{b}", fixed = TRUE)
  expect_message(
    validate_frame(restored, frame["id"]),
    class = "samplyr_message_frame_fingerprint"
  )
})
