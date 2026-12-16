## The report of a sample against its exports, where pieces combine

## Each fixture is a sample at a composition point: repeated hits, merged
## strata, a realized singleton, an extracted replicate, two phases. Finalized,
## occasion and provisional samples are left out, as the report does not assess
## them. For every row of variance_estimators(), the call the row names is run.
## A row reported supported or approximate must export and raise only the
## classes it names, and an unsupported row must stop with its class.

contract_quiet <- function(expr) {
  suppressMessages(
    expr,
    classes = c(
      "samplyr_message_certainty_selected",
      "samplyr_message_singleton_pool"
    )
  )
}

# The row's call, run on the sample, with few replicates where the type
# takes a count.
contract_outcome <- function(call, sample) {
  expr <- str2lang(call)
  counted <- c("bootstrap", "subbootstrap", "mrbbootstrap", "rwyb")
  if (
    identical(expr[[1]], quote(as_svrepdesign)) &&
      isTRUE(expr$type %in% counted)
  ) {
    expr$replicates <- 20
  }
  ve_capture(eval(expr, list(x = sample)))
}

contract_problems <- function(label, sample) {
  report <- contract_quiet(variance_estimators(sample))
  problems <- character(0)
  for (i in seq_len(nrow(report))) {
    row <- report[i, ]
    if (row$status == "not_applicable") {
      next
    }
    why <- ve_disagreement(row, contract_outcome(row$call, sample))
    if (!is.null(why)) {
      problems <- c(problems, paste0(label, " ", row$call, ": ", why))
    }
  }
  problems
}

# A phase 2 takes a seed no phase 1 here takes, seeks included.
contract_run <- function(
  design,
  frame = ve_frame(),
  seed = if (is_tbl_sample(frame)) 201L else 1L,
  ...
) {
  contract_quiet(execute(design, frame, seed = seed, ...))
}

# The first seed whose sample passes `keep`.
contract_seek <- function(build, keep, seeds = 1:200) {
  for (seed in seeds) {
    # A random-size draw may select nothing, which is an error in execute().
    s <- tryCatch(build(seed), error = function(e) NULL)
    if (!is.null(s) && keep(s)) {
      return(s)
    }
  }
  stop("No seed gave the fixture its premise.")
}

contract_fixtures <- function() {
  frame <- ve_frame()
  frame$vg <- ifelse(frame$stratum %in% c("A", "B"), "AB", frame$stratum)
  run <- function(design, data = frame, ...) contract_run(design, data, ...)
  repeated <- function(s) anyDuplicated(s$id) > 0L
  two_stage <- function(method, n = 8) {
    sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = n, method = method, mos = mos) |>
      add_stage() |>
      draw(n = 2)
  }
  phase1_wr <- contract_seek(
    function(seed) {
      run(
        sampling_design() |>
          draw(n = 60, method = "pps_multinomial", mos = mos),
        seed = seed
      )
    },
    repeated
  )
  phase1_pmr <- run(
    sampling_design() |> draw(n = 60, method = "pps_chromy", mos = mos),
    seed = 2,
    frame_digest = "full"
  )
  phase1_clusters <- run(
    sampling_design() |> cluster_by(cluster) |> draw(n = 8)
  )
  stack <- run(
    sampling_design() |> draw(n = 60, method = "pps_chromy", mos = mos),
    reps = 3,
    frame_digest = "full"
  )
  small <- data.frame(id = 1:12, h = rep(c("a", "b", "c"), 4), y = 1:12)
  list(
    element_pmr = run(
      sampling_design() |> draw(n = 60, method = "pps_chromy", mos = mos),
      frame_digest = "full"
    ),
    element_systematic_mr = run(
      sampling_design() |>
        draw(n = 60, method = "pps_systematic_mr", mos = mos),
      frame_digest = "full"
    ),
    element_multinomial = phase1_wr,
    element_srswr = run(
      sampling_design() |> draw(n = 40, method = "srswr")
    ),
    cluster_pmr = run(two_stage("pps_chromy", 12), frame_digest = "full"),
    cluster_multinomial = run(two_stage("pps_multinomial", 12)),
    cluster_brewer_certain = run(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8, method = "pps_brewer", mos = mos, certainty_size = 60) |>
        add_stage() |>
        draw(n = 2)
    ),
    merged_strata = run(
      sampling_design() |>
        stratify_by(stratum, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 4, D = 4), method = "systematic"),
      frame_digest = "full"
    ),
    poisson_one = contract_seek(
      function(seed) {
        run(
          sampling_design() |> draw(frac = 0.1, method = "bernoulli"),
          small,
          seed = seed
        )
      },
      function(s) nrow(s) == 1L
    ),
    poisson_one_per_stratum = contract_seek(
      function(seed) {
        run(
          sampling_design() |>
            stratify_by(h) |>
            draw(frac = 0.3, method = "bernoulli"),
          small,
          seed = seed
        )
      },
      function(s) nrow(s) == 3L && all(table(s$h) == 1L)
    ),
    take_all_below = run(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8) |>
        add_stage() |>
        draw(frac = 1)
    ),
    empty_parents = run(
      sampling_design() |>
        add_stage() |>
        cluster_by(cluster) |>
        draw(n = 8) |>
        add_stage() |>
        draw(frac = 0.2, method = "bernoulli", on_empty = "silent"),
      seed = 3
    ),
    partial = run(two_stage("pps_brewer"), stages = 1),
    replicated = stack,
    replicate_2 = dplyr::filter(stack, .replicate == 2),
    twophase_within = run(
      sampling_design() |>
        stratify_by(cluster) |>
        cluster_by(id) |>
        draw(n = 2),
      phase1_clusters
    ),
    twophase_across = run(
      sampling_design() |> cluster_by(id) |> draw(n = 10),
      phase1_clusters
    ),
    twophase_pmr_phase1 = run(
      sampling_design() |> draw(n = 10),
      phase1_pmr
    ),
    twophase_cube_wr_phase1 = run(
      sampling_design() |> draw(n = 10),
      run(
        sampling_design() |>
          draw(n = 60, method = "cube_wr", mos = mos, aux = x),
        seed = 2
      )
    ),
    twophase_wr_pps_phase2 = run(
      sampling_design() |> draw(n = 6, method = "pps_sampford", mos = mos),
      phase1_wr
    ),
    twophase_wr_srs_phase2 = run(
      sampling_design() |> draw(n = 10),
      phase1_wr
    ),
    twophase_clustered_pps = run(
      sampling_design() |>
        cluster_by(cluster) |>
        draw(n = 3, method = "pps_sampford", mos = mos),
      phase1_clusters
    )
  )
}

test_that("every report row agrees with its own call at the composition points", {
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  fixtures <- contract_fixtures()
  problems <- unlist(Map(contract_problems, names(fixtures), fixtures))
  expect_identical(problems, character(0))
})

test_that("the joint and random-groups rows agree with their calls for every family", {
  # The other sweeps of the report leave these two rows out. Executed once,
  # random groups are an error, and replicated, every other row is.
  skip_if_slow()
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- ve_frame()
  designs <- ve_designs()
  problems <- character(0)
  for (label in names(designs)) {
    once <- contract_run(designs[[label]], frame, frame_digest = "full")
    report <- contract_quiet(variance_estimators(once))
    rows <- report$estimator %in%
      c("Linearization, joint probabilities", "Random groups") &
      report$status != "not_applicable"
    for (i in which(rows)) {
      why <- ve_disagreement(
        report[i, ],
        contract_outcome(report$call[i], once)
      )
      if (!is.null(why)) {
        problems <- c(problems, paste(label, "once", report$call[i], why))
      }
    }
    replicated <- contract_run(designs[[label]], frame, reps = 2)
    problems <- c(
      problems,
      contract_problems(paste(label, "replicated"), replicated)
    )
  }
  expect_identical(problems, character(0))
  expect_length(designs, 46L)
})
