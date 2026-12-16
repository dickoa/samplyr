## share_weights(): the generalized weight share method

# The oracle is exact enumeration, not Monte Carlo. The source population is
# small enough that every sample is listed, so each expectation is an average
# over known probabilities.

## The worked population
# Source {a, b, c, d}, srswor n = 2, so six samples at 1/6 and every weight 2.
# Target clusters: H1 = {t1 <- a b, t2 <- a, t5 unlinked}, H2 = {t3 <- c d}
# and H3 = {t4}, which has no links. `a` links twice into H1.

gwsm_source_frame <- function() {
  data.frame(unit = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
}

gwsm_targets <- function() {
  data.frame(
    tid = c("t1", "t2", "t5", "t3", "t4"),
    hh = c("H1", "H1", "H1", "H2", "H3"),
    y = c(1, 10, 100, 1000, 10000),
    stringsAsFactors = FALSE
  )
}

gwsm_links <- function() {
  data.frame(
    unit = c("a", "a", "b", "c", "d"),
    tid = c("t1", "t2", "t1", "t3", "t3"),
    stringsAsFactors = FALSE
  )
}

# One executed tbl_sample per subset of size 2. The seeds only produce sample
# objects, and srswor gives all six subsets probability 1/6.
gwsm_all_samples <- function() {
  frame <- gwsm_source_frame()
  seen <- list()
  for (s in 1:200) {
    smp <- sampling_design() |> draw(n = 2) |> execute(frame, seed = s)
    key <- paste(sort(smp$unit), collapse = "")
    if (is.null(seen[[key]])) {
      seen[[key]] <- smp
    }
  }
  seen
}

gwsm_share <- function(sample, within_mode, ...) {
  targets <- gwsm_targets()
  links <- gwsm_links()
  args <- list(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    multiplicity = quote(complete_links()),
    ...
  )
  # `args$within <- NULL` would drop the element, so single brackets pass NULL.
  args["within"] <- list(switch(
    within_mode,
    cluster = quote(hh),
    singleton = NULL,
    extended = quote(extend_links(hh))
  ))
  do.call(share_weights, args)
}

## Expectations, by exact enumeration

test_that("the clustered estimator is exactly unbiased for reachable clusters", {
  skip_if_slow()
  samples <- gwsm_all_samples()
  expect_length(samples, 6L)

  totals <- vapply(
    samples,
    function(s) {
      r <- gwsm_share(s, "cluster")
      sum(r$.weight * r$y)
    },
    numeric(1)
  )

  # The mean over the six equally likely samples is exactly the reachable total.
  reachable <- sum(gwsm_targets()$y[gwsm_targets()$hh != "H3"])
  expect_equal(mean(totals), reachable)
  expect_equal(mean(totals), 1111)
})

test_that("the downward bias from an unreachable cluster is exactly its total", {
  skip_if_slow()
  samples <- gwsm_all_samples()
  totals <- vapply(
    samples,
    function(s) {
      r <- gwsm_share(s, "cluster")
      sum(r$.weight * r$y)
    },
    numeric(1)
  )

  # Pin the size of the failure, not just its presence.
  population <- sum(gwsm_targets()$y)
  expect_equal(population - mean(totals), 10000)
})

test_that("cluster elimination is unbiased too, and is not the clustered method", {
  skip_if_slow()
  samples <- gwsm_all_samples()

  extended <- vapply(
    samples,
    function(s) {
      r <- gwsm_share(s, "extended")
      sum(r$.weight * r$y)
    },
    numeric(1)
  )
  clustered <- vapply(
    samples,
    function(s) {
      r <- gwsm_share(s, "cluster")
      sum(r$.weight * r$y)
    },
    numeric(1)
  )

  # Both unbiased over the same reachable population...
  expect_equal(mean(extended), 1111)
  expect_equal(mean(clustered), 1111)
  # ...and different sample by sample: clustering gives a different weight.
  expect_false(isTRUE(all.equal(extended, clustered)))
})

test_that("singleton clusters lose the units that have no separate link", {
  skip_if_slow()
  samples <- gwsm_all_samples()
  totals <- vapply(
    samples,
    function(s) {
      r <- gwsm_share(s, "singleton")
      sum(r$.weight * r$y)
    },
    numeric(1)
  )

  # With every unit as a separate cluster, t5 is uncovered: the bias is H3 + t5.
  expect_equal(mean(totals), 1111 - 100)
})

test_that("the three within modes give three distinct weights", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ac"]]

  w <- lapply(c("cluster", "singleton", "extended"), function(m) {
    r <- gwsm_share(s, m)
    stats::setNames(r$.weight, r$tid)
  })

  # Sample {a, c}: t1 gets 2 * 2/3 clustered, 2 * 1/2 extended, 1 singleton.
  expect_equal(unname(w[[1]][["t1"]]), 4 / 3)
  expect_equal(unname(w[[3]][["t1"]]), 1)
  expect_equal(unname(w[[2]][["t1"]]), 1)
  expect_equal(unname(w[[2]][["t2"]]), 2)
  # t1 and t2 share a cluster, so only the singleton form separates them.
  expect_equal(unname(w[[1]][["t1"]]), unname(w[[1]][["t2"]]))
  expect_false(isTRUE(all.equal(
    unname(w[[2]][["t1"]]),
    unname(w[[2]][["t2"]])
  )))
})

## Constraint 2.1: the two findings that point in opposite directions

test_that("a unit with no direct link receives the weight of its cluster", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ac"]]
  r <- gwsm_share(s, "cluster")

  t5 <- r[r$tid == "t5", ]
  t1 <- r[r$tid == "t1", ]

  # Lavallee Figure 2.1, unit 7: a weight for these units is intended.
  expect_equal(nrow(t5), 1L)
  expect_identical(t5$.unit_links, 0)
  expect_equal(t5$.weight, t1$.weight)
})

test_that("an unreached cluster contributes no rows rather than zero-weight rows", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ac"]]
  r <- gwsm_share(s, "cluster")

  # c links to t3, so H2 is reached. H3 is unreachable and absent.
  expect_false("t4" %in% r$tid)
  expect_true(all(r$.weight > 0))
})

test_that("the link columns report the unit and the cluster separately", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")
  h1 <- r[r$hh == "H1", ]

  # L[t1] = 2, L[t2] = 1, L[t5] = 0, and the cluster denominator is their sum.
  expect_identical(
    stats::setNames(h1$.unit_links, h1$tid),
    c(t1 = 2, t2 = 1, t5 = 0)
  )
  expect_true(all(h1$.cluster_links == 3))
})

## The denominator is a choice, and both choices are honored

test_that("a supplied multiplicity that differs from the links is used as given", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()
  # t1 has four links in the population, not the two recorded.
  targets$L <- c(4, 1, 0, 2, 0)

  supplied <- share_weights(
    s,
    targets = targets,
    links = gwsm_links(),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = L
  )
  counted <- gwsm_share(s, "cluster")

  # The two must disagree, or ignoring the supplied column would pass.
  expect_identical(supplied$.unit_links[supplied$tid == "t1"], 4)
  expect_identical(counted$.unit_links[counted$tid == "t1"], 2)
  expect_false(isTRUE(all.equal(
    supplied$.weight[supplied$tid == "t1"],
    counted$.weight[counted$tid == "t1"]
  )))
  # Cluster denominator 5, not 3: `a` has two links into H1 and `b` one.
  expect_equal(
    supplied$.weight[supplied$tid == "t1"],
    2 * (2 / 5) + 2 * (1 / 5)
  )
  expect_equal(counted$.weight[counted$tid == "t1"], 2 * (2 / 3) + 2 * (1 / 3))
})

test_that("a supplied multiplicity must be a finite whole count", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  share <- function(L) {
    targets <- gwsm_targets()
    targets$L <- L
    share_weights(
      s,
      targets = targets,
      links = gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = L
    )
  }

  for (bad in list(0.5, Inf, -Inf, -1, NA)) {
    expect_error(
      share(c(bad, 1, 0, 2, 0)),
      class = "samplyr_error_share_weights_multiplicity",
      info = format(bad)
    )
  }
  # Zero and large whole counts are counts.
  expect_no_error(share(c(1e6, 1, 0, 2, 0)))

  # Distinct sampled links cannot exceed a target's population multiplicity.
  expect_error(
    share(c(1, 1, 0, 2, 0)),
    class = "samplyr_error_share_weights_multiplicity"
  )

  # Census fixture where a target declares L = 1 with two sampled links.
  census <- sampling_design() |> draw(frac = 1) |> execute(gwsm_source_frame())
  targets_low <- gwsm_targets()
  targets_low$L <- c(1, 1, 0, 2, 0)
  expect_error(
    share_weights(
      census,
      targets = targets_low,
      links = gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = L
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )

  # Under extend_links(), extended cluster H1 is reached by both `a` and `b`.
  targets_ext <- gwsm_targets()
  targets_ext$L <- c(1, 1, 1, 2, 0)
  expect_error(
    share_weights(
      census,
      targets = targets_ext,
      links = gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = extend_links(hh),
      multiplicity = L
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("multiplicity has no default, and the error gives the reason", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]

  expect_error(
    share_weights(
      s,
      gwsm_targets(),
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("within has no default and is never inferred", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]

  expect_error(
    share_weights(
      s,
      gwsm_targets(),
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_within"
  )
})

test_that("the markers stop with an error when called alone", {
  expect_error(complete_links(), class = "samplyr_error_marker_misused")
  expect_error(extend_links(x), class = "samplyr_error_marker_misused")
})

test_that("with extend_links, a supplied multiplicity must be constant in a cluster", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()
  targets$L <- c(2, 1, 0, 2, 0)

  # After extension a cluster shares its links, so a varying L is un-extended.
  expect_error(
    share_weights(
      s,
      targets,
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = extend_links(hh),
      multiplicity = L
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

## The operator and the record

test_that("the operator reproduces the weights it was recorded with", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")
  record <- attr(r, "metadata")$weight_share

  expect_identical(
    apply_share_operator(record$operator, s$.weight),
    r$.weight
  )
  expect_identical(record$operator$n_source, nrow(s))
  expect_identical(record$operator$n_target, nrow(r))
})

test_that("the record describes the transformation that was run", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")
  record <- attr(r, "metadata")$weight_share

  expect_identical(record$within_mode, "cluster")
  expect_identical(record$target_cluster, "hh")
  expect_identical(record$denominator$mode, "complete_links")
  expect_identical(record$denominator$scale, "binary")
  expect_identical(record$target_key_cols, "tid")
  expect_identical(record$source_key_cols, "unit")
  expect_identical(record$coverage$target_scope, "reached")
  # The reader accepts it, which is what the export path will do.
  expect_no_error(prepare_weight_share_record(record, "A test"))
})

test_that("the result keeps the source design and reports the shared contract", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")

  expect_s3_class(r, "tbl_sample")
  expect_identical(sample_weight_contract(r), "shared")
  # The recorded design still describes selection from the source population.
  expect_identical(get_design(r), get_design(s))
  expect_silent(check_sample_unmodified(r, "test"))
  expect_identical(
    verify_weight_share_alignment(r, attr(r, "metadata")$weight_share),
    "ok"
  )
})

test_that("coverage is recorded, and a reached scope records no unreachable cluster", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]

  reached <- gwsm_share(s, "cluster")$.weight
  cov_reached <- attr(
    gwsm_share(s, "cluster"),
    "metadata"
  )$weight_share$coverage
  cov_pop <- attr(
    gwsm_share(s, "cluster", target_scope = "population"),
    "metadata"
  )$weight_share$coverage

  expect_identical(cov_reached$target_scope, "reached")
  expect_null(cov_reached$orphan_clusters)
  expect_identical(cov_pop$target_scope, "population")
  # H3 has no links at all, and only population scope shows it.
  expect_identical(cov_pop$orphan_clusters, "H3")
  expect_identical(cov_pop$n_target_clusters, 3L)
})

## Validation

test_that("duplicate link rows are rejected, not counted twice", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  links <- rbind(gwsm_links(), gwsm_links()[1, ])

  expect_error(
    share_weights(
      s,
      gwsm_targets(),
      links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_links"
  )
})

test_that("a link from a selected unit to an unknown target is rejected", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()[gwsm_targets()$tid != "t2", ]

  # Dropping t2 leaves a's link pointing nowhere, which would understate H1.
  expect_error(
    share_weights(
      s,
      targets,
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_coverage"
  )
})

test_that("keys must exist, match in type, and be complete", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()
  links <- gwsm_links()

  expect_error(
    share_weights(
      s,
      targets,
      links,
      by = c(nope = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )
  expect_error(
    share_weights(
      s,
      targets,
      links,
      by = c(unit = "nope"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )
  expect_error(
    share_weights(
      s,
      targets,
      links,
      by = "unit",
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )

  numeric_links <- links
  numeric_links$unit <- seq_len(nrow(links))
  expect_error(
    share_weights(
      s,
      targets,
      numeric_links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )

  na_targets <- targets
  na_targets$tid[1] <- NA
  expect_error(
    share_weights(
      s,
      na_targets,
      links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )
})

test_that("a target key that identifies two rows is rejected", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()
  targets$tid[2] <- "t1"

  expect_error(
    share_weights(
      s,
      targets,
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )
})

test_that("a generated column name used by the register is rejected", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  targets <- gwsm_targets()
  targets$.unit_links <- 1

  expect_error(
    share_weights(
      s,
      targets,
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_generated_column_collision"
  )
})

# Only the generated link columns were checked in targets, so a .weight
# column was replaced and a .sample_id column was kept in the result.
test_that("a column name reserved by samplyr in targets is rejected", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  for (col in c(".weight", ".sample_id", ".weight_1", ".replicate")) {
    targets <- gwsm_targets()
    targets[[col]] <- 1
    expect_error(
      share_weights(
        s,
        targets,
        gwsm_links(),
        by = c(unit = "unit"),
        to = c(tid = "tid"),
        within = hh,
        multiplicity = complete_links()
      ),
      col,
      fixed = TRUE,
      class = "samplyr_error_frame_reserved_names"
    )
  }
})

test_that("share_weights rejects a sample whose weights are already shared", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")

  expect_error(
    share_weights(
      r,
      gwsm_targets(),
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_weight_contract"
  )
})

test_that("share_weights rejects a modified sample and an object that is not a sample", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]

  expect_error(
    share_weights(
      gwsm_source_frame(),
      gwsm_targets(),
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_input"
  )
  expect_error(
    share_weights(
      s[1, ],
      gwsm_targets(),
      gwsm_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_modified_sample"
  )
})

test_that("dots must be empty and later arguments are matched by name", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]

  expect_error(
    share_weights(
      s,
      gwsm_targets(),
      gwsm_links(),
      c(unit = "unit"),
      c(tid = "tid"),
      hh,
      complete_links()
    ),
    class = "samplyr_error_unnamed_argument"
  )
})

## Print and summary of a shared sample

test_that("print and summary report that the weights are shared and the design is not", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster", target_scope = "population")

  header <- paste(capture.output(print(r)), collapse = "\n")
  expect_match(header, "shared")
  expect_match(header, "Shared from")

  txt <- capture.output(summary(r))
  block <- txt[which(txt == "Weight share") + 1:3]
  expect_match(block[1], "^  links     hh, [0-9]+/[0-9]+ clusters reached$")
  expect_match(block[2], "^  coverage  [0-9]+/[0-9]+ clusters reachable$")
  expect_match(block[3], "^  unlinked  [0-9]+ units? receives? the weight of")
  expect_true(any(startsWith(txt, "Source stage 1")))
})

test_that("a reached-scope summary states that coverage is not established", {
  skip_if_slow()
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")

  txt <- paste(capture.output(summary(r)), collapse = "\n")
  expect_match(txt, "\n  coverage  not established\n", fixed = TRUE)
  expect_no_match(txt, "reachable")
})

test_that("a shared summary describes its stages from the source sample", {
  # Two stages, so the digest line ("4/12 pools") differs from the line the
  # .fpc columns give when no digest is recorded.
  frame <- data.frame(
    unit = 1:120,
    ea = rep(1:24, each = 5),
    h = rep(c("a", "b"), each = 60),
    size = rep(rep(c(rep(1, 10), 40, 60), 2), each = 5)
  )
  targets <- data.frame(tid = 1:240, home = rep(1:120, 2))
  links <- data.frame(unit = targets$home, tid = targets$tid)
  design <- sampling_design() |>
    add_stage() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = 4, mos = size, method = "pps_brewer", certainty_size = 30) |>
    add_stage() |>
    draw(n = 2)
  stage_lines <- function(x) {
    # The heading shows whether the stage describes a source sample.
    txt <- capture.output(summary(x))
    txt <- txt[seq(grep("tage 1$", txt), which(txt == "Weights") - 1L)]
    txt[!grepl("tage [0-9]+$", txt)]
  }

  lines <- list()
  for (digest in c("summary", "none")) {
    s <- execute(design, frame, seed = 2, frame_digest = digest)
    r <- share_weights(
      s,
      targets,
      links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = tid,
      multiplicity = complete_links()
    )

    lines[[digest]] <- stage_lines(r)
    expect_identical(lines[[digest]], stage_lines(s))
    expect_no_match(lines[[digest]], "unavailable")
    expect_identical(summary(r)$certainty, c(stage_1 = 4L, stage_2 = 0L))
    expect_identical(summary(r)$n, 32L)
  }
  expect_match(lines$summary, "8/24 pools", all = FALSE)
})

## The gates apply to what this verb produces

test_that("a real shared sample meets the weight gates", {
  skip_if_slow()
  skip_if_not_installed("survey")
  s <- gwsm_all_samples()[["ab"]]
  r <- gwsm_share(s, "cluster")

  # The linearized export uses it as its source-target contributions.
  expect_false(is_null(attr(as_svydesign(r), "samplyr_weight_share")))
  expect_no_error(suppressWarnings(
    as_svrepdesign(r, type = "subbootstrap"),
    classes = "samplyr_warning_replicate_wr_first_stage"
  ))
  expect_error(
    r |> execute(gwsm_source_frame(), seed = 1),
    class = "samplyr_error_execute_weight_contract"
  )
})

## Markers: how they may be written, and what they do outside their argument

test_that("a marker may be namespace qualified", {
  frame <- data.frame(unit = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  sample <- sampling_design() |> draw(n = 2) |> execute(frame, seed = 1)
  targets <- data.frame(
    tid = c("t1", "t2"),
    hh = c("H1", "H1"),
    y = c(1, 10),
    imp = c(1, 1)
  )
  links <- data.frame(unit = c("a", "b"), tid = c("t1", "t2"), imp = c(1, 1))
  share <- function(multiplicity, within = quote(hh)) {
    do.call(
      share_weights,
      list(
        sample,
        targets = targets,
        links = links,
        by = c(unit = "unit"),
        to = c(tid = "tid"),
        within = within,
        multiplicity = multiplicity
      )
    )
  }

  # A marker is never evaluated, so the qualified spelling must be matched.
  plain <- share(quote(complete_links()))
  expect_identical(
    share(quote(samplyr::complete_links()))$.weight,
    plain$.weight
  )
  expect_identical(
    share(quote(complete_links()), quote(samplyr::extend_links(hh)))$.weight,
    share(quote(complete_links()), quote(extend_links(hh)))$.weight
  )
  expect_identical(
    share(quote(samplyr::weighted_links(
      imp,
      total = samplyr::complete_links()
    )))$.weight,
    share(quote(weighted_links(imp, total = complete_links())))$.weight
  )

  # Another package's call of the same name is not this marker.
  expect_error(
    share(str2lang("otherpkg::complete_links()")),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("share_weights accepts .data[[col]] in within and multiplicity", {
  frame <- data.frame(unit = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
  sample <- sampling_design() |> draw(n = 2) |> execute(frame, seed = 1)
  targets <- data.frame(
    tid = c("t1", "t2"),
    hh = c("H1", "H1"),
    mult = c(2, 2),
    tot = c(2, 2),
    stringsAsFactors = FALSE
  )
  links <- data.frame(
    unit = c("a", "b", "c", "d"),
    tid = c("t1", "t1", "t2", "t2"),
    imp = c(1, 1, 1, 1),
    stringsAsFactors = FALSE
  )

  w_col <- "hh"
  m_col <- "mult"
  b_col <- "imp"
  t_col <- "tot"

  bare_within <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = mult
  )
  pronoun_within <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = .data[[w_col]],
    multiplicity = .data[[m_col]]
  )
  expect_identical(pronoun_within$.weight, bare_within$.weight)

  bare_ext <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = extend_links(hh),
    multiplicity = complete_links()
  )
  pronoun_ext <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = extend_links(.data[[w_col]]),
    multiplicity = complete_links()
  )
  expect_identical(pronoun_ext$.weight, bare_ext$.weight)

  bare_wlinks <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = weighted_links(imp, total = tot)
  )
  pronoun_wlinks <- share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = .data[[w_col]],
    multiplicity = weighted_links(.data[[b_col]], total = .data[[t_col]])
  )
  expect_identical(pronoun_wlinks$.weight, bare_wlinks$.weight)
})

test_that("every marker stops with the same error when called alone", {
  withr::local_options(cli.num_colors = 1L, cli.unicode = FALSE)
  owners <- list(
    complete_links = c(
      "`share_weights(multiplicity = ...)`",
      "`weighted_links(total = ...)`"
    ),
    weighted_links = "`share_weights(multiplicity = ...)`",
    extend_links = "`share_weights(within = ...)`",
    bound = "`draw(aux = ...)`"
  )
  calls <- list(
    complete_links = function() complete_links(),
    weighted_links = function() weighted_links(a, total = b),
    extend_links = function() extend_links(a),
    bound = function() bound(a)
  )
  for (fn in names(calls)) {
    expect_error(calls[[fn]](), class = "samplyr_error_marker_misused")
    expect_error(calls[[fn]](), class = "samplyr_error")
    msg <- conditionMessage(rlang::catch_cnd(calls[[fn]]()))
    msg <- gsub("\\s+", " ", msg)
    expect_false(grepl("{.", msg, fixed = TRUE), label = fn)
    expect_true(grepl(paste0("`", fn, "()`"), msg, fixed = TRUE), label = fn)
    for (owner in owners[[fn]]) {
      expect_true(grepl(owner, msg, fixed = TRUE), label = fn)
    }
  }
})

test_that("by must identify the sample's rows", {
  # Twenty EAs of five households, one target of y = 10 per EA: the true
  # total is 200.
  frame <- data.frame(ea = rep(1:20, each = 5), hh = 1:100)
  households <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 10) |>
    execute(frame, seed = 1)
  targets <- data.frame(t = 1:20, y = 10, L = 1)
  ea_links <- data.frame(ea = 1:20, t = 1:20)
  # Each household would add its EA's weight once per row (a total of 1000).
  expect_error(
    share_weights(
      households,
      targets = targets,
      links = ea_links,
      by = c(ea = "ea"),
      to = c(t = "t"),
      within = NULL,
      multiplicity = complete_links()
    ),
    class = "samplyr_error_share_weights_keys"
  )
  expect_error(
    share_weights(
      households,
      targets = targets,
      links = ea_links,
      by = c(ea = "ea"),
      to = c(t = "t"),
      within = NULL,
      multiplicity = L
    ),
    class = "samplyr_error_share_weights_keys"
  )
  # The GWSM by hand: links at the households' level, or EAs as the units,
  # or one row per hit of a draw with replacement, all estimate 200.
  hh_links <- data.frame(hh = 1:100, t = rep(1:20, each = 5))
  shared <- share_weights(
    households,
    targets = targets,
    links = hh_links,
    by = c(hh = "hh"),
    to = c(t = "t"),
    within = NULL,
    multiplicity = complete_links()
  )
  expect_equal(sum(shared$.weight * shared$y), 200)
  eas <- sampling_design() |>
    draw(n = 10) |>
    execute(data.frame(ea = 1:20), seed = 1)
  shared <- share_weights(
    eas,
    targets = targets,
    links = ea_links,
    by = c(ea = "ea"),
    to = c(t = "t"),
    within = NULL,
    multiplicity = complete_links()
  )
  expect_equal(sum(shared$.weight * shared$y), 200)
  hits <- sampling_design() |>
    draw(n = 15, method = "srswr") |>
    execute(data.frame(ea = 1:20), seed = 3)
  expect_gt(anyDuplicated(hits$ea), 0)
  expect_no_error(
    share_weights(
      hits,
      targets = targets,
      links = ea_links,
      by = c(ea = "ea"),
      to = c(t = "t"),
      within = NULL,
      multiplicity = complete_links()
    )
  )
  # A later phase keeps the hits it reached under their phase-1 draw.
  phase2 <- sampling_design() |> draw(n = 12) |> execute(hits, seed = 4)
  expect_gt(anyDuplicated(phase2$ea), 0)
  shared <- share_weights(
    phase2,
    targets = targets,
    links = ea_links,
    by = c(ea = "ea"),
    to = c(t = "t"),
    within = NULL,
    multiplicity = complete_links()
  )
  # One link per EA: a target takes the summed weight of its EA's rows.
  by_hand <- tapply(phase2$.weight, phase2$ea, sum)
  expect_equal(
    shared$.weight[match(names(by_hand), shared$t)],
    as.vector(by_hand)
  )
})

test_that("a saved shared design prints its keys, links and receipt", {
  dwellings <- data.frame(dwelling_id = 1:20)
  s <- sampling_design() |> draw(n = 8) |> execute(dwellings, seed = 1)
  people <- data.frame(person_id = 1:40, total = 2)
  links <- data.frame(
    src = rep(1:20, each = 2),
    person_id = 1:40,
    importance = 1
  )
  shared <- share_weights(
    s,
    targets = people,
    links = links,
    by = c(dwelling_id = "src"),
    to = c(person_id = "person_id"),
    within = NULL,
    multiplicity = weighted_links(importance, total = total)
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(shared, path, frame = dwellings)
  design <- read_design(path)
  expect_identical(
    capture.output(print(design)),
    c(
      "Shared weight design",
      "",
      "source        dwelling_id = src",
      "targets       person_id",
      "within        none, each target unit is its own cluster",
      "multiplicity  weighted links, importance over total",
      "",
      "Receipt",
      "  executed  seed 1, 8 rows"
    )
  )
})

test_that("a receipt counts a single selected row in the singular", {
  frame <- data.frame(id = 1:10)
  one <- sampling_design() |> draw(n = 1) |> execute(frame, seed = 1)
  path <- withr::local_tempfile(fileext = ".json")
  write_design(one, path, frame = frame)
  printed <- format(read_design(path))
  expect_identical(printed[length(printed)], "  executed  seed 1, 1 row")
})
