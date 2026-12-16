## Quantitative links

# Lavallee section 4.5 replaces the 0/1 link indicator with a non-negative
# importance, subject to Constraint 4.1 (each target cluster total > 0).
# Counting is the case where every link counts for one.

## The worked population
# Source {a, b, c, d}, srswor n = 2, every weight 2. H1 = {t1, t2}, H2 = {t3}.
# Importances a->t1 = 3, a->t2 = 1, b->t1 = 2, c->t3 = 4, d->t3 = 6,
# so B[t1] = 5, B[t2] = 1, B[t3] = 10, B[H1] = 6 and B[H2] = 10.

wl_source_frame <- function() {
  data.frame(unit = c("a", "b", "c", "d"), stringsAsFactors = FALSE)
}

wl_targets <- function() {
  data.frame(
    tid = c("t1", "t2", "t3"),
    hh = c("H1", "H1", "H2"),
    y = c(1, 10, 100),
    stringsAsFactors = FALSE
  )
}

wl_links <- function() {
  data.frame(
    unit = c("a", "a", "b", "c", "d"),
    tid = c("t1", "t2", "t1", "t3", "t3"),
    B = c(3, 1, 2, 4, 6),
    stringsAsFactors = FALSE
  )
}

wl_all_samples <- function() {
  frame <- wl_source_frame()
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

wl_share <- function(sample, targets = wl_targets(), links = wl_links(), ...) {
  share_weights(
    sample,
    targets = targets,
    links = links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = weighted_links(B, total = complete_links()),
    ...
  )
}

## Expectations

test_that("quantitative links are exactly unbiased", {
  skip_if_slow()
  samples <- wl_all_samples()
  expect_length(samples, 6L)

  totals <- vapply(
    samples,
    function(s) {
      r <- wl_share(s)
      sum(r$.weight * r$y)
    },
    numeric(1)
  )

  # Every cluster has a positive link total, so Constraint 4.1 holds.
  expect_equal(mean(totals), sum(wl_targets()$y))
  expect_equal(mean(totals), 111)
})

test_that("the weights agree with a hand-calculated B matrix", {
  skip_if_slow()
  r <- wl_share(wl_all_samples()[["ab"]])

  # Sample {a, b}: B[a, H1] = 3 + 1 = 4 and B[b, H1] = 2, over B[H1] = 6.
  expect_equal(unique(r$.weight[r$hh == "H1"]), 2 * (4 / 6) + 2 * (2 / 6))

  r2 <- wl_share(wl_all_samples()[["ac"]])
  # {a, c}: a has 4 of H1's 6, and c has 4 of H2's 10.
  expect_equal(unique(r2$.weight[r2$hh == "H1"]), 2 * (4 / 6))
  expect_equal(unique(r2$.weight[r2$hh == "H2"]), 2 * (4 / 10))
})

test_that("the weight is constant within a target cluster", {
  skip_if_slow()
  r <- wl_share(wl_all_samples()[["ab"]])
  h1 <- r[r$hh == "H1", ]

  # t1 and t2 differ in importance but share the cluster's denominator.
  expect_equal(length(unique(h1$.weight)), 1L)
  expect_false(isTRUE(all.equal(h1$.link_weight[1], h1$.link_weight[2])))
})

## Counting is the unit-importance case

test_that("unit importances reproduce complete_links() exactly", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  links <- wl_links()
  links$B <- 1

  weighted <- wl_share(s, links = links)
  counted <- share_weights(
    s,
    wl_targets(),
    wl_links(),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = complete_links()
  )

  expect_equal(weighted$.weight, counted$.weight)
  expect_equal(weighted$.link_weight, counted$.unit_links)
  expect_equal(weighted$.cluster_link_weight, counted$.cluster_links)
})

## The result columns

test_that("only the pair belonging to the scale in use is emitted", {
  skip_if_slow()
  quantitative <- wl_share(wl_all_samples()[["ab"]])
  counted <- share_weights(
    wl_all_samples()[["ab"]],
    wl_targets(),
    wl_links(),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = complete_links()
  )

  expect_true(all(
    c(".link_weight", ".cluster_link_weight") %in% names(quantitative)
  ))
  expect_false(any(c(".unit_links", ".cluster_links") %in% names(quantitative)))
  expect_true(all(c(".unit_links", ".cluster_links") %in% names(counted)))
  expect_false(any(
    c(".link_weight", ".cluster_link_weight") %in% names(counted)
  ))
})

test_that("the link columns contain the unit and cluster importance totals", {
  skip_if_slow()
  r <- wl_share(wl_all_samples()[["ab"]])

  expect_identical(
    stats::setNames(r$.link_weight, r$tid),
    c(t1 = 5, t2 = 1)
  )
  expect_true(all(r$.cluster_link_weight == 6))
})

test_that("a generated quantitative column name used by the register is rejected", {
  skip_if_slow()
  targets <- wl_targets()
  targets$.link_weight <- 1

  expect_error(
    wl_share(wl_all_samples()[["ab"]], targets = targets),
    class = "samplyr_error_generated_column_collision"
  )
})

## The population total is a choice here too

test_that("a supplied total that differs from the links is used as given", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  targets <- wl_targets()
  # The link table is incomplete: t1 has 9 in the population, not 5.
  targets$Btotal <- c(9, 1, 10)

  supplied <- share_weights(
    s,
    targets,
    wl_links(),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = weighted_links(B, total = Btotal)
  )
  counted <- wl_share(s)

  expect_identical(supplied$.link_weight[supplied$tid == "t1"], 9)
  expect_identical(counted$.link_weight[counted$tid == "t1"], 5)
  # Cluster total 10 rather than 6, with the same numerators.
  expect_equal(
    unique(supplied$.weight[supplied$hh == "H1"]),
    2 * (4 / 10) + 2 * (2 / 10)
  )
  expect_false(isTRUE(all.equal(
    unique(supplied$.weight[supplied$hh == "H1"]),
    unique(counted$.weight[counted$hh == "H1"])
  )))
})

## Constraint 4.1 and the other rejected inputs

test_that("a reached cluster whose importances total zero is rejected", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  targets <- wl_targets()
  targets$Btotal <- c(0, 0, 10)

  # H1 was reached, so a zero total is a contradiction, not an empty cluster.
  expect_error(
    share_weights(
      s,
      targets,
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = Btotal)
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("the zero-denominator error names a total only when one was given", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  links <- wl_links()
  links$B <- c(0, 0, 0, 4, 6)

  # The denominator is counted from `links`, so no supplied total is named.
  expect_error(
    share_weights(
      s,
      wl_targets(),
      links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = complete_links())
    ),
    regexp = "the total of a cluster is the sum of",
    class = "samplyr_error_share_weights_multiplicity"
  )

  # And where a total IS supplied, that is what the message states.
  targets <- wl_targets()
  targets$Btotal <- c(0, 0, 10)
  expect_error(
    share_weights(
      s,
      targets,
      links,
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = Btotal)
    ),
    regexp = "The total given for this cluster is zero",
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("weighted_links accepts its value by name and by position", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  targets <- wl_targets()
  targets$Btotal <- c(5, 1, 10)

  # `x` is the documented name, so it has to be a spelling that works.
  spellings <- list(
    quote(weighted_links(B, total = Btotal)),
    quote(weighted_links(x = B, total = Btotal)),
    quote(weighted_links(B, Btotal)),
    quote(weighted_links(total = Btotal, x = B))
  )
  results <- lapply(spellings, function(m) {
    do.call(
      share_weights,
      list(
        s,
        targets = targets,
        links = wl_links(),
        by = c(unit = "unit"),
        to = c(tid = "tid"),
        within = quote(hh),
        multiplicity = m
      )
    )
  })
  for (r in results[-1]) {
    expect_identical(r$.weight, results[[1]]$.weight)
    expect_identical(r$.link_weight, results[[1]]$.link_weight)
  }

  # The complete-register marker travels through the named spelling too.
  named <- do.call(
    share_weights,
    list(
      s,
      targets = targets,
      links = wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = quote(hh),
      multiplicity = quote(weighted_links(x = B, total = complete_links()))
    )
  )
  expect_identical(named$.weight, wl_share(s)$.weight)
})

test_that("a zero importance on one link is allowed if its cluster is positive", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  links <- wl_links()
  links$B[2] <- 0

  # Constraint 4.1 is about the cluster total, not about every link.
  r <- share_weights(
    s,
    wl_targets(),
    links,
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = weighted_links(B, total = complete_links())
  )
  expect_equal(unique(r$.weight[r$hh == "H1"]), 2 * (3 / 5) + 2 * (2 / 5))
  expect_identical(r$.link_weight[r$tid == "t2"], 0)
})

# A cluster linked to the sample only through links of importance 0 was
# kept with weight 0, counted as reached, and summary() stopped on the
# zero weight.
test_that("a link of importance zero reaches no cluster", {
  skip_if_slow()
  links <- wl_links()
  with_zero <- rbind(links, data.frame(unit = "a", tid = "t3", B = 0))
  for (s in wl_all_samples()) {
    r <- wl_share(s, links = with_zero)
    expect_equal(as.data.frame(r), as.data.frame(wl_share(s, links = links)))
    expect_true(all(r$.weight > 0))
    expect_no_error(summary(r))
  }
  # Sample {a, b} reaches H2 only through the link of importance 0.
  r <- wl_share(wl_all_samples()[["ab"]], links = with_zero)
  expect_identical(sort(unique(r$hh)), "H1")
  coverage <- attr(r, "metadata")$weight_share$coverage
  expect_identical(coverage$n_reached_clusters, 1L)
  # A cluster whose every importance is zero still fails Constraint 4.1.
  links$B[links$tid == "t3"] <- 0
  expect_error(
    wl_share(wl_all_samples()[["cd"]], links = links),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("negative and missing importances are rejected", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  negative <- wl_links()
  negative$B[1] <- -1
  expect_error(
    wl_share(s, links = negative),
    class = "samplyr_error_share_weights_multiplicity"
  )

  missing <- wl_links()
  missing$B[1] <- NA
  expect_error(
    wl_share(s, links = missing),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("infinite importances and totals are rejected", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  infinite <- wl_links()
  infinite$B[1] <- Inf
  expect_error(
    wl_share(s, links = infinite),
    class = "samplyr_error_share_weights_multiplicity"
  )

  targets <- wl_targets()
  targets$total <- c(Inf, 4, 10)
  expect_error(
    share_weights(
      s,
      targets,
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = total)
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )

  # Importances need not be whole numbers.
  fractional <- wl_links()
  fractional$B <- fractional$B / 4
  expect_no_error(wl_share(s, links = fractional))
})

test_that("weighted_links rejects columns and totals that do not exist", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  expect_error(
    share_weights(
      s,
      wl_targets(),
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(nope, total = complete_links())
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
  expect_error(
    share_weights(
      s,
      wl_targets(),
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = nope)
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
  expect_error(
    share_weights(
      s,
      wl_targets(),
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B)
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("quantitative links with cluster elimination are rejected", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  # Section 4.4 fixes no convention for the importance of an extended link.
  expect_error(
    share_weights(
      s,
      wl_targets(),
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = extend_links(hh),
      multiplicity = weighted_links(B, total = complete_links())
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

test_that("the quantitative markers stop with an error when called alone", {
  expect_error(
    weighted_links(x, total = y),
    class = "samplyr_error_marker_misused"
  )
  expect_error(complete_links(), class = "samplyr_error_marker_misused")
})

test_that("one completeness marker applies to both scales", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  expect_false(exists(
    "complete_weighted_links",
    envir = asNamespace("samplyr")
  ))
  expect_false("complete_weighted_links" %in% getNamespaceExports("samplyr"))

  quantitative <- wl_share(s)
  counted <- share_weights(
    s,
    wl_targets(),
    wl_links(),
    by = c(unit = "unit"),
    to = c(tid = "tid"),
    within = hh,
    multiplicity = complete_links()
  )
  expect_identical(
    attr(quantitative, "metadata")$weight_share$denominator$scale,
    "quantitative"
  )
  expect_identical(
    attr(counted, "metadata")$weight_share$denominator$scale,
    "binary"
  )

  # complete_weighted_links() is an ordinary unknown marker call.
  expect_error(
    do.call(
      share_weights,
      list(
        s,
        targets = wl_targets(),
        links = wl_links(),
        by = c(unit = "unit"),
        to = c(tid = "tid"),
        within = quote(hh),
        multiplicity = quote(weighted_links(
          B,
          total = complete_weighted_links()
        ))
      )
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})

## Record and export

test_that("the record names the quantitative scale and its total mode", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]

  asserted <- attr(wl_share(s), "metadata")$weight_share
  expect_identical(asserted$denominator$scale, "quantitative")
  # The stored mode tells a totalled register from a totalled count in a file.
  expect_identical(asserted$denominator$mode, "complete_weighted_links")
  expect_identical(
    asserted$generated_cols,
    weight_share_generated_cols$quantitative
  )
  expect_no_error(prepare_weight_share_record(asserted, "A test"))

  targets <- wl_targets()
  targets$Btotal <- c(5, 1, 10)
  supplied <- attr(
    share_weights(
      s,
      targets,
      wl_links(),
      by = c(unit = "unit"),
      to = c(tid = "tid"),
      within = hh,
      multiplicity = weighted_links(B, total = Btotal)
    ),
    "metadata"
  )$weight_share
  expect_identical(supplied$denominator$mode, "weighted_links")
  expect_identical(supplied$denominator$scale, "quantitative")
})

test_that("a quantitative sample exports to replicate weights like any other", {
  skip_if_slow()
  skip_if_not_installed("survey")
  s <- wl_all_samples()[["ab"]]
  r <- wl_share(s)

  rep_design <- as_svrepdesign(r, type = "JK1")
  expect_s3_class(rep_design, "svyrep.design")
  # The operator is the whole transformation, so no route is scale-specific.
  expect_equal(
    unname(stats::weights(rep_design, type = "sampling")),
    r$.weight
  )
  expect_false(is_null(attr(as_svydesign(r), "samplyr_weight_share")))
})

test_that("the operator reproduces the quantitative weights it recorded", {
  skip_if_slow()
  s <- wl_all_samples()[["ab"]]
  r <- wl_share(s)
  record <- attr(r, "metadata")$weight_share

  expect_identical(
    apply_share_operator(record$operator, s$.weight),
    r$.weight
  )
})

test_that("the summary reports the quantitative mode", {
  skip_if_slow()
  r <- wl_share(wl_all_samples()[["ab"]])

  txt <- capture.output(summary(r))
  expect_match(
    txt[which(txt == "Weight share") + 1L],
    "^  links     hh, [0-9]+/[0-9]+ clusters reached$"
  )
  expect_true(any(startsWith(txt, "Source stage 1")))
})

test_that("a weighted total below the sampled importances is rejected", {
  source <- sampling_design() |>
    draw(n = 10) |>
    execute(data.frame(s = 1:20), seed = 1)
  # Each target has two links of importance 0.5, so its total is 1.
  targets <- data.frame(t = 1:10, total = 1, low = 0.3)
  links <- data.frame(s = 1:20, t = rep(1:10, each = 2), importance = 0.5)
  shared <- share_weights(
    source,
    targets,
    links,
    by = c(s = "s"),
    to = c(t = "t"),
    within = NULL,
    multiplicity = weighted_links(importance, total = total)
  )
  expect_equal(sum(shared$.weight), 10)
  expect_error(
    share_weights(
      source,
      targets,
      links,
      by = c(s = "s"),
      to = c(t = "t"),
      within = NULL,
      multiplicity = weighted_links(importance, total = low)
    ),
    class = "samplyr_error_share_weights_multiplicity"
  )
})
