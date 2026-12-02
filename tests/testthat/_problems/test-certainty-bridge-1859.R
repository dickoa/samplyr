# Extracted from test-certainty-bridge.R:1859

# prequel ----------------------------------------------------------------------
certainty_bridge_design <- function(plan = certainty_plan_fixture()) {
  sampling_design("bridge") |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    draw(n = plan)
}
certainty_tampered_file <- function(path, f) {
  doc <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  doc <- f(doc)
  out <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame())
  jsonlite::write_json(
    doc,
    out,
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null"
  )
  out
}
segment_frame <- function() {
  frame <- certainty_element_frame()
  frame$segment <- ceiling(frame$person / 100)
  frame$segment_size <- ave(
    frame$person,
    frame$psu_id,
    frame$segment,
    FUN = length
  )
  frame
}
segment_design <- function(plan, per_psu = 1) {
  sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    cluster_by(segment) |>
    draw(n = per_psu, method = "pps_systematic", mos = segment_size) |>
    add_stage()
}
systematic_jip <- function(pik) {
  ends <- cumsum(pik)
  starts <- ends - pik
  cuts <- sort(unique(c(0, 1, (c(starts, ends) %% 1))))
  out <- matrix(0, length(pik), length(pik))
  for (k in seq_len(length(cuts) - 1L)) {
    u <- (cuts[k] + cuts[k + 1L]) / 2 + 0:(ceiling(sum(pik)) - 1L)
    taken <- vapply(
      seq_along(pik),
      function(i) {
        any(u > starts[i] & u <= ends[i])
      },
      logical(1)
    )
    out[taken, taken] <- out[taken, taken] + (cuts[k + 1L] - cuts[k])
  }
  out
}
pair_design_frame <- function() {
  certainty_element_frame(certainty_pair_register())
}
pair_sample <- function(method = "pps_brewer", seed = 4) {
  frame <- pair_design_frame()
  frame$y <- (frame$person %% 7) + (frame$N %% 5)
  execute(
    certainty_zone_design(certainty_pair_fixture(), method),
    frame,
    seed = seed
  )
}
pair_hand_variance <- function(s) {
  d <- as.data.frame(s)
  rem <- d[!d$.certainty_1, ]
  t_psu <- tapply(rem$y * rem$.weight, rem$psu_id, sum)
  grp <- tapply(rem$.variance_group_1, rem$psu_id, unique)
  v_rem <- sum(vapply(
    split(t_psu, grp),
    function(t) length(t) / (length(t) - 1) * sum((t - mean(t))^2),
    numeric(1)
  ))
  cer <- d[d$.certainty_1, ]
  v_cer <- sum(vapply(
    split(cer, cer$psu_id),
    function(p) {
      n <- nrow(p)
      N <- p$.weight_2[1] * n
      N^2 * (1 - n / N) * stats::var(p$y) / n
    },
    numeric(1)
  ))
  v_rem + v_cer
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
skip_if_not_installed("svrep")
reached <- character(0)
checked <- character(0)
for (method in c("pps_brewer", "pps_systematic", "pps_cps", "pps_sampford")) {
    s <- suppressMessages(pair_sample(method))
    expected <- pair_hand_variance(s)
    designs <- list(
      fay_gen_rep = suppressWarnings(as_svrepdesign(s, type = "fay_gen_rep")),
      gen_boot = suppressWarnings(as_svrepdesign(
        s,
        type = "gen_boot",
        variance_options = list(exact_vcov = TRUE)
      ))
    )
    for (type in names(designs)) {
      expect_equal(
        stats::vcov(survey::svytotal(~y, designs[[type]]))[1],
        expected,
        tolerance = 1e-10,
        label = paste(method, type)
      )
      record <- attr(designs[[type]], "samplyr_replication")
      expect_true(record$exact)
      expect_identical(record$target, "collapsed")
      reached <- c(reached, paste(method, type))
    }
    # Every type that exports reads the stage as approximate, and the
    # preflight agrees with each export.
    report <- variance_estimators(s)
    exported <- !report$status %in% c("refused", "not applicable") &
      report$estimator != "Random groups"
    expect_true(all(report$status[exported] == "approximate"))
    for (type in c(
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
    )) {
      status <- report$status[
        report$call == sprintf('as_svrepdesign(x, type = "%s")', type)
      ]
      out <- tryCatch(
        {
          suppressWarnings(as_svrepdesign(s, type = type, replicates = 20))
          "ok"
        },
        error = function(e) class(e)[1]
      )
      expect_identical(
        out == "ok",
        status != "refused",
        label = paste(method, type, status, out)
      )
      checked <- c(checked, paste(method, type))
    }
  }
