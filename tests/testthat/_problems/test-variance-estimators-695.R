# Extracted from test-variance-estimators.R:695

# prequel ----------------------------------------------------------------------
ve_frame <- function() {
  data.frame(
    id = sprintf("u%03d", 1:120),
    stratum = rep(c("A", "B", "C", "D"), each = 30),
    cluster = rep(sprintf("cl%02d", 1:24), each = 5),
    mos = rep(
      c(
        5,
        40,
        12,
        90,
        7,
        33,
        21,
        60,
        15,
        8,
        50,
        11,
        26,
        70,
        9,
        18,
        44,
        13,
        6,
        38,
        29,
        17,
        55,
        10
      ),
      each = 5
    ),
    x = rep(1:5, 24),
    lon = rep(1:12, 10),
    lat = rep(1:10, each = 12),
    y = (1:120) %% 7
  )
}
ve_designs <- function() {
  list(
    srs = sampling_design() |> draw(n = 20),
    stratified = sampling_design() |> stratify_by(stratum) |> draw(n = 4),
    two_per_stratum = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2),
    two_stage = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3) |>
      add_stage() |>
      draw(n = 2),
    one_per_psu = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3) |>
      add_stage() |>
      draw(n = 1),
    brewer = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = mos),
    brewer_two_stage = sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 6, method = "pps_brewer", mos = mos) |>
      add_stage() |>
      draw(n = 2),
    sampford_clusters = sampling_design() |>
      cluster_by(cluster) |>
      draw(n = 4, method = "pps_sampford", mos = mos),
    pps_systematic = sampling_design() |>
      draw(n = 10, method = "pps_systematic", mos = mos),
    systematic = sampling_design() |> draw(n = 12, method = "systematic"),
    systematic_census = sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 30, method = "systematic"),
    bernoulli = sampling_design() |> draw(frac = 0.2, method = "bernoulli"),
    pps_poisson = sampling_design() |>
      draw(n = 10, method = "pps_poisson", mos = mos),
    poisson_clusters = sampling_design() |>
      cluster_by(cluster) |>
      draw(frac = 0.3, method = "bernoulli"),
    later_poisson = sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 6) |>
      add_stage() |>
      draw(frac = 0.5, method = "bernoulli", on_empty = "silent"),
    srswr = sampling_design() |> draw(n = 15, method = "srswr"),
    multinomial_two_stage = sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 5, method = "pps_multinomial", mos = mos) |>
      add_stage() |>
      draw(n = 2),
    chromy = sampling_design() |>
      draw(n = 10, method = "pps_chromy", mos = mos),
    systematic_mr = sampling_design() |>
      draw(n = 10, method = "pps_systematic_mr", mos = mos),
    systematic_mr_two_stage = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_systematic_mr", mos = mos) |>
      add_stage() |>
      draw(n = 2),
    cube = sampling_design() |> draw(n = 12, method = "cube", aux = c(x)),
    lpm2 = sampling_design() |>
      draw(n = 12, method = "lpm2", spread = c(lon, lat)),
    singleton_stratum = sampling_design() |>
      stratify_by(stratum) |>
      draw(n = c(A = 1, B = 3, C = 3, D = 3)),
    sps = sampling_design() |> draw(n = 10, method = "pps_sps", mos = mos),
    certainty = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_brewer", mos = mos, certainty_size = 80),
    # A systematic draw of one per pool is a draw proportional to size.
    systematic_one = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 1, method = "systematic"),
    pps_systematic_one = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 1, method = "pps_systematic", mos = mos),
    systematic_mr_one = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 1, method = "pps_systematic_mr", mos = mos),
    systematic_one_per_psu = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3) |>
      add_stage() |>
      draw(n = 1, method = "systematic"),
    # Each stratum holds one certainty cluster, so one cluster is drawn.
    systematic_certain_plus_one = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_systematic", mos = mos, certainty_size = 55),
    # Stratum A's cluster of size 90 is taken once, the rest with replacement.
    multinomial_certainty = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_multinomial", mos = mos, certainty_size = 80),
    chromy_certainty_two_stage = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_chromy", mos = mos, certainty_size = 80) |>
      add_stage() |>
      draw(n = 2),
    systematic_mr_certainty = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_systematic_mr", mos = mos, certainty_size = 80),
    # Censuses. survey's JKn stops on a stratified one, BRR and Fay resampled
    # it, and the design alone did not show it.
    census = sampling_design() |> draw(frac = 1),
    stratified_census = sampling_design() |>
      stratify_by(stratum) |>
      draw(frac = 1),
    stratified_census_clusters = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(frac = 1),
    census_two_stage = sampling_design() |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(frac = 1) |>
      add_stage() |>
      draw(frac = 1),
    census_then_srs = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(frac = 1) |>
      add_stage() |>
      draw(n = 2),
    stratum_taken_whole = sampling_design() |>
      stratify_by(stratum) |>
      draw(n = c(A = 30, B = 4, C = 4, D = 6)),
    pps_census = sampling_design() |>
      draw(n = 120, method = "pps_brewer", mos = mos),
    # Inside a certainty PSU, stage 2 keeps its correction only when it drew
    # with equal probabilities and nothing below it samples.
    census_then_two_stages = sampling_design() |>
      add_stage() |>
      cluster_by(stratum) |>
      draw(frac = 1) |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 2),
    census_then_pps = sampling_design() |>
      add_stage() |>
      cluster_by(stratum) |>
      draw(frac = 1) |>
      add_stage() |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_brewer", mos = mos),
    certainty_then_pps = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = 80) |>
      add_stage() |>
      draw(n = 2, method = "pps_brewer", mos = x),
    one_per_stratum = sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 1),
    certainty_one_below = sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(cluster) |>
      draw(n = 2, method = "pps_brewer", mos = mos, certainty_size = 80) |>
      add_stage() |>
      draw(n = 1)
  )
}
ve_outcome <- function(
  key,
  sample,
  frame,
  twophase = FALSE,
  joint_source = sample
) {
  warnings <- character(0)
  error <- NA_character_
  withCallingHandlers(
    tryCatch(
      {
        pps <- if (twophase) {
          "brewer"
        } else if (identical(key, "joint")) {
          joint <- suppressWarnings(joint_expectation(joint_source, frame))
          survey::ppsmat(joint[[1]])
        }
        switch(
          key,
          linearization = as_svydesign(sample),
          joint = as_svydesign(sample, pps = pps),
          rwyb = as_svrepdesign(sample, type = "rwyb", replicates = 20),
          bootstrap = ,
          subbootstrap = ,
          mrbbootstrap = as_svrepdesign(sample, type = key, replicates = 20),
          as_svrepdesign(sample, type = key)
        )
      },
      error = function(e) {
        error <<- grep("^samplyr_error_", class(e), value = TRUE)[1] %|%
          class(e)[1]
      }
    ),
    warning = function(w) {
      warnings <<- c(
        warnings,
        grep("^samplyr_warning_", class(w), value = TRUE)[1]
      )
      invokeRestart("muffleWarning")
    },
    message = function(m) invokeRestart("muffleMessage")
  )
  list(error = error, warnings = unique(stats::na.omit(warnings)))
}
`%|%` <- function(x, y) if (is.na(x)) y else x
ve_allowed <- function(row) {
  text <- paste(row$class, row$sample_risk)
  regmatches(text, gregexpr("samplyr_(error|warning)_[a-z0-9_]+", text))[[1]]
}
ve_disagreement <- function(row, outcome) {
  allowed <- ve_allowed(row)
  stated <- if (is.na(row$class)) {
    character(0)
  } else {
    strsplit(row$class, ", ", fixed = TRUE)[[1]]
  }
  if (identical(row$status, "refused")) {
    # A risk the sample realizes can refuse before the stated refusal.
    risks <- setdiff(allowed, stated)
    if (!identical(outcome$error, stated[1]) && !outcome$error %in% risks) {
      return(paste(
        "refused with",
        stated[1],
        "but the export gave",
        outcome$error
      ))
    }
    return(NULL)
  }
  if (!is.na(outcome$error) && !outcome$error %in% allowed) {
    return(paste("the export refused with", outcome$error))
  }
  if (is.na(outcome$error) && !all(stated %in% outcome$warnings)) {
    return(paste(
      "stated",
      paste(setdiff(stated, outcome$warnings), collapse = ", "),
      "was not raised"
    ))
  }
  unexpected <- setdiff(outcome$warnings, allowed)
  if (length(unexpected) > 0) {
    return(paste("unreported", paste(unexpected, collapse = ", ")))
  }
  NULL
}
ve_check <- function(
  label,
  design,
  frame,
  seeds = 1:2,
  report = variance_estimators(design, frame)
) {
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  problems <- character(0)
  for (seed in seeds) {
    sample <- suppressMessages(suppressWarnings(
      execute(design, frame, seed = seed)
    ))
    for (i in seq_along(keys)) {
      row <- report[i, ]
      if (row$status == "not applicable" || keys[i] == "random_groups") {
        next
      }
      outcome <- ve_outcome(keys[i], sample, frame)
      why <- ve_disagreement(row, outcome)
      if (!is_null(why)) {
        problems <- c(
          problems,
          paste0(label, " seed ", seed, " ", keys[i], ": ", why)
        )
      }
    }
  }
  problems
}
ve_sample_cases <- function() {
  strata <- function(st, vg = NULL, y = seq_along(st)) {
    f <- data.frame(id = seq_along(st), st = st, y = y)
    if (!is_null(vg)) {
      f$vg <- vg
    }
    f
  }
  psus <- data.frame(
    h = rep(c("A", "B"), c(4, 16)),
    psu = rep(1:6, c(2, 2, 4, 4, 4, 4)),
    y = 1:20
  )
  later <- expand.grid(k = 1:3, sst = 1:4, ea = 1:6)
  later$region <- ifelse(later$ea <= 3, "n", "s")
  later$pair <- (later$sst + 1) %/% 2
  later$y <- seq_len(nrow(later)) %% 9
  list(
    odd_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 3)), c(rep("p", 8), NA, NA, NA))
    ),
    even_census_beside_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = c(A = 1, B = 1, C = 2)),
      strata(rep(c("A", "B", "C"), c(4, 4, 2)), c(rep("p", 8), "x", "q"))
    ),
    pooled_pair = list(
      sampling_design() |>
        stratify_by(st, variance_strata = vg) |>
        draw(n = 1),
      strata(rep(c("A", "B"), each = 4), "p")
    ),
    odd_take = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 2, C = 3)),
      strata(rep(c("A", "B", "C"), c(4, 4, 6)))
    ),
    lone_stratum = list(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(A = 2, B = 1)),
      strata(rep(c("A", "B"), each = 4))
    ),
    srs_ten = list(
      sampling_design() |> draw(n = 10),
      strata(rep("A", 100))
    ),
    certain_psu_one_below = list(
      sampling_design() |>
        stratify_by(h) |>
        cluster_by(psu) |>
        draw(n = c(A = 2, B = 2)) |>
        add_stage() |>
        draw(frac = 0.5),
      psus
    ),
    later_declared = list(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = 2) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    ),
    later_stratified = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(n = 3) |>
        add_stage() |>
        stratify_by(sst) |>
        draw(n = 1),
      later
    ),
    later_declared_census = list(
      sampling_design() |>
        cluster_by(ea) |>
        draw(frac = 1) |>
        add_stage() |>
        stratify_by(sst, variance_strata = pair) |>
        draw(n = 1),
      later
    )
  )
}
ve_sweep_cases <- function() {
  grid <- lapply(ve_designs(), function(d) list(d, ve_frame()))
  c(grid, ve_sample_cases())
}
ve_sample_sweep <- function(
  cases = ve_sweep_cases(),
  levels = c("none", "summary", "full")
) {
  quiet <- function(expr) suppressMessages(suppressWarnings(expr))
  keys <- vapply(samplyr:::estimator_catalog(), `[[`, "", "key")
  rows <- list()
  for (label in names(cases)) {
    design <- cases[[label]][[1]]
    frame <- cases[[label]][[2]]
    for (level in levels) {
      sample <- quiet(execute(design, frame, seed = 1, frame_digest = level))
      reports <- list(
        sample = quiet(variance_estimators(sample)),
        sample_frame = quiet(variance_estimators(sample, frame))
      )
      for (i in seq_along(keys)) {
        if (keys[i] %in% c("joint", "random_groups")) {
          next
        }
        outcome <- NULL
        for (route in names(reports)) {
          row <- reports[[route]][i, ]
          if (row$status == "not applicable") {
            next
          }
          outcome <- outcome %||% ve_outcome(keys[i], sample, frame)
          why <- ve_disagreement(row, outcome)
          rows[[length(rows) + 1L]] <- data.frame(
            case = label,
            level = level,
            route = route,
            key = keys[i],
            status = row$status,
            class = row$class,
            decided_by = row$decided_by,
            risk = paste(ve_allowed(row), collapse = " "),
            risk_text = row$sample_risk,
            export_error = outcome$error,
            export_warnings = paste(outcome$warnings, collapse = " "),
            disagreement = why %||% NA_character_
          )
        }
      }
    }
  }
  do.call(rbind, rows)
}

# test -------------------------------------------------------------------------
skip_if_slow()
skip_if_not_installed("survey")
skip_if_not_installed("svrep")
sweep <- ve_sample_sweep()
bad <- sweep[!is.na(sweep$disagreement), ]
no_digest <- c(
    "pps_census sample bootstrap",
    "pps_census sample BRR",
    "pps_census sample Fay",
    "pps_census sample JKn",
    "pps_census sample mrbbootstrap",
    "pps_census sample subbootstrap",
    "pps_systematic_one sample linearization",
    "systematic_census sample bootstrap",
    "systematic_census sample BRR",
    "systematic_census sample Fay",
    "systematic_census sample fay_gen_rep",
    "systematic_census sample gen_boot",
    "systematic_census sample linearization",
    "systematic_census sample mrbbootstrap",
    "systematic_census sample rwyb",
    "systematic_census sample subbootstrap",
    "systematic_certain_plus_one sample linearization",
    "systematic_mr_one sample linearization",
    "systematic_one sample linearization",
    "systematic_one_per_psu sample bootstrap",
    "systematic_one_per_psu sample JKn",
    "systematic_one_per_psu sample linearization",
    "systematic_one_per_psu sample subbootstrap"
  )
expect_setequal(
    paste(bad$case, bad$route, bad$key, bad$level),
    paste(no_digest, "none")
  )
st <- function(x) ifelse(is.na(x), "", x)
unstated <- is.na(sweep$export_error) &
    mapply(
      function(class, raised) {
        raised <- strsplit(st(raised), " ", fixed = TRUE)[[1]]
        length(setdiff(raised, strsplit(st(class), ", ", fixed = TRUE)[[1]])) >
          0L
      },
      sweep$class,
      sweep$export_warnings
    )
u <- sweep[unstated, ]
expect_setequal(
    paste(u$case, u$route, u$key, u$level),
    paste(
      c(
        "certain_psu_one_below sample linearization",
        "certainty sample linearization",
        "certainty_one_below sample linearization",
        "certainty_then_pps sample bootstrap",
        "certainty_then_pps sample BRR",
        "certainty_then_pps sample Fay",
        "certainty_then_pps sample JKn",
        "certainty_then_pps sample subbootstrap",
        "lone_stratum sample linearization",
        "one_per_psu sample linearization",
        "one_per_stratum sample linearization",
        "pps_systematic_one sample linearization",
        "singleton_stratum sample linearization",
        "systematic_certain_plus_one sample linearization",
        "systematic_mr_one sample linearization",
        "systematic_one sample linearization",
        "systematic_one_per_psu sample linearization"
      ),
      "none"
    )
  )
