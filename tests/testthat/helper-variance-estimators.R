## The report of variance_estimators() against what the exports raise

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

# One design per case, named by what it exercises.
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
    scps = sampling_design() |>
      draw(n = 12, method = "scps", mos = mos, spread = c(lon, lat)),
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
    # Each stratum has one certainty cluster, so one cluster is drawn.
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

# What an expression raised: the first samplyr error class, and the samplyr
# warning classes.
ve_capture <- function(expr) {
  warnings <- character(0)
  error <- NA_character_
  withCallingHandlers(
    tryCatch(
      expr,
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

# What an estimator's export raised.
ve_outcome <- function(
  key,
  sample,
  frame,
  twophase = FALSE,
  joint_source = sample
) {
  ve_capture({
    pps <- if (twophase) {
      "brewer"
    } else if (identical(key, "joint")) {
      joint <- joint_expectation(joint_source, frame)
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
  })
}

`%|%` <- function(x, y) if (is.na(x)) y else x

# Classes a row allows: those it states and those its sample risks name.
ve_allowed <- function(row) {
  text <- paste(row$class, row$sample_risk)
  regmatches(text, gregexpr("samplyr_(error|warning)_[a-z0-9_]+", text))[[1]]
}

# A report row and an export outcome disagree when an error was not raised,
# a stated class was not raised, or something else was.
ve_disagreement <- function(row, outcome) {
  allowed <- ve_allowed(row)
  stated <- if (is.na(row$class)) {
    character(0)
  } else {
    strsplit(row$class, ", ", fixed = TRUE)[[1]]
  }
  if (identical(row$status, "unsupported")) {
    # A risk the sample realizes can stop with an error before the stated one.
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

# The report's estimator label of each export type.
ve_labels <- c(
  linearization = "Taylor linearization",
  JK1 = "Jackknife (JK1)",
  JKn = "Stratified jackknife (JKn)",
  BRR = "Balanced repeated replication",
  Fay = "Fay's balanced repeated replication",
  bootstrap = "Bootstrap",
  subbootstrap = "Rescaled bootstrap",
  mrbbootstrap = "Multistage rescaled bootstrap",
  rwyb = "Rao-Wu-Yue-Beaumont bootstrap"
)

# What exporting `s` as `type` gives: "ok" or the first error class. The
# `sized` types are called with `replicates`, and warnings of a `mute` class
# are muffled. With `lonely`, linearization estimates a total of `y` and
# survey's lonely-PSU warning is the outcome "lonely".
ve_probe <- function(
  s,
  type,
  replicates = 10,
  sized = c("bootstrap", "subbootstrap", "mrbbootstrap", "rwyb"),
  mute = character(0),
  lonely = FALSE
) {
  tryCatch(
    withCallingHandlers(
      {
        if (type == "linearization") {
          svy <- as_svydesign(s)
          if (lonely) survey::svytotal(~y, svy)
        } else if (type %in% sized) {
          as_svrepdesign(s, type = type, replicates = replicates)
        } else {
          as_svrepdesign(s, type = type)
        }
        "ok"
      },
      warning = function(w) {
        if (lonely && inherits(w, "samplyr_warning_lonely_psu")) {
          rlang::abort("lonely", class = "ve_lonely")
        }
        if (inherits(w, mute)) invokeRestart("muffleWarning")
      }
    ),
    ve_lonely = function(e) "lonely",
    error = function(e) class(e)[1]
  )
}
