#' Rao-Wu-Yue-Beaumont replicates from the recorded selection mechanisms
#'
#' Work with adjustment factors, keeping samplyr's original weights. WR
#' stages resample distinct draw occurrences, with zero variance FPC. Their
#' expected hit counts are not inclusion probabilities and must not be passed
#' to svrep as such. Units selected once by a certainty rule have factor one,
#' and their lower stages are resampled.
#'
#' Generate independent conditional stage factors with svrep, then combine
#' them using Beaumont and Emond (2022), section 7, as in svrep's multi-stage
#' implementation. Generating stages separately lets certainty units have
#' exactly factor one: svrep 0.9.1 evaluates Gamma(Inf, 0) as zero for Poisson
#' certainties. Noncertainty singletons then stop with an error instead of
#' being treated as certainties without a warning.
#' @noRd
build_rwyb_svrepdesign <- function(
  x,
  systematic_variance,
  replicates = 500,
  mse = TRUE,
  compress = TRUE,
  lonely.psu = "fail"
) {
  rlang::local_error_call(caller_env())
  rlang::check_installed(
    "svrep",
    version = "0.9.1",
    reason = "to generate Rao-Wu-Yue-Beaumont replicate weights."
  )
  if (
    !is.numeric(replicates) ||
      length(replicates) != 1L ||
      !is.finite(replicates) ||
      replicates < 2 ||
      replicates != floor(replicates)
  ) {
    abort_samplyr(
      "{.arg replicates} must be an integer of at least 2.",
      class = "samplyr_error_rwyb_input"
    )
  }
  for (arg in c("mse", "compress")) {
    val <- get(arg)
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      abort_samplyr(
        "{.arg {arg}} must be TRUE or FALSE.",
        class = "samplyr_error_rwyb_input"
      )
    }
  }
  # Only at the final stage, where no lower stage adds variance.
  if (
    !is.character(lonely.psu) ||
      length(lonely.psu) != 1L ||
      !lonely.psu %in% c("fail", "certainty")
  ) {
    abort_samplyr(
      c(
        "{.arg lonely.psu} must be {.val fail} or {.val certainty} for RWYB.",
        "i" = "With {.val certainty}, a final-stage stratum with one unit
               outside certainty is treated as selected with certainty."
      ),
      class = "samplyr_error_rwyb_input"
    )
  }
  df <- as.data.frame(x)
  if (nrow(df) == 0L) {
    abort_samplyr(
      "An empty sample cannot be exported as a replicate design.",
      class = "samplyr_error_rwyb_input"
    )
  }
  design <- get_design(x)
  stages <- get_stages_executed(x)
  call <- current_env()
  methods <- vapply(
    stages,
    function(i) {
      rwyb_stage_method(design$stages[[i]]$draw_spec, call = call)
    },
    character(1)
  )
  systematic <- systematic_approximated_stages(
    design,
    stages,
    export_rows(x, design, stages, every_level = TRUE, notify = FALSE)
  )
  check_systematic_variance(
    systematic,
    systematic_variance,
    approximation = "generic_replicates",
    fn_name = "as_svrepdesign"
  )

  # RWYB resamples every stage, so every unit with no rows below it is a
  # zero row.
  df <- export_rows(x, design, stages, every_level = TRUE, call = call)
  # From its record's stage on, a zero row is a placeholder, no selection.
  zero_from <- attr(df, "zero_from")
  spec <- export_stage_spec(df, design, stages)
  # Reject a stage the nested grammar cannot represent before creating factors.
  midstage <- Filter(function(e) e$midstage_element, spec$stage)
  if (length(midstage) > 0L) {
    abort_survey_midstage_element(midstage[[1]]$stage)
  }
  methods <- rwyb_collapsed_methods(methods, spec, design, call = call)
  factors <- matrix(1, nrow(df), replicates)
  prior_prob <- rep(1, nrow(df))
  parent <- rep(1L, nrow(df))
  digest <- read_frame_digest(x)
  # A unit a later Poisson stage emptied is a zero row only if execution
  # recorded the empty pools.
  if (empty_pools_unrecorded(x, any(methods[-1L] == "Poisson"))) {
    abort_samplyr(
      c(
        "This sample does not record the pools left empty at its later Poisson
         stages.",
        "i" = "A selected unit whose pools are all empty has no row, and
               without that record it cannot be distinguished from a unit not
               selected. Export the sample returned by {.fn execute}."
      ),
      class = "samplyr_error_rwyb_missing_parents"
    )
  }
  for (pos in seq_along(stages)) {
    i <- stages[pos]
    entry <- spec$stage[[pos]]
    # User strata only: certainty units are left out through `active`.
    strata <- if (length(entry$strata$user)) {
      group_ids(df, entry$strata$user)
    } else {
      rep(1L, nrow(df))
    }
    pool <- group_ids(
      data.frame(parent = parent, stratum = strata),
      c("parent", "stratum")
    )
    unit <- group_ids(
      data.frame(pool = pool, unit = entry$unit$id),
      c("pool", "unit")
    )

    if (
      pos < length(stages) &&
        selected_units_missing(digest, i, unit, zero_from)
    ) {
      abort_samplyr(
        c(
          "Some selected stage-{i} units have no rows in the final sample.",
          "i" = "The RWYB export requires a row for every selected unit, because
                 a selected unit counts in the variance between units. Keep
                 rows for selected units with no lower-stage units."
        ),
        class = "samplyr_error_rwyb_missing_parents"
      )
    }
    prob <- entry$prob
    method <- methods[pos]
    wr <- method %in% c("SRSWR", "PPSWR")
    # Declared certainties keep probability one, and an expected hit count of
    # one is an ordinary draw. One draw per zone is read as PPSWR too.
    if (wr) {
      # A unit of probability one read in declared variance strata, as in a
      # take-all stratum, is certain too.
      flagged <- df[[stage_column("certainty", i)]] %||% FALSE
      declared <- entry$strata$certainty %||% FALSE
      prob[] <- as.numeric(rep_len(
        flagged %in% TRUE | declared %in% TRUE,
        nrow(df)
      ))
    }
    if (
      length(prob) != nrow(df) ||
        any(!is.finite(prob)) ||
        any(prob < 0 | prob > 1) ||
        (!wr && any(prob == 0))
    ) {
      abort_samplyr(
        "The recorded probabilities of stage {i} are not valid for the RWYB
         export.",
        class = "samplyr_error_rwyb_input"
      )
    }
    first <- !duplicated(unit)
    unit_prob <- prob[first][match(unit, unit[first])]
    if (any(prob != unit_prob)) {
      abort_samplyr(
        "The probabilities of stage {i} vary within a sampling unit.",
        class = "samplyr_error_rwyb_input"
      )
    }
    active <- !is_certainty_probability(prob) & prior_prob > 0
    conditional <- matrix(1, nrow(df), replicates)
    if (any(active)) {
      # Count sampling units, not their rows of surviving descendants.
      final <- pos == length(stages)
      allow_singletons <- final && identical(lonely.psu, "certainty")
      if (
        method != "Poisson" &&
          !allow_singletons &&
          any(tabulate(pool[active & !duplicated(unit)]) == 1L)
      ) {
        abort_samplyr(
          c(
            "At stage {i}, a stratum has one sampled unit outside certainty,
             and RWYB cannot estimate its variance.",
            "i" = "This selection method requires at least two sampled units
                   outside certainty in each stratum.",
            "i" = if (final) {
              "Pass {.code lonely.psu = \"certainty\"} to treat each such unit
               as selected with certainty at this final stage, which gives it a
               variance of zero."
            } else {
              "{.code stratify_by(variance_strata = )} collapses such strata.
               Only a singleton stratum at the final stage can be treated as
               selected with certainty."
            }
          ),
          class = "samplyr_error_rwyb_singleton"
        )
      }
      conditional[active, ] <- svrep::make_rwyb_bootstrap_weights(
        num_replicates = replicates,
        samp_unit_ids = matrix(unit[active], ncol = 1L),
        strata_ids = matrix(pool[active], ncol = 1L),
        samp_unit_sel_probs = matrix(prob[active], ncol = 1L),
        samp_method_by_stage = method,
        allow_final_stage_singletons = allow_singletons,
        output = "factors"
      )
    }
    # Damp so lower-stage variability is not counted twice.
    attenuation <- sqrt(prior_prob / (2 - prior_prob))
    factors <- factors * (1 + attenuation * (conditional - 1))
    prior_prob <- prior_prob * prob
    parent <- unit
  }
  # Warn once every stage is known to export.
  if (any(methods == "PPSWOR")) {
    warn_samplyr(
      c(
        "RWYB uses an approximation for unequal-probability sampling without replacement.",
        "i" = "The exact joint inclusion probabilities of the selection are not
               reproduced."
      ),
      class = "samplyr_warning_rwyb_pps_approximation"
    )
  }
  degrees <- replicate_degrees(factors, df$.weight)
  distinct <- attr(degrees, "distinct_rows")
  result <- survey::svrepdesign(
    variables = df,
    weights = df$.weight,
    repweights = factors,
    combined.weights = FALSE,
    type = "bootstrap",
    mse = mse,
    degf = if (degrees > 1L) as.integer(degrees) else NULL,
    scale = if (mse) 1 / replicates else 1 / (replicates - 1),
    rscales = rep(1, replicates)
  )
  # survey 4.5's compressor drops the matrix dimension for one distinct row.
  if (compress && distinct > 1L) {
    result <- survey::compressWeights(result)
  }
  attr(result, "samplyr_replication") <- list(
    method = "rwyb",
    backend = "svrep",
    stages = stages,
    methods = methods,
    pps_approximation = any(methods == "PPSWOR")
  )
  result$call <- call(
    "as_svrepdesign",
    x = quote(x),
    type = "rwyb",
    replicates = replicates,
    mse = mse
  )
  record_systematic_variance(
    result,
    systematic,
    systematic_variance,
    "generic_replicates"
  )
}

#' Degrees of freedom of replicate factors, from their distinct rows
#'
#' Rank on distinct rows, since QR on the wide matrix is expensive. A zero
#' row has weight 0 and contributes nothing to an estimate, so it adds no
#' degree of freedom.
#' @return The rank minus one, with the count of distinct informative rows
#'   as attribute `distinct_rows`.
#' @noRd
replicate_degrees <- function(factors, weights) {
  informative <- factors[weights > 0, , drop = FALSE]
  distinct <- informative[!duplicated(informative), , drop = FALSE]
  rank_matrix <- if (nrow(distinct) < ncol(distinct)) t(distinct) else distinct
  structure(
    qr(rank_matrix, tol = 1e-5)$rank - 1L,
    distinct_rows = nrow(distinct)
  )
}

#' Only mechanisms whose variance interpretation is known may use RWYB
#' @noRd
rwyb_stage_method <- function(draw, call = caller_env()) {
  rlang::local_error_call(call)
  kind <- survey_stage_kind(draw)
  declared <- draw$method_variance
  supported <- is_null(draw$bounds) &&
    (draw$method %in%
      c(
        "srswor",
        "srswr",
        "systematic",
        "bernoulli",
        "pps_poisson",
        "pps_brewer",
        "pps_cps",
        "pps_sampford",
        "pps_systematic",
        "pps_multinomial"
      ) ||
      # As for the built-ins: no balanced, spatial or minimum-replacement class.
      (!is_null(declared) &&
        declared %in% c("srs", "pps_brewer", "poisson", "wr", "systematic")))
  if (!supported) {
    custom <- !is_null(draw$method_type)
    abort_samplyr(
      c(
        if (is_null(draw$bounds)) {
          "The RWYB export does not support the selection method {.val
           {draw$method}}."
        } else {
          "The RWYB export does not support the selection method {.val
           {draw$method}} with bounds."
        },
        "i" = if (custom) {
          "A random sample size alone does not establish independent Poisson
         sampling. Custom methods must declare a supported variance family."
        } else {
          "The RWYB export supports srswor, srswr, systematic, bernoulli,
           pps_poisson, pps_brewer, pps_cps, pps_sampford, pps_systematic and
           pps_multinomial stages, without bounds."
        }
      ),
      class = "samplyr_error_rwyb_method"
    )
  }
  switch(
    kind,
    equal_wor = "SRSWOR",
    pps_wor = "PPSWOR",
    rs_poisson = "Poisson",
    wr = if (is_null(draw$mos)) "SRSWR" else "PPSWR",
    abort_samplyr(
      "RWYB does not support this variance family.",
      class = "samplyr_error_rwyb_method"
    )
  )
}

#' The RWYB method of a stage read in collapsed variance strata
#'
#' svrep accepts one method per stage. A stage whose noncertainty units are
#' all read in collapsed variance strata is read as drawn with replacement.
#' A stage with some strata collapsed and others not has two forms, which one
#' method cannot represent.
#' @noRd
rwyb_collapsed_methods <- function(methods, spec, design, call = caller_env()) {
  for (pos in seq_along(spec$stage)) {
    strata <- spec$stage[[pos]]$strata
    collapsed <- strata$collapsed %||% FALSE
    if (!any(collapsed)) {
      next
    }
    certain <- strata$certainty %||% rep(FALSE, length(collapsed))
    if (any(!collapsed & !certain)) {
      abort_samplyr(
        c(
          "{.code type = \"rwyb\"} cannot replicate {stage_token(design,
           spec$stage[[pos]]$stage)}, where some strata are collapsed into
           variance strata and others are not.",
          "x" = "RWYB requires one selection method per stage, and the
                 collapsed strata are treated as drawn with replacement.",
          "i" = "{.val fay_gen_rep} and {.fn as_svydesign} give each variance
                 stratum its own form."
        ),
        class = "samplyr_error_variance_strata_unsupported",
        call = call
      )
    }
    methods[[pos]] <- if (grepl("^PPS", methods[[pos]])) "PPSWR" else "SRSWR"
  }
  methods
}

#' RWYB replicate weights for a two-phase sample
#'
#' Phase 1 is replicated by RWYB, whose factors reproduce the phase-1 form,
#' and phase 2 adds a generalized draw of the remaining covariance of the
#' two-phase form: diag((1 - q)(1 - d1)) for a Bernoulli or Poisson phase 2,
#' and the form less the phase-1 factors' share, centered within each
#' phase-2 stratum, for SRSWOR. The phase-1 deviations restricted to phase
#' 2's rows plus that draw have the two-phase form as covariance. Factors
#' are scaled by tau when a draw would make one negative.
#' @noRd
build_rwyb_twophase_svrepdesign <- function(
  x,
  systematic_variance,
  replicates = 500,
  mse = TRUE,
  compress = TRUE,
  lonely.psu = "fail"
) {
  call <- caller_env()
  refuse <- function(why) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build RWYB replicates for this
         two-phase sample.",
        "x" = why,
        "i" = "{.code type = \"gen_boot\"} and {.code \"fay_gen_rep\"} support
               the two-phase form of more designs."
      ),
      class = "samplyr_error_svrep_twophase_unsupported",
      call = call
    )
  }
  x <- sample_in_draw_order(x)
  phase1 <- sample_in_draw_order(get_prev_phase(x)$sample)
  # Phase 1 first, as in the report: its own RWYB, on its rows in the
  # order of its draw, then the phase-1 form the second phase's part reads.
  rep1 <- build_rwyb_svrepdesign(
    phase1,
    systematic_variance,
    replicates = replicates,
    mse = mse,
    compress = FALSE,
    lonely.psu = lonely.psu
  )
  rows1 <- build_variance_input(phase1, pps_joint = FALSE, notify = FALSE)$rows
  design2 <- get_design(x)
  stages2 <- get_stages_executed(x)
  if (length(stages2) != 1L) {
    refuse("Its second phase has several stages.")
  }
  draw2 <- design2$stages[[stages2]]$draw_spec
  kind2 <- variance_twophase_kind(draw2, survey_stage_kind(draw2)) %||% ""
  if (!kind2 %in% c("poisson", "srswor")) {
    refuse(paste0(
      "Its second phase is drawn with ",
      draw2$method,
      ". RWYB requires a Bernoulli, Poisson or SRSWOR second phase."
    ))
  }
  clusters2 <- design2$stages[[stages2]]$clusters$vars
  units2 <- if (!is_null(clusters2)) {
    c(design2$stages[[stages2]]$strata$vars, clusters2)
  }
  if (
    !is_null(twophase_unpaired_stage(
      get_design(phase1),
      get_stages_executed(phase1),
      as.data.frame(phase1),
      units2
    ))
  ) {
    refuse(
      "Each unit of a first-phase stage contains several second-phase units, so
       the part of the variance left to the second phase is not positive
       semidefinite."
    )
  }
  check_systematic_variance(
    systematic_approximated_stages(
      design2,
      stages2,
      as.data.frame(x),
      phase = 2L,
      sample = x
    ),
    systematic_variance,
    approximation = "srswor",
    fn_name = "as_svrepdesign"
  )
  # Phase 1 has the form of its RWYB factors, Brewer's approximation.
  input <- build_twophase_variance_form(
    x,
    psd = "projection",
    pps_joint = FALSE,
    twophase = "syg",
    conditional_psd = "no_projection",
    call = call
  )
  form <- input$form
  nested <- attr(form, "nested") %||% attr(form, "poisson_nested")
  if (is_null(nested)) {
    refuse(
      "The part of its variance left to the second phase is not positive
       semidefinite on this sample, or a second-phase unit contains whole
       first-phase units."
    )
  }
  factors1 <- as.matrix(rep1$repweights)
  ids1 <- rep1$variables$.sample_id
  if (
    nrow(factors1) != nrow(rows1) ||
      !identical(ids1, rows1$.sample_id)
  ) {
    abort_internal(
      "The RWYB rows of phase 1 do not match its variance form's rows.",
      call = call
    )
  }
  scale <- if (mse) 1 / replicates else 1 / (replicates - 1)
  # Unit-variance draws, like each phase-1 deviation under either `mse`.
  d <- variance_nested_perturb(
    nested,
    function(rank) {
      matrix(stats::rnorm(rank * replicates), rank, replicates)
    },
    replicates,
    phase1 = factors1 - 1
  )
  weights <- input$weight
  tau <- variance_replicate_tau(d[weights > 0, , drop = FALSE], "auto", 0)
  factors <- 1 + d / tau
  degrees <- replicate_degrees(factors, weights)
  result <- survey::svrepdesign(
    variables = input$rows,
    weights = weights,
    repweights = factors,
    combined.weights = FALSE,
    type = "bootstrap",
    mse = mse,
    degf = if (degrees > 1L) as.integer(degrees) else NULL,
    scale = scale * tau^2,
    rscales = rep(1, replicates)
  )
  if (compress && attr(degrees, "distinct_rows") > 1L) {
    result <- survey::compressWeights(result)
  }
  attr(result, "samplyr_replication") <- c(
    attr(rep1, "samplyr_replication"),
    list(twophase = "rwyb_generalized", tau = tau)
  )
  result$call <- call(
    "as_svrepdesign",
    x = quote(x),
    type = "rwyb",
    replicates = replicates,
    mse = mse
  )
  result
}
