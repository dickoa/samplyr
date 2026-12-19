## Generalized replicates from the sample's structured variance form

#' The generalized replicate types
#' @noRd
genrep_types <- c("gen_boot", "fay_gen_rep")

#' Generalized bootstrap and Fay's generalized replication
#'
#' The replicate factors have the covariance of the sample's variance form,
#' stage by stage (`build_variance_input()`, `build_variance_form()`), so the
#' replicate variance of a total estimates the form's variance, exactly for
#' `"fay_gen_rep"` and for `"gen_boot"` with `exact_vcov = TRUE`.
#' @noRd
build_genrep_svrepdesign <- function(
  x,
  type,
  systematic_variance,
  stages = NULL,
  replicates = 500,
  mse = TRUE,
  compress = TRUE,
  variance_options = list()
) {
  rlang::local_error_call(caller_env())
  call <- current_env()
  if (identical(type, "gen_boot")) {
    check_genrep_replicates(replicates, call = call)
  }
  for (arg in c("mse", "compress")) {
    val <- get(arg)
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      abort_samplyr(
        "{.arg {arg}} must be TRUE or FALSE.",
        class = "samplyr_error_survey_argument"
      )
    }
  }
  options <- check_variance_options(variance_options, type)
  # Shared weights replicate their source and project the replicates
  # through the share operator, a two-phase source included.
  if (identical(sample_weight_contract(x), "shared")) {
    check_no_export_stages(stages, "a sample with shared weights")
    dots <- list(
      mse = mse,
      compress = compress,
      variance_options = variance_options
    )
    if (identical(type, "gen_boot")) {
      dots$replicates <- replicates
    }
    return(svrep_from_shared_weights(
      x,
      type = type,
      systematic_variance = systematic_variance,
      dots = dots
    ))
  }
  # A second phase drawn within phase 1's pools, or of a phase 1 fixed in one
  # primary unit, is one phase of a smaller take, as the other types read it.
  check_prev_phase_unmodified(x, "as_svrepdesign")
  # The rows in the order of the draw, so a reordering changes no column.
  x <- sample_in_draw_order(x)
  # With a seed, phase 2 continues phase 1's factors under the form's policy,
  # so the exports share columns. Without one, they keep the form's covariance.
  conditional_psd <- if (is_null(options$seed)) {
    "no_projection"
  } else if ("psd" %in% names(variance_options)) {
    options$psd
  } else {
    "projection"
  }
  composed <- composed_subsample(x)
  if (
    !is_null(composed) &&
      !(!is_null(options$seed) &&
        genrep_continues_phase1(x, options, conditional_psd))
  ) {
    x <- composed
  }
  check_genrep_structure(x, type, stages)
  twophase <- isTRUE(survey_phase_info(x)$is_twophase)
  # An occasion is a second phase of its master, the activation of panels.
  occasion <- survey_is_activation(survey_phase_info(x))
  # An exact two-phase form is often indefinite, so it is projected unless
  # the caller chose a policy.
  if (twophase && !"psd" %in% names(variance_options)) {
    options$psd <- "projection"
  }

  design <- get_design(x)
  stages_executed <- get_stages_executed(x)
  systematic <- if (!occasion) {
    # The rows of the variance input of each phase, an empty unit at every
    # level included.
    systematic_approximated_stages(
      design,
      stages_executed,
      export_rows(
        x,
        design,
        stages_executed,
        every_level = TRUE,
        notify = FALSE
      ),
      phase = if (twophase) 2L,
      sample = x
    )
  }
  if (twophase) {
    phase1 <- get_prev_phase(x)$sample
    systematic <- c(
      systematic_approximated_stages(
        get_design(phase1),
        get_stages_executed(phase1),
        export_rows(phase1, every_level = TRUE, notify = FALSE),
        phase = 1L,
        sample = phase1
      ),
      systematic
    )
  }
  approximation <- if (identical(options$systematic, "approximate")) {
    "srswor"
  } else {
    options$systematic
  }
  check_systematic_variance(
    systematic,
    systematic_variance,
    approximation = approximation,
    fn_name = "as_svrepdesign"
  )

  if (occasion || twophase) {
    check_variance_frame(
      get_prev_phase(x)$sample,
      options,
      get_design(get_prev_phase(x)$sample),
      get_stages_executed(get_prev_phase(x)$sample),
      call = call
    )
  }
  if (occasion) {
    input <- build_occasion_variance_form(
      x,
      psd = options$psd,
      systematic = options$systematic,
      max_block = options$max_block,
      balanced = options$balanced,
      neighbors = options$neighbors,
      minimum_replacement = options$minimum_replacement,
      pps_brewer = options$pps_brewer,
      frame = options$frame,
      twophase = options$twophase,
      conditional_psd = conditional_psd,
      call = call
    )
    form <- input$form
  } else if (twophase) {
    input <- build_twophase_variance_form(
      x,
      psd = options$psd,
      systematic = options$systematic,
      max_block = options$max_block,
      balanced = options$balanced,
      neighbors = options$neighbors,
      pps_brewer = options$pps_brewer,
      frame = options$frame,
      twophase = options$twophase,
      conditional_psd = conditional_psd,
      call = call
    )
    form <- input$form
  } else {
    check_variance_frame(x, options, design, stages_executed, call = call)
    input <- build_variance_input(
      x,
      minimum_replacement = options$minimum_replacement,
      pps_brewer = options$pps_brewer,
      frame = options$frame,
      landing = if (identical(options$balanced, "landing")) {
        list(draws = options$landing_draws, seed = options$seed %||% 1L)
      }
    )
    form <- build_variance_form(
      input,
      psd = options$psd,
      systematic = options$systematic,
      balanced = options$balanced,
      neighbors = options$neighbors,
      minimum_replacement = options$minimum_replacement
    )
  }
  rank <- sum(variance_form_ranks(form))
  rows <- input$rows
  pmr <- variance_pmr_record(input$stages, options$minimum_replacement)
  if (rank == 0L) {
    result <- zero_variance_svrep(
      rows,
      input$weight,
      type,
      mse,
      replicates = if (identical(type, "gen_boot")) replicates
    )
    result$type <- "other"
    return(genrep_finish(
      result,
      x,
      type,
      rank,
      tau = NA_real_,
      exact = TRUE,
      systematic,
      systematic_variance,
      replicates = replicates,
      mse = mse,
      approximation = approximation,
      pmr = pmr,
      target = variance_form_target(input$stages)
    ))
  }
  method <- if (identical(type, "fay_gen_rep")) {
    "fay"
  } else if (isTRUE(options$exact_vcov)) {
    "exact"
  } else {
    "bootstrap"
  }
  if (method %in% c("exact", "fay") && rank > options$max_rank) {
    abort_samplyr(
      c(
        "The variance form of this sample has rank {rank}, above the
         {.field max_rank} of {options$max_rank} that exact replicates
         accept.",
        "i" = "Exact replicates require more replicates than the rank. A form
               with stages below the first has a rank close to its number of
               final units.",
        "i" = "Use {.code type = \"gen_boot\"} without {.field exact_vcov}, or
               raise {.field max_rank} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_rank_limit"
    )
  }
  draw_factors <- function() {
    variance_replicate_factors(
      form,
      replicates = replicates,
      method = method,
      mse = mse,
      weights = input$weight,
      tau = options$tau,
      call = call
    )
  }
  # A seed reproduces the columns and does not change the session's stream.
  rep <- if (is_null(options$seed)) {
    draw_factors()
  } else {
    withr::with_seed(options$seed, draw_factors())
  }
  degrees <- replicate_degrees(rep$factors, input$weight)
  result <- survey::svrepdesign(
    variables = rows,
    weights = input$weight,
    repweights = rep$factors,
    combined.weights = FALSE,
    type = "other",
    mse = mse,
    degf = if (degrees > 1L) as.integer(degrees) else NULL,
    scale = rep$scale,
    rscales = rep(1, ncol(rep$factors))
  )
  # Type "other" stays for svrep and survey, and the record names the method.
  # survey 4.5's compressor drops the matrix dimension for one distinct row.
  if (compress && attr(degrees, "distinct_rows") > 1L) {
    result <- survey::compressWeights(result)
  }
  genrep_finish(
    result,
    x,
    type,
    rank,
    rep$tau,
    exact = method %in% c("exact", "fay"),
    systematic,
    systematic_variance,
    replicates = replicates,
    mse = mse,
    approximation = approximation,
    aligned = if (twophase) rep$aligned,
    projected = if (twophase && isTRUE(rep$aligned)) rep$projected,
    twophase = if (twophase) variance_twophase_label(form),
    pmr = pmr,
    target = variance_form_target(input$stages)
  )
}

#' Variance form of the minimum-replacement stages of a sample
#'
#' The requested form, and the number of strata where a single unit has an
#' extra hit, whose hits are all read as draws with replacement. NULL
#' for a sample without such a stage.
#' @noRd
variance_pmr_record <- function(stages, minimum_replacement) {
  held <- Filter(function(s) !is_null(s$pmr), stages)
  if (length(held) == 0L) {
    return(NULL)
  }
  list(
    # The option is read by the minimum-replacement stages only.
    form = if (
      !all(vapply(held, function(s) isTRUE(s$balanced_wr), logical(1)))
    ) {
      minimum_replacement
    },
    single_extra_hit_strata = sum(vapply(
      held,
      function(s) {
        as.integer(s$single_extra_pools)
      },
      integer(1)
    ))
  )
}

#' Which diagonal is used in the phase-1 terms of a two-phase form
#'
#' "syg" when every term has the pair form, "ht" when none has, "mixed"
#' otherwise, and NULL for a form that records none, as a Poisson phase 2.
#' @noRd
variance_twophase_label <- function(form) {
  counted <- attr(form, "twophase_terms")
  if (is_null(counted) || sum(counted) == 0L) {
    return(NULL)
  }
  if (counted[["ht"]] == 0L) {
    "syg"
  } else if (counted[["syg"]] == 0L) {
    "ht"
  } else {
    "mixed"
  }
}

#' The variance form a stage set gives: the design's, or one that reads
#' some units in collapsed variance strata
#' @noRd
variance_form_target <- function(stages) {
  collapsed <- vapply(
    stages,
    function(s) any(s$collapsed[s$active] %in% TRUE),
    logical(1)
  )
  if (any(collapsed)) "collapsed" else "design"
}

#' @noRd
genrep_finish <- function(
  result,
  x,
  type,
  rank,
  tau,
  exact,
  systematic,
  systematic_variance,
  replicates = NULL,
  mse = TRUE,
  approximation = "srswor",
  aligned = NULL,
  twophase = NULL,
  pmr = NULL,
  projected = NULL,
  target = "design"
) {
  attr(result, "samplyr_replication") <- list(
    method = type,
    backend = "samplyr",
    rank = rank,
    tau = tau,
    exact = exact,
    target = target
  )
  # Whether a two-phase sample's factors continue those of its first phase
  # exported with the same seed.
  attr(result, "samplyr_replication")$phase1_aligned <- aligned
  # Whether the part added to the first phase's factors was projected, so
  # that the columns match and the variance is at or above the form's.
  attr(result, "samplyr_replication")$phase1_projected <- projected
  # The diagonal used in the phase-1 terms of a two-phase form.
  attr(result, "samplyr_replication")$twophase <- twophase
  # The form of the minimum-replacement stages, and their strata read with
  # replacement for want of a second extra hit.
  attr(result, "samplyr_replication")$minimum_replacement <- pmr$form
  attr(result, "samplyr_replication")$single_extra_hit_strata <-
    pmr$single_extra_hit_strata
  args <- list(x = quote(x), type = type)
  if (identical(type, "gen_boot") && !is_null(replicates)) {
    args$replicates <- replicates
  }
  args$mse <- mse
  result$call <- as.call(c(list(as.name("as_svrepdesign")), args))
  record_systematic_variance(
    result,
    systematic,
    systematic_variance,
    approximation
  )
}

#' @noRd
check_genrep_replicates <- function(replicates, call = caller_env()) {
  if (
    !is.numeric(replicates) ||
      length(replicates) != 1L ||
      !is.finite(replicates) ||
      replicates < 2 ||
      replicates != floor(replicates)
  ) {
    abort_samplyr(
      "{.arg replicates} must be an integer of at least 2.",
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
}

#' Whether a two-phase sample's form has factors that continue phase 1's
#' @noRd
genrep_continues_phase1 <- function(
  x,
  options,
  conditional_psd = "no_projection"
) {
  form <- tryCatch(
    suppressWarnings(
      build_twophase_variance_form(
        x,
        psd = "projection",
        systematic = options$systematic,
        max_block = options$max_block,
        balanced = options$balanced,
        neighbors = options$neighbors,
        pps_brewer = options$pps_brewer,
        twophase = options$twophase,
        conditional_psd = conditional_psd
      )$form
    ),
    samplyr_error = null_unless_internal
  )
  !is_null(form) &&
    (!is_null(attr(form, "nested")) || isTRUE(attr(form, "phase1_aligned")))
}

#' The entries of `variance_options` and their defaults
#' @noRd
check_variance_options <- function(options, type, call = caller_env()) {
  defaults <- list(
    psd = "no_projection",
    exact_vcov = FALSE,
    tau = "auto",
    max_rank = 2000,
    systematic = "approximate",
    max_block = 2000,
    balanced = "approximate",
    neighbors = 3,
    minimum_replacement = "approximate",
    pps_brewer = "auto",
    twophase = "syg",
    landing_draws = 500
  )
  allowed <- if (identical(type, "gen_boot")) {
    c(names(defaults), "frame", "seed")
  } else {
    c(setdiff(names(defaults), "exact_vcov"), "frame")
  }
  refuse <- function(message) {
    abort_samplyr(
      c(message, "i" = "{.val {type}} accepts {.field {allowed}}."),
      class = "samplyr_error_variance_options",
      call = call
    )
  }
  if (
    !is.list(options) ||
      (length(options) > 0L &&
        (is_null(names(options)) || any(!nzchar(names(options)))))
  ) {
    refuse("{.arg variance_options} must be a named list.")
  }
  unknown <- setdiff(names(options), allowed)
  if (length(unknown) > 0L) {
    refuse(
      "{.arg variance_options} has entries that {.val {type}} does not accept:
       {.field {unknown}}."
    )
  }
  if (anyDuplicated(names(options))) {
    refuse("{.arg variance_options} names an entry twice.")
  }
  # The frame is a data frame, which modifyList() would merge by column.
  frame <- options$frame
  options$frame <- NULL
  out <- utils::modifyList(defaults, options)
  if (!is_null(frame) && !is.data.frame(frame)) {
    refuse("{.field frame} must be a data frame.")
  }
  out["frame"] <- list(frame)
  if (
    !is.character(out$psd) ||
      length(out$psd) != 1L ||
      !out$psd %in% c("no_projection", "projection")
  ) {
    refuse("{.field psd} must be {.val no_projection} or {.val projection}.")
  }
  if (
    !is.logical(out$exact_vcov) ||
      length(out$exact_vcov) != 1L ||
      is.na(out$exact_vcov)
  ) {
    refuse("{.field exact_vcov} must be TRUE or FALSE.")
  }
  if (
    !identical(out$tau, "auto") &&
      (!is.numeric(out$tau) ||
        length(out$tau) != 1L ||
        !is.finite(out$tau) ||
        out$tau <= 0)
  ) {
    refuse("{.field tau} must be {.val auto} or one positive number.")
  }
  if (
    !is.numeric(out$max_rank) ||
      length(out$max_rank) != 1L ||
      !is.finite(out$max_rank) ||
      out$max_rank < 1
  ) {
    refuse("{.field max_rank} must be one positive number.")
  }
  if (
    !is.numeric(out$max_block) ||
      length(out$max_block) != 1L ||
      !is.finite(out$max_block) ||
      out$max_block < 1
  ) {
    refuse("{.field max_block} must be one positive number.")
  }
  if (
    !is.character(out$systematic) ||
      length(out$systematic) != 1L ||
      !out$systematic %in% c("approximate", "sd1", "sd2")
  ) {
    refuse(
      "{.field systematic} must be {.val approximate}, {.val sd1} or
            {.val sd2}."
    )
  }
  if (
    !is.character(out$balanced) ||
      length(out$balanced) != 1L ||
      !out$balanced %in% c("approximate", "deville_tille", "landing")
  ) {
    refuse(
      "{.field balanced} must be {.val approximate},
            {.val deville_tille} or {.val landing}."
    )
  }
  if (identical(out$balanced, "landing") && is_null(frame)) {
    refuse(
      "{.code balanced = \"landing\"} requires the {.field frame} the sample
       was drawn from."
    )
  }
  if (
    !is.numeric(out$landing_draws) ||
      length(out$landing_draws) != 1L ||
      !is.finite(out$landing_draws) ||
      out$landing_draws < 2 ||
      out$landing_draws != round(out$landing_draws)
  ) {
    refuse("{.field landing_draws} must be one whole number of at least 2.")
  }
  out$landing_draws <- as.integer(out$landing_draws)
  if (
    !is.character(out$minimum_replacement) ||
      length(out$minimum_replacement) != 1L ||
      !out$minimum_replacement %in% c("approximate", "brewer", "syg")
  ) {
    refuse(
      "{.field minimum_replacement} must be {.val approximate},
            {.val brewer} or {.val syg}."
    )
  }
  if (
    !is.character(out$pps_brewer) ||
      length(out$pps_brewer) != 1L ||
      !out$pps_brewer %in% c("auto", "approximate", "syg")
  ) {
    refuse(
      "{.field pps_brewer} must be {.val auto}, {.val approximate} or
            {.val syg}."
    )
  }
  if (
    !is.character(out$twophase) ||
      length(out$twophase) != 1L ||
      !out$twophase %in% c("syg", "ht")
  ) {
    refuse("{.field twophase} must be {.val syg} or {.val ht}.")
  }
  if (
    !is.numeric(out$neighbors) ||
      length(out$neighbors) != 1L ||
      !is.finite(out$neighbors) ||
      out$neighbors < 1 ||
      out$neighbors != round(out$neighbors)
  ) {
    refuse("{.field neighbors} must be one whole number of at least 1.")
  }
  out$neighbors <- as.integer(out$neighbors)
  if (
    !is_null(out$seed) &&
      (!is.numeric(out$seed) ||
        length(out$seed) != 1L ||
        !is.finite(out$seed) ||
        out$seed != round(out$seed))
  ) {
    refuse("{.field seed} must be one whole number.")
  }
  out
}

#' Stop with an error for a sample the variance form does not describe yet
#' @noRd
check_genrep_structure <- function(x, type, stages, call = caller_env()) {
  refuse <- function(what, why, class = "samplyr_error_genrep_unsupported") {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build {.val {type}} replicates for
         {what}.",
        "x" = why,
        "i" = "See {.topic variance_estimation} for the other replicate types."
      ),
      class = class,
      call = call
    )
  }
  if (!is_null(stages)) {
    refuse(
      "a subset of stages",
      "{.arg stages} restricts the export to the first stages, and these
       replicates require every stage."
    )
  }
  if (holds_settled_reserve(x)) {
    refuse(
      "a finalized reserve",
      "The probabilities of the finalized stage are unknown."
    )
  }
  if (holds_unfielded_units(x)) {
    refuse(
      "a sample with units recorded as not fielded",
      "Those units have no rows at the stages
      below them.",
      class = "samplyr_error_disposition_export"
    )
  }
  phase_info <- survey_phase_info(x)
  if (is_occasion_window(x)) {
    refuse(
      "a window of occasions",
      "These replicates have no variance form for several occasions together."
    )
  }
  if (isTRUE(phase_info$has_three_phase)) {
    abort_samplyr(
      c(
        "{.fn as_svrepdesign} cannot build {.val {type}} replicates for a
         sample of three or more phases.",
        "x" = "A variance form is available for at most two phases."
      ),
      class = "samplyr_error_survey_multiphase_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' Stop with an error for a `frame` option that is not the frame the sample
#' was drawn from
#'
#' For the landing form the design is drawn again on the frame, and for a
#' balanced stage of clusters each cluster's sum is read on it, so with another
#' frame the variance is that of a selection that did not happen. The digest
#' recorded at execution is the reference, and any difference stops with an
#' error, because the redraws depend on the row order and on every design
#' column. A frame not read at any stage is not checked. Without a digest, no
#' comparison is possible, which is reported without an error.
#' @noRd
check_variance_frame <- function(
  x,
  options,
  design,
  stages_executed,
  call = caller_env()
) {
  frame <- options$frame
  if (is_null(frame)) {
    return(invisible(NULL))
  }
  reads <- vapply(
    stages_executed,
    function(i) {
      stage <- design$stages[[i]]
      balanced <- identical(stage$draw_spec$method, "cube") ||
        is_balanced_wr_draw(stage$draw_spec) ||
        identical(stage$draw_spec$method_variance, "balanced")
      balanced &&
        ((identical(options$balanced, "landing") && i == 1L) ||
          (!is_null(stage$draw_spec$aux) && !is_null(stage$clusters)))
    },
    logical(1)
  )
  if (!any(reads)) {
    return(invisible(NULL))
  }
  digest <- read_frame_digest(x)
  refs <- if (
    !is_null(digest) &&
      !identical(digest$status, "invalidated")
  ) {
    ids <- vapply(digest$stages, function(st) st$stage_id, integer(1))
    unique(vapply(
      digest$stages[ids %in% stages_executed[reads]],
      function(st) st$frame_ref,
      integer(1)
    ))
  }
  records <- lapply(refs, function(ref) digest$frames[[ref]])
  if (
    length(records) == 0L ||
      any(vapply(
        records,
        function(rec) is_null(rec$fingerprint_roles),
        logical(1)
      ))
  ) {
    warn_samplyr(
      c(
        "The {.field frame} of {.arg variance_options} could not be checked
         against the one the sample was drawn from.",
        "i" = "The sample has no usable frame digest. The variance is computed
               on the frame as supplied."
      ),
      class = "samplyr_warning_variance_frame_unverified",
      call = call
    )
    return(invisible(NULL))
  }
  for (rec in records) {
    problem <- frame_record_problem(rec, frame, differs = function() {
      "Its design columns differ in their values, their types or the order
       of the rows."
    })
    if (!is_null(problem)) {
      abort_samplyr(
        c(
          "The {.field frame} of {.arg variance_options} is not the one the
           sample was drawn from.",
          "x" = problem,
          "i" = "Pass the frame {.fn execute} used, unchanged and in its
                 original row order."
        ),
        class = "samplyr_error_variance_frame_mismatch",
        call = call
      )
    }
  }
  invisible(NULL)
}
