#' Random-group replicate weights for a replicated execution
#'
#' Each execution of `execute(reps = R)` is an independent sample of the entire
#' design, so its estimate is unbiased and independent of the others. The
#' pooled estimate is their mean, and the variance of the R estimates divided
#' by R estimates its variance regardless of the selection method (Wolter
#' 2007, ch. 2). The full-sample weight is `.weight / R`. In replicate r, the
#' rows of execution r have their `.weight` and every other row has zero, so
#' replicate r reproduces the estimate of execution r, zero for an execution
#' with no rows.
#' @noRd
build_random_groups_svrepdesign <- function(
  x,
  mse = FALSE,
  call = caller_env()
) {
  if (!is.logical(mse) || length(mse) != 1L || is.na(mse)) {
    abort_samplyr(
      "{.arg mse} must be TRUE or FALSE.",
      class = "samplyr_error_survey_argument",
      call = call
    )
  }
  problem <- random_groups_input_problem(x)
  if (!is_null(problem)) {
    abort_samplyr(
      problem$message,
      class = problem$class,
      call = call
    )
  }
  meta <- attr(x, "metadata")
  counts <- meta$replicate_rows
  df <- as.data.frame(x)
  n_groups <- length(counts)
  group <- match(as.character(df$.replicate), names(counts))
  repweights <- matrix(0, nrow(df), n_groups)
  repweights[cbind(seq_len(nrow(df)), group)] <- df$.weight
  result <- survey::svrepdesign(
    variables = df,
    repweights = repweights,
    weights = df$.weight / n_groups,
    combined.weights = TRUE,
    type = "other",
    scale = 1 / (n_groups * (n_groups - 1)),
    rscales = rep(1, n_groups),
    mse = mse,
    degf = n_groups - 1L
  )
  result <- compress_replicate_weights(result)
  attr(result, "samplyr_replication") <- list(
    method = "random_groups",
    replicates = n_groups
  )
  result$call <- call("as_svrepdesign", x = quote(x), type = "random_groups")
  result
}

#' Whether a stage the sample executed drew on permanent random numbers
#' @noRd
sample_uses_prn <- function(x) {
  design <- get_design(x)
  any(vapply(
    get_stages_executed(x),
    function(k) !is_null(design$stages[[k]]$draw_spec$prn),
    logical(1)
  ))
}

#' What keeps a sample from random groups, in the order the export checks it
#'
#' Shared by the export and by `variance_estimators()`.
#' @return NULL, or a list with the condition `class` and its `message`.
#' @noRd
random_groups_input_problem <- function(x) {
  meta <- attr(x, "metadata")
  counts <- meta$replicate_rows
  input <- "samplyr_error_random_groups_input"
  if (!".replicate" %in% names(x) || length(counts) < 2L) {
    return(list(
      class = input,
      message = c(
        "Random groups require a sample with at least two replicates.",
        if (sample_uses_prn(x)) {
          c(
            "x" = "With permanent random numbers, the same units are selected
                   in every replicate, so {.arg reps} cannot be used with them
                   in {.fn execute}.",
            "i" = "{.fn variance_estimators} lists the other estimators."
          )
        } else {
          c("i" = "Execute the design with {.code execute(..., reps = R)}.")
        }
      )
    ))
  }
  present <- table(factor(as.character(x$.replicate), levels = names(counts)))
  if (!identical(as.integer(present), as.integer(counts))) {
    return(list(
      class = input,
      message = c(
        "Random groups require every replicate of the execution, with all its
         rows.",
        "x" = paste(
          "This sample contains",
          sum(present > 0),
          "of the",
          length(counts),
          "replicates, or not all of their rows."
        )
      )
    ))
  }
  if (!isTRUE(meta$replicates_complete)) {
    return(list(
      class = "samplyr_error_random_groups_shared",
      message = c(
        "The replicates of this sample share an earlier selection.",
        "x" = "They continue one realized stage or phase, which is the same in
               every replicate, so random groups would omit its variance.",
        "i" = "Execute the whole design with {.arg reps}, or replicate the
               earlier stage or phase too and continue each replicate."
      )
    ))
  }
  if (nrow(x) == 0L) {
    return(list(
      class = input,
      message = "Every replicate of this sample is empty."
    ))
  }
  NULL
}
