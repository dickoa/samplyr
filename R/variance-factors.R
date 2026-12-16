## Replicate factors drawn from a structured variance form

#' Replicate factors with covariance Sigma
#'
#' The row perturbations are `D = sum_t G_t B_t E_t` (see
#' `variance_form_perturb()`), and the factors are `1 + D / tau`.
#'
#' - `"bootstrap"`: independent standard normal draws, so the replicate
#'   variance of a total estimates `u' Sigma u`.
#' - `"exact"`: one matrix of r rows and R columns with centered rows and
#'   `Q Q' = m I`, where m is R with `mse` and R - 1 without, sliced to the
#'   blocks, so the replicate variance of every total equals `u' Sigma u`.
#'   Requires more replicates than the rank r.
#' - `"fay"`: rows 2 to r + 1 of a Hadamard matrix of order K above r,
#'   divided by `sqrt(K)`, with K replicates (Fay's generalized
#'   replication). Exact for totals, without simulation.
#'
#' With `tau = "auto"`, `tau` is the smallest value of at least 1 that keeps
#' every factor of a row of positive weight at or above `min_factor`.
#' @param form A `samplyr_variance_form`.
#' @param replicates Number of replicates, ignored by `"fay"`.
#' @param weights Base weights of the rows, used only to exclude rows of
#'   weight zero from the choice of `tau`.
#'
#' A two-phase form can have a nested construction (`attr(form, "nested")`),
#' the phase-1 factors with their mean within each phase-2 stratum replaced
#' by the mean over the phase-1 units of the stratum, plus an independent
#' conditional part, with the same covariance. It uses the draws of the
#' phase-1 form first, as an export of the phase-1 sample does, so the two
#' exports share them. Its rank is that of the phase-1 form plus that of the
#' conditional part, so exact draws use it only with more replicates than
#' that, and Fay's replication never does.
#' @return A list with `factors` (rows by replicates), `scale`, `tau`,
#'   `rank`, `method`, `mse`, `aligned`, whether the factors continue
#'   those of the phase-1 form, and `projected`, whether the part added to
#'   them was projected.
#' @noRd
variance_replicate_factors <- function(
  form,
  replicates = 500L,
  method = c("bootstrap", "exact", "fay"),
  mse = TRUE,
  weights = NULL,
  tau = "auto",
  min_factor = 0.01,
  call = rlang::caller_env()
) {
  method <- with_error_class(rlang::arg_match(method), "samplyr_error_internal")
  r <- sum(variance_form_ranks(form))
  if (r == 0L) {
    abort_variance_form(
      "A variance form of rank zero has no replicate factors.",
      call = call
    )
  }
  nested <- attr(form, "nested")
  if (!is_null(nested)) {
    nested_rank <- sum(variance_form_ranks(nested$form1)) +
      sum(variance_form_ranks(nested$conditional))
    if (
      identical(method, "bootstrap") ||
        (identical(method, "exact") && replicates > nested_rank)
    ) {
      r <- nested_rank
    } else {
      nested <- NULL
    }
  }
  draws <- switch(
    method,
    bootstrap = function(rank) {
      matrix(stats::rnorm(rank * replicates), rank, replicates)
    },
    exact = variance_exact_draws(r, replicates, mse, call),
    fay = variance_fay_draws(r)
  )
  if (!is.function(draws)) {
    replicates <- ncol(draws)
  }
  d <- if (is_null(nested)) {
    variance_form_perturb(form, draws, replicates)
  } else {
    variance_nested_perturb(nested, draws, replicates)
  }
  weighted <- if (is_null(weights)) rep(TRUE, nrow(d)) else weights > 0
  tau <- variance_replicate_tau(d[weighted, , drop = FALSE], tau, min_factor)
  scale <- if (identical(method, "fay")) {
    tau^2
  } else if (mse) {
    tau^2 / replicates
  } else {
    tau^2 / (replicates - 1)
  }
  d <- d / tau
  d <- d + 1
  aligned <- !identical(method, "fay") &&
    (!is_null(nested) || isTRUE(attr(form, "phase1_aligned")))
  list(
    factors = d,
    scale = scale,
    tau = tau,
    rank = r,
    method = method,
    mse = mse,
    aligned = aligned,
    projected = !is_null(nested) && isTRUE(nested$projected)
  )
}

#' Row perturbations of a nested two-phase construction
#'
#' The phase-1 perturbations of the row of each phase-2 unit, plus those of
#' the conditional part. Within each phase-2 stratum that is not a census,
#' their mean is replaced by the mean over the phase-1 units of the stratum,
#' which is
#' zero for a stratum whose phase-1 count is fixed (`rows1` NULL).
#' @param phase1 The phase-1 perturbations on the rows of `nested$form1`,
#'   or NULL to draw them from that form, the conditional part then drawing
#'   from `e` alone.
#' @noRd
variance_nested_perturb <- function(nested, e, replicates, phase1 = NULL) {
  if (is.function(e) || !is_null(phase1)) {
    first <- e
    second <- e
  } else {
    r1 <- sum(variance_form_ranks(nested$form1))
    first <- e[seq_len(r1), , drop = FALSE]
    second <- e[-seq_len(r1), , drop = FALSE]
  }
  d1 <- phase1 %||% variance_form_perturb(nested$form1, first, replicates)
  d <- d1[nested$phase1_row, , drop = FALSE]
  for (h in seq_along(nested$pools)) {
    k <- nested$pools[[h]]
    shift <- colMeans(d[k, , drop = FALSE])
    rows1 <- nested$rows1[[h]]
    if (!is_null(rows1)) {
      shift <- shift - colMeans(d1[rows1, , drop = FALSE])
    }
    d[k, ] <- d[k, , drop = FALSE] - rep(shift, each = length(k))
  }
  d[nested$unit, , drop = FALSE] +
    variance_form_perturb(nested$conditional, second, replicates)
}

#' Centered draws with orthogonal rows, Q Q' = m I
#' @noRd
variance_exact_draws <- function(r, replicates, mse, call) {
  if (replicates <= r) {
    abort_samplyr(
      c(
        "Exact replicate variances require more replicates than the rank of the
         variance form.",
        "i" = "The form has rank {r}, and {.arg replicates} is {replicates}.",
        "i" = "Use at least {r + 1} replicates."
      ),
      class = "samplyr_error_replicates_below_rank",
      call = call
    )
  }
  z <- matrix(stats::rnorm(r * replicates), replicates, r)
  z <- z - rep(colMeans(z), each = replicates)
  basis <- qr.Q(qr(z))
  m <- if (mse) replicates else replicates - 1
  sqrt(m) * t(basis)
}

#' Rows 2 to r + 1 of a +1/-1 Hadamard matrix of order K > r, over sqrt(K)
#' @noRd
variance_fay_draws <- function(r) {
  rlang::check_installed(
    "survey",
    reason = "for Fay's generalized replication."
  )
  h <- 2 * survey::hadamard(r) - 1
  h[1L + seq_len(r), , drop = FALSE] / sqrt(ncol(h))
}

#' @noRd
variance_replicate_tau <- function(d, tau, min_factor) {
  if (identical(tau, "auto")) {
    lowest <- if (length(d)) min(d) else 0
    return(max(1, -lowest / (1 - min_factor)))
  }
  if (!is.numeric(tau) || length(tau) != 1L || !is.finite(tau) || tau <= 0) {
    abort_variance_form("tau must be \"auto\" or one positive number.")
  }
  tau
}
