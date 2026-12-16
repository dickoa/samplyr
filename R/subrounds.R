#' Divide a sample into the subrounds of one period
#'
#' `subrounds()` is passed to `execute(panels = )` to spread the selected
#' units over the `k` subrounds of one reporting period, such as the months
#' of a yearly survey. Each unit, certainty units included, is assigned to
#' one subround, and the units of each stratum are spread over the
#' subrounds as evenly as the stratum size allows.
#' `execute(sample, period = 1, subround = s)` returns the sample of
#' subround `s` with its weights, and `execute(sample, period = 1)` returns
#' the whole period. For rotation groups, which can be active at several
#' occasions, pass a count or a schedule to `panels` instead (see
#' [panel_assignment]).
#'
#' @param k The number of subrounds, a whole number of at least 2.
#'
#' @return A `samplyr_subrounds` object, for the `panels` argument of
#'   [execute()].
#'
#' @details
#' # Subrounds and rotation groups
#'
#' With a count or a schedule, `panels` divides the sample into rotation
#' groups, and a unit selected with certainty is active at every occasion.
#' With `subrounds(k)`, every unit belongs to one subround, whether or not
#' it was selected with certainty, so it is visited once. The assignment is
#' the one described in [panel_assignment], random with fixed quotas within
#' each stratum, in blocks that follow the `control` order, so each
#' subround is spread over the stratum as the whole sample is. The subround
#' of a unit is recorded in `.panel`.
#'
#' # Sizes of the subrounds
#'
#' The units are assigned within pools: the strata of the assignment stage,
#' and below stage 1 the strata within each selected parent. A pool has the
#' same number of units in every subround when its size is a multiple of
#' `k`, for example 24 EAs per district over 12 months. Otherwise the
#' numbers differ by one between subrounds. A pool must have at least `k`
#' units, so that every subround has a unit of each pool.
#'
#' # Weights
#'
#' `.weight` is valid for the whole period, which
#' `execute(sample, period = 1)` returns.
#' `execute(sample, period = 1, subround = s)` multiplies `.weight` by the
#' inverse of the activation probability of the subround, which is the
#' quota of the subround in the block over the block size. This factor is
#' `k` when the quota of the subround is one `k`th of its block, and
#' differs from `k` otherwise, so multiplying the weights by `k` is not
#' valid in general.
#' [summary()][summary.tbl_sample] reports how evenly each stratum fills
#' the subrounds.
#'
#' [as_svydesign()] exports a subround by ultimate clusters for every
#' selection method, PPS included, as described in [panel_assignment]. With
#' `as_svydesign(method = "full")`, a subround is exported as two phases,
#' with the activation as the second phase. This requires every stage of the
#' master to be drawn with equal probabilities and a fixed sample size, as
#' with `"srswor"`, `"srswr"` or `"systematic"`, because [survey::twophase()]
#' reads the inclusion probabilities of phase 1 from population counts.
#'
#' # Subrounds in a multi-stage design
#'
#' Subrounds assigned at the first stage of a multi-stage design give the
#' work plan of the field teams. `dplyr::filter(sample, .panel == s)` lists
#' the primary units of subround `s` for the listing teams. That table is a
#' work list, not a sample to continue. Its weights are those of the whole
#' period, without the activation factor of the subround, and
#' [as_svydesign()] stops with an error on a stage drawn from it.
#'
#' The later stages are drawn from the sample itself, for one subround with
#' its listing, `sample <- execute(sample, listing, period = 1, subround = s)`,
#' or for every subround at once, `execute(sample, listing)`. The section
#' "Drawing the later stages occasion by occasion" of [panel_assignment]
#' gives the rules of the first form. Once the later stages of a subround
#' are drawn, `execute(sample, period = 1, subround = s)` returns its sample
#' and weights.
#'
#' @examples
#' ## Spread 24 EAs per region over 12 months
#' monthly <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 24, method = "pps_systematic", mos = households,
#'        control = c(province, commune)) |>
#'   execute(bfa_eas, seed = 1, panels = subrounds(12))
#'
#' ## Every region has two EAs in each month
#' table(monthly$region, monthly$.panel)[1:3, ]
#' summary(monthly)
#'
#' ## The sample of the third month, with its weights
#' march <- execute(monthly, period = 1, subround = 3)
#' nrow(march)
#'
#' ## A unit selected with certainty is assigned to one subround
#' poura <- subset(bfa_eas, commune == "Poura" & urban_rural == "Urban")
#' small <- sampling_design() |>
#'   draw(n = 12, method = "pps_systematic", mos = households) |>
#'   execute(poura, seed = 1, panels = subrounds(12))
#' tabulate(small$.panel, 12)
#'
#' @family panels and rotation
#' @export
subrounds <- function(k) {
  if (
    !is.numeric(k) ||
      length(k) != 1L ||
      !is_integerish_numeric(k) ||
      k < 2 ||
      k > .Machine$integer.max
  ) {
    abort_samplyr(
      c(
        "{.arg k} must be a single whole number of at least 2.",
        "i" = "With one subround, the sample is not divided."
      ),
      class = "samplyr_error_panel_count",
      call = current_env()
    )
  }
  structure(list(k = as.integer(round(k))), class = "samplyr_subrounds")
}

#' @export
format.samplyr_subrounds <- function(x, ...) {
  rlang::check_dots_empty()
  paste0("<subrounds: ", x$k, ">")
}

#' @export
print.samplyr_subrounds <- function(x, ...) {
  rlang::check_dots_empty()
  cat(format(x), "\n", sep = "")
  invisible(x)
}

#' Does the panel specification declare subrounds rather than rotation?
#' @noRd
is_subrounds_spec <- function(spec) {
  identical(spec$certainty, "assigned")
}
