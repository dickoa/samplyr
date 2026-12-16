#' Define sampling units (clusters)
#'
#' `cluster_by()` sets the sampling units of the current stage, for a cluster
#' or multi-stage design. A stratum defined by [stratify_by()] is a subgroup
#' within which units are selected, whereas a cluster defined by
#' `cluster_by()` is selected as a whole, with all its rows.
#'
#' @param .data A `sampling_design` object (piped from [sampling_design()],
#'   [add_stage()], or [stratify_by()]), before the stage's [draw()].
#' @param ... Clustering variables as bare column names that identify the
#'   sampling units, or as `.data[[v]]` for a name stored in a variable.
#'   Usually a single variable, such as `ea_id`. Names stored in a character
#'   vector `v` are spliced with `!!!rlang::syms(v)`. The arguments here must
#'   be unnamed, as in [stratify_by()].
#' @param nest Whether cluster ids are read within the strata of the stage.
#'   With `TRUE` (the default), town 1 of county A and town 1 of county B are
#'   two different units. With `FALSE`, the ids must be unique across the
#'   strata, and [execute()] stops with an error when they repeat. Without
#'   [stratify_by()] at the stage, `nest` has no effect.
#'
#' @return A modified `sampling_design` object with clustering specified.
#'
#' @details
#' `cluster_by()` defines the units to select, and [draw()] sets the selection
#' method and the sample size. With stratification, selection takes place
#' separately within each stratum. With clustering, only the selected clusters
#' are in the sample.
#'
#' # Multi-stage designs
#'
#' In a multi-stage design, each stage usually has its own clustering
#' variable. For example, schools are selected at stage 1 with
#' `cluster_by(school_id)`, classrooms within the selected schools at stage 2
#' with `cluster_by(classroom_id)`, and students within the selected
#' classrooms at stage 3, with no `cluster_by()`.
#'
#' # Ids numbered within strata and parents
#'
#' Many frames number units within the level above them: towns 1, 2, 3 in
#' every county, households 1, 2, 3 in every enumeration area. A unit is
#' identified by its own id, the strata of its stage and the units selected
#' at the earlier stages.
#'
#' - The units of a stage are always identified within the units selected at
#'   earlier stages, so `classroom_id = 1` can appear in every school.
#' - With `nest = TRUE`, the ids of a stage are read within its strata, so
#'   `stratify_by(county) |> cluster_by(town)` selects towns as county and town
#'   pairs. When the ids are unique across the strata of the stage within each
#'   parent, the strata are not added to the key. When they repeat, the strata
#'   are added to the key, and a separate frame for a later stage must then
#'   contain them, with the identifiers of the earlier stages that such a frame
#'   always contains. [get_design()] on the executed sample prints the key as
#'   `town (within county)`.
#'
#' Nesting uses only the variables named in the design. If town ids restart
#' in every district but the stage is stratified by region alone, towns of
#' different districts with the same id are merged into one unit. Name each
#' level under which the ids restart, as strata or in `cluster_by()`, for
#' example `cluster_by(district, town)`.
#'
#' With `nest = FALSE`, the ids are checked for uniqueness across strata.
#' [execute()] then stops with an error for a cluster coded into two strata,
#' such as an enumeration area whose households have different urban and
#' rural codes, instead of splitting it into two units with part of the rows
#' each.
#'
#' @section Order of operations:
#' Within a stage, `cluster_by()` and [stratify_by()] are optional and come
#' before [draw()], in either order. `draw()` is required and closes the
#' stage, so `cluster_by()` cannot follow it. The stage grammar, and the
#' reason for the order, are described in [sampling_design()].
#'
#' @examples
#' ## Simple cluster sample: 30 EAs
#' sampling_design() |>
#'   cluster_by(ea_id) |>
#'   draw(n = 30) |>
#'   execute(zwe_eas, seed = 123)
#'
#' ## Stratified cluster sample: 10 EAs in each of the urban and rural strata
#' sampling_design() |>
#'   stratify_by(urban_rural) |>
#'   cluster_by(ea_id) |>
#'   draw(n = 10) |>
#'   execute(zwe_eas, seed = 1)
#'
#' ## PPS cluster sample with households as the measure of size
#' sampling_design() |>
#'   cluster_by(ea_id) |>
#'   draw(n = 50, method = "pps_brewer", mos = households) |>
#'   execute(zwe_eas, seed = 2026)
#'
#' ## Town ids restart in every county: town 1 of each county is a separate
#' ## unit
#' towns <- data.frame(
#'   county = rep(c("A", "B"), each = 6),
#'   town = rep(1:3, times = 4),
#'   household = 1:12
#' )
#' sampling_design() |>
#'   stratify_by(county) |>
#'   cluster_by(town) |>
#'   draw(n = 2) |>
#'   execute(towns, seed = 1)
#'
#' ## Two-stage cluster sample
#' zwe_frame <- zwe_eas |>
#'   dplyr::mutate(district_hh = sum(households), .by = district)
#'
#' sampling_design() |>
#'   add_stage(label = "Districts") |>
#'     cluster_by(district) |>
#'     draw(n = 20, method = "pps_brewer", mos = district_hh) |>
#'   add_stage(label = "EAs") |>
#'     draw(n = 10) |>
#'   execute(zwe_frame, seed = 1234)
#'
#' @seealso
#' [sampling_design()] for creating designs,
#' [stratify_by()] for stratification,
#' [draw()] for specifying selection,
#' [add_stage()] for multi-stage designs
#'
#' @family design specification
#' @export
cluster_by <- function(.data, ..., nest = TRUE) {
  if (is.data.frame(.data)) {
    abort_frame_misplaced("cluster_by")
  }
  if (!is_sampling_design(.data)) {
    abort_samplyr(
      "{.arg .data} must be a {.cls sampling_design} object",
      class = "samplyr_error_design_expected"
    )
  }
  check_stage_open(.data, "cluster_by")

  vars_quo <- enquos(...)
  if (length(vars_quo) == 0) {
    abort_samplyr(
      "At least one clustering variable must be specified",
      class = "samplyr_error_grouping_variables"
    )
  }

  check_grouping_dots(
    vars_quo,
    "cluster_by",
    "nest",
    "Clustering variables are passed as bare column names."
  )
  if (!is.logical(nest) || length(nest) != 1L || is.na(nest)) {
    abort_samplyr(
      "{.arg nest} must be TRUE or FALSE.",
      class = "samplyr_error_cluster_argument"
    )
  }

  vars <- unname(vapply(
    vars_quo,
    function(q) {
      column_term_name(quo_get_expr(q), quo_get_env(q)) %||% NA_character_
    },
    character(1)
  ))
  if (anyNA(vars)) {
    abort_samplyr(
      c(
        "{.fn cluster_by} variables must be column names: bare, or
         {.code .data[[v]]} for a name stored in a variable.",
        "x" = "Tidy-select helpers and expressions are not supported.",
        "i" = "Example: {.code cluster_by(ea_id)}",
        "i" = "For names stored in a character vector {.code v}, write
               {.code cluster_by(!!!rlang::syms(v))}."
      ),
      class = "samplyr_error_grouping_variables"
    )
  }

  cluster_spec <- new_cluster_spec(vars = vars, nest = nest)

  current <- .data$current_stage
  if (current < 1 || current > length(.data$stages)) {
    abort_internal(
      "Invalid design state: no current stage",
      call = current_env()
    )
  }

  if (!is_null(.data$stages[[current]]$clusters)) {
    abort_samplyr(
      c(
        "Clustering is already defined for this stage.",
        "i" = "To use other clustering variables, change the existing
                 {.fn cluster_by} call. To start the next stage, end this one
                 with {.fn draw}, then call {.fn add_stage}."
      ),
      class = "samplyr_error_stage_duplicate"
    )
  }

  .data$stages[[current]]$clusters <- cluster_spec
  .data$validated <- FALSE
  .data
}

#' Add a stage's strata to its cluster key when its ids repeat across them
#' @noRd
nest_stage_clusters <- function(design, stage_idx, frame) {
  spec <- design$stages[[stage_idx]]$clusters
  if (is_null(spec) || !isTRUE(spec$nest) || !is_null(spec$within)) {
    return(design)
  }
  added <- setdiff(design$stages[[stage_idx]]$strata$vars, spec$vars)
  if (length(added) == 0L || !all(c(spec$vars, added) %in% names(frame))) {
    return(design)
  }
  unit_vars <- intersect(
    unique(c(collect_ancestor_cluster_vars(design, stage_idx), spec$vars)),
    names(frame)
  )
  pairs <- vctrs::vec_slice(
    vctrs::new_data_frame(.subset(frame, c(unit_vars, added)), n = nrow(frame)),
    unique_key_loc(frame, c(unit_vars, added))
  )
  pairs <- pairs[stats::complete.cases(pairs), , drop = FALSE]
  if (anyDuplicated(pairs[, unit_vars, drop = FALSE]) > 0L) {
    design$stages[[stage_idx]]$clusters <- new_cluster_spec(
      vars = c(added, spec$vars),
      nest = TRUE,
      within = added
    )
  }
  design
}

#' The cluster variables a stage declared, before frame resolution
#' @noRd
declared_cluster_vars <- function(spec) {
  if (is_null(spec)) {
    return(character(0))
  }
  setdiff(spec$vars, spec$within)
}

#' A design as the user declared it, with frame resolution undone
#' @noRd
declared_design <- function(design) {
  for (i in seq_along(design$stages)) {
    spec <- design$stages[[i]]$clusters
    if (!is_null(spec)) {
      design$stages[[i]]$clusters <- new_cluster_spec(
        vars = declared_cluster_vars(spec),
        nest = spec$nest
      )
    }
  }
  design
}
