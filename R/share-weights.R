## Share weights with a linked target population

# This post-selection transform follows Lavallee section 2.2.2.

#' Share design weights with a linked target population
#'
#' `share_weights()` applies the generalized weight share method
#' (\enc{Lavallée}{Lavallee} 2007) to a sample of a source population, and
#' returns a weighted sample of a target population linked to it. The rows
#' of the result are units of the target population, not the selected
#' units.
#'
#' @section The weight:
#' Every target unit of a target cluster reached by the sample has the same
#' weight, computed from the rows of the source sample:
#'
#' \deqn{w_i = \sum_r w_r \frac{L_{ri}}{L_i}}{w_i = sum_r w_r * L_ri / L_i}
#'
#' The sum is over the selected source rows \eqn{r}, with \eqn{w_r} the
#' design weight of the row. \eqn{L_{ri}}{L_ri} is the number of links from
#' the source unit of row \eqn{r} to cluster \eqn{i}, or the total of their
#' importances, and \eqn{L_i} is the same quantity summed over the whole
#' source population. A unit selected more than once has one row per
#' selection, and each row adds its weight.
#'
#' With one weight per cluster, the estimates of a total computed from the
#' units and from the clusters agree.
#'
#' @section The denominator:
#' `multiplicity` has no default. The denominator `L_i` counts the links of
#' the whole source population, not of the sample, so counting the rows of a
#' link table assumes that the table is a complete register. An incomplete
#' register biases the weights, so the assumption is stated in the call:
#' name a column of `targets` that contains the population multiplicity, or
#' state with [complete_links()] that `links` is complete.
#'
#' [weighted_links()] replaces the 0 or 1 indicator of a link with a
#' nonnegative importance. The estimator stays unbiased when the importances
#' of each target cluster have a positive total (\enc{Lavallée}{Lavallee}
#' 2007, section 4.5). Counting links is the case where every importance is
#' 1.
#'
#' @section Panels and occasions:
#' An occasion is rejected. Its weights contain an activation factor
#' computed over the source units, and a target cluster can be linked to
#' source units of different panels, so no single activation factor applies
#' to a target unit. Share the weights of the master instead. A master with
#' a panel assignment is accepted, and the result has no panel assignment,
#' because a panel belongs to a selected source unit. `execute()` with
#' `period` stops with an error on the result.
#'
#' A panel that follows the people of the units selected at its first
#' occasion is supported. The sample is the source, and the people of the
#' households reached at each later occasion are the targets. When their
#' keys and households contain the occasion, one call weights every
#' occasion, and a change estimated from the export keeps the covariance
#' between occasions, as in the second example.
#'
#' @section Coverage:
#' A target cluster with no link to the source population is never reached,
#' and the expected estimate of a total omits the total of that cluster
#' (\enc{Lavallée}{Lavallee} 2007, Constraint 2.1). This can be checked only
#' when `targets` lists the whole target population, with
#' `target_scope = "population"`. The result records it, and
#' [summary()][summary.tbl_sample] reports it.
#'
#' A target unit with no direct link, in a reached cluster, receives the
#' weight of its cluster. This is correct, and is one of the reasons to use
#' the method.
#'
#' @section Export:
#' [as_svydesign()] exports the result with one row per contribution of a
#' selected source unit to a target unit, weighted by the recorded
#' coefficient times the design weight of the source unit. A source unit
#' contributes to every target of the clusters that it reaches, including
#' targets without a direct link to it. The export can have more rows than
#' the result, and the weighted totals agree. A selected source unit linked to
#' no target is exported as one row with weight 0 and `NA` in the target
#' variables, with a warning, so estimates require `na.rm = TRUE`. The
#' expanded rows represent the source design when its variance is computed
#' from its selected units with replacement or with a sampling fraction,
#' as for `"srswor"`, `"srswr"`, `"systematic"` and `"pps_multinomial"`.
#' The export stops with an error for a first stage of random size and for
#' a stage with an unequal-probability variance without replacement, such as
#' `"pps_brewer"` or `"cube"`, and the restrictions of [as_svydesign()] on
#' the source design also apply.
#'
#' [as_svrepdesign()] replicates the source design and shares the weights
#' within each replicate, with the replicate types that [as_svrepdesign()]
#' supports for the source design. A two-phase source requires the
#' generalized replicates, `"gen_boot"` or `"fay_gen_rep"`.
#'
#' @param x An executed `tbl_sample`, the sample of the source population.
#' @param targets The target register, with one row per target unit, in the
#'   scope given by `target_scope`. Required, because a link table contains
#'   only linked units and cannot list a unit that has no direct link.
#' @param links The link table, with one row per link between a source unit
#'   and a target unit. Each link must appear once, because a link counted
#'   twice changes both the numerator and the denominator.
#' @param by,to Named character vectors that match the source sample and the
#'   target register to `links`, in the direction of a dplyr join:
#'   `c(local_column = "links_column")`. `by` identifies the source unit at
#'   the level of the links, and `share_weights()` uses the recorded draw
#'   numbers to distinguish the rows of a unit selected more than once. `to`
#'   must identify the rows of `targets`.
#' @param within The target cluster, \enc{Lavallée}{Lavallee}'s \eqn{i}, which
#'   is never inferred. A bare column of `targets` for the clustered method,
#'   `NULL` to make every target unit its own cluster, or [extend_links()] to
#'   remove the clusters by extending the links across them.
#' @param ... Must be empty. Arguments after it are matched by exact name.
#' @param multiplicity The population multiplicity \eqn{L_{ik}}{L_ik} of
#'   each target unit \eqn{k} of cluster \eqn{i}, the number of its links
#'   in the whole source population. Its total over the cluster is
#'   \eqn{L_i} of the weight formula. A bare column of `targets`, or
#'   [complete_links()] to state that `links` is the complete register of the
#'   population, from which `share_weights()` counts it. For links with an
#'   importance instead of a presence, [weighted_links()].
#' @param target_scope The scope of `targets`. With `"reached"`, the
#'   default, `targets` lists every unit of the clusters reached by the
#'   sample. With `"population"`, it lists the whole target population, which
#'   is required to check for clusters that are never reached.
#'
#' @return A `tbl_sample` whose rows are target units. `.weight` is the
#'   shared estimation weight, `.unit_links` the population multiplicity of
#'   the unit, and `.cluster_links` the denominator of its cluster. With
#'   [weighted_links()], these two are `.link_weight` and
#'   `.cluster_link_weight`, the same quantities as totals of importances,
#'   and only the pair of the scale in use is returned. The recorded design
#'   still describes the selection from the source population.
#'
#' @references
#' \enc{Lavallée}{Lavallee}, P. (2007). *Indirect Sampling*. Springer.
#'
#' @examples
#' dwellings <- data.frame(dwelling_id = 1:20, region = rep(1:2, each = 10))
#' sample <- sampling_design() |>
#'   draw(n = 8) |>
#'   execute(dwellings, seed = 1)
#'
#' ## Two people per dwelling, each linked to the dwelling they live in
#' people <- data.frame(
#'   person_id = 1:40,
#'   household = rep(1:20, each = 2)
#' )
#' links <- data.frame(dwelling_id = rep(1:20, each = 2), person_id = 1:40)
#'
#' share_weights(
#'   sample,
#'   targets = people,
#'   links = links,
#'   by = c(dwelling_id = "dwelling_id"),
#'   to = c(person_id = "person_id"),
#'   within = household,
#'   multiplicity = complete_links()
#' )
#'
#' ## A panel that follows the people of the selected dwellings
#' # By occasion 2, person 4 has moved in with person 5 of a dwelling not
#' # selected, and a baby is born in household 1. Only the people present at
#' # occasion 1 have links.
#' occasion_1 <- data.frame(person_id = 1:40, household = rep(1:20, each = 2))
#' occasion_2 <- rbind(occasion_1, data.frame(person_id = 41, household = 1))
#' occasion_2$household[occasion_2$person_id %in% c(4, 5)] <- 21
#' followed <- occasion_1[occasion_1$household %in% sample$dwelling_id, ]
#'
#' # The keys contain the occasion, so one call weights both occasions, and a
#' # change estimated from the as_svrepdesign() export keeps their covariance.
#' occasions <- list(occasion_1, occasion_2)
#' targets <- do.call(rbind, lapply(1:2, function(t) {
#'   roster <- occasions[[t]]
#'   roster <- roster[roster$household %in%
#'     roster$household[roster$person_id %in% followed$person_id], ]
#'   data.frame(
#'     key = paste(t, roster$person_id),
#'     occasion = t,
#'     household = paste(t, roster$household),
#'     at_first = as.integer(roster$person_id <= 40)
#'   )
#' }))
#' links <- data.frame(
#'   dwelling_id = rep(followed$household, 2),
#'   key = paste(rep(1:2, each = nrow(followed)), followed$person_id)
#' )
#'
#' panel <- share_weights(
#'   sample,
#'   targets = targets,
#'   links = links,
#'   by = c(dwelling_id = "dwelling_id"),
#'   to = c(key = "key"),
#'   within = household,
#'   multiplicity = at_first
#' )
#'
#' # The new household has one link of weight 2.5 and two members present at
#' # occasion 1
#' as.data.frame(panel)[panel$household == "2 21", c("key", ".weight")]
#'
#' @family weight sharing
#' @export
share_weights <- function(
  x,
  targets,
  links,
  by,
  to,
  within,
  ...,
  multiplicity = NULL,
  target_scope = c("reached", "population")
) {
  check_keyword_args(enquos(...), c("multiplicity", "target_scope"))
  target_scope <- with_error_class(
    rlang::arg_match(target_scope),
    "samplyr_error_share_weights_input"
  )

  # Diagnose required data arguments before evaluation.
  check_share_required(c(
    if (missing(x)) "x",
    if (missing(targets)) "targets",
    if (missing(links)) "links",
    if (missing(by)) "by",
    if (missing(to)) "to"
  ))

  if (!is_tbl_sample(x)) {
    abort_samplyr(
      "{.arg x} must be an executed {.cls tbl_sample}.",
      class = "samplyr_error_share_weights_input"
    )
  }
  check_single_replicate(x, "share_weights")
  check_sample_unmodified(x, "share_weights")
  check_share_source_no_reserve(x)
  check_no_dispositions(x, "share_weights", "share the weights of")
  check_share_source_not_occasion(x)
  x <- normalize_extracted_replicate(x)
  check_weight_contract(
    x,
    "share_weights",
    class = "samplyr_error_share_weights_weight_contract",
    advice = c(
      "i" = "Weights are shared once. Chaining a second transformation would
             compose two link structures into one weight vector that neither
             record describes."
    )
  )

  targets <- check_share_table(targets, "targets")
  links <- check_share_table(links, "links")

  within_spec <- parse_within(enquo(within), targets)
  mult_spec <- parse_multiplicity(enquo(multiplicity))

  by <- parse_join_map(by, "by", x, "the sample", links)
  to <- parse_join_map(to, "to", targets, "{.arg targets}", links)

  validate_share_inputs(x, targets, links, by, to, within_spec, mult_spec)

  generated <- weight_share_generated_cols[[mult_spec$scale]]
  check_generated_cols(targets, generated, "share_weights")
  reserved <- samplyr_reserved_names(names(targets))
  if (length(reserved) > 0L) {
    abort_samplyr(
      c(
        "{.arg targets} uses column names reserved by {.pkg samplyr}.",
        "x" = "Reserved names: {.field {reserved}}",
        "i" = "Rename these columns before calling {.fn share_weights}."
      ),
      class = "samplyr_error_frame_reserved_names"
    )
  }

  parts <- gwsm_compute(x, targets, links, by, to, within_spec, mult_spec)

  result_targets <- targets[parts$kept, , drop = FALSE]
  result_targets[[generated[[1]]]] <- parts$unit_links[parts$kept]
  result_targets[[generated[[2]]]] <- parts$cluster_links[parts$kept]
  result_targets[[".weight"]] <- apply_share_operator(
    parts$operator,
    x[[".weight"]]
  )

  record <- new_weight_share_record(
    operator = parts$operator,
    source_sample = x,
    source_integrity = attr(x, "metadata")$integrity,
    source_key_cols = names(by),
    target_key_cols = names(to),
    target_cluster = within_spec$col,
    within_mode = within_spec$mode,
    denominator = list(mode = mult_spec$mode, scale = mult_spec$scale),
    coverage = new_weight_share_coverage(
      target_scope = target_scope,
      n_target_units = nrow(targets),
      n_target_clusters = parts$n_clusters,
      n_reached_clusters = parts$n_reached,
      n_unlinked_units = sum(parts$unit_links[parts$kept] == 0),
      # Reached scope cannot identify population orphans.
      orphan_clusters = if (identical(target_scope, "population")) {
        parts$orphan_clusters
      },
      cluster_digest = if (identical(target_scope, "population")) {
        parts$cluster_digest
      }
    ),
    generated_cols = generated,
    call_info = list(
      fn = "share_weights",
      by = by,
      to = to,
      within = within_spec,
      multiplicity = mult_spec,
      target_scope = target_scope
    )
  )

  result <- new_tbl_sample(
    data = result_targets,
    design = get_design(x),
    stages_executed = get_stages_executed(x),
    seed = attr(x, "seed"),
    metadata = list()
  )
  attach_weight_share_record(result, record)
}

#' Assert that a link table is the complete population register
#'
#' A declarative marker for [share_weights()]'s `multiplicity` argument. It
#' states that `links` contains every link in the source population, not only the
#' links of the sampled units, and so authorizes samplyr to count it.
#'
#' It makes the same assertion inside [weighted_links()]'s `total` argument,
#' where what is totaled is the link importances rather than the links.
#'
#' Named for the assertion rather than for the counting it triggers, because
#' the assertion is what a reader has to check.
#'
#' @return `complete_links()` is only meaningful inside
#'   `share_weights(multiplicity = )` or `weighted_links(total = )`, and
#'   otherwise throws an error.
#'
#' @examples
#' # Used inside share_weights():
#' # share_weights(sample, targets, links, by, to, within = hh,
#' #               multiplicity = complete_links())
#'
#' @family weight sharing
#' @export
complete_links <- function() {
  abort_marker_misused(
    "complete_links",
    c("share_weights(multiplicity = ...)", "weighted_links(total = ...)")
  )
}

#' Weight links by their importance rather than counting them
#'
#' A declarative marker for [share_weights()]'s `multiplicity` argument. It
#' replaces the 0/1 link indicator with a non-negative quantity saying how much
#' of a target unit each link accounts for: a subsidiary's share of an
#' enterprise's assets, a child's share of time with each parent.
#'
#' \enc{Lavallée}{Lavallee} (2007, sec. 4.5) generalizes the method to any such
#' quantity with no loss of theory, subject to Constraint 4.1: the total over
#' each target cluster must be strictly positive.
#'
#' The argument is not called `theta`. \enc{Lavallée}{Lavallee} (2007) uses that
#' name for normalized link constants and `survey::multiframe()` uses it for an
#' unrelated frame-compositing factor, and a workflow can involve both.
#'
#' @param x A single non-negative column of `links` with the importance of
#'   each link.
#' @param total The population total of that importance for each target unit:
#'   a column of `targets`, or [complete_links()] to assert that `links` is the
#'   complete population register and let samplyr total the importances. That
#'   is the same assertion `multiplicity = complete_links()` makes about
#'   counts, so it is the same marker.
#'
#' @return `weighted_links()` is only meaningful inside
#'   `share_weights(multiplicity = )` and otherwise throws an error.
#'
#' @references
#' \enc{Lavallée}{Lavallee}, P. (2007). *Indirect Sampling*. Springer.
#'
#' @examples
#' # Used inside share_weights():
#' # share_weights(sample, targets, links, by, to, within = enterprise,
#' #               multiplicity = weighted_links(asset_share,
#' #                                             total = population_assets))
#' # or, asserting that `links` is the complete register:
#' # share_weights(sample, targets, links, by, to, within = enterprise,
#' #               multiplicity = weighted_links(asset_share,
#' #                                             total = complete_links()))
#'
#' @family weight sharing
#' @export
weighted_links <- function(x, total) {
  abort_marker_misused(
    "weighted_links",
    "share_weights(multiplicity = ...)"
  )
}

#' Eliminate target clusters by extending links across them
#'
#' A declarative marker for [share_weights()]'s `within` argument. It requests
#' \enc{Lavallée}{Lavallee} (2007, sec. 5.3): a source unit linked to any member
#' of a cluster is treated as linked to all of them, and target units are then
#' treated as their own clusters.
#'
#' This is not a simplification of the clustered method. It produces a
#' different weight, because the extended structure counts source units
#' reaching a cluster where the clustered form counts links into it.
#'
#' @param x A single column of `targets` naming the cluster. The column is
#'   required: the extension is defined over the cluster, so it cannot be
#'   expressed without one.
#'
#' @return `extend_links()` is only meaningful inside
#'   `share_weights(within = )` and otherwise throws an error.
#'
#' @references
#' \enc{Lavallée}{Lavallee}, P. (2007). *Indirect Sampling*. Springer.
#'
#' @examples
#' # Used inside share_weights():
#' # share_weights(sample, targets, links, by, to,
#' #               within = extend_links(household),
#' #               multiplicity = complete_links())
#'
#' @family weight sharing
#' @export
extend_links <- function(x) {
  abort_marker_misused("extend_links", "share_weights(within = ...)")
}

## Argument parsing

#' @noRd
share_column_name <- function(expr, env) {
  column_term_name(expr, env)
}

#' @noRd
parse_within <- function(quo, targets, call = caller_env()) {
  if (rlang::quo_is_missing(quo)) {
    abort_samplyr(
      c(
        "{.arg within} must be given.",
        "i" = "{.arg within} gives the target cluster, and every unit of a
               cluster receives the same weight.",
        "i" = "Use a bare column of {.arg targets}, {.code NULL} to make every
               target unit its own cluster, or {.fn extend_links}.",
        "i" = "{.arg within} is never inferred, because a wrong cluster changes
               every weight."
      ),
      class = "samplyr_error_share_weights_within",
      call = call
    )
  }

  expr <- quo_get_expr(quo)
  env <- quo_get_env(quo)
  if (is_null(expr)) {
    return(list(mode = "singleton", col = NULL))
  }
  if (is_call(expr, "extend_links", ns = marker_namespaces)) {
    args <- as.list(expr)[-1]
    ext_col <- if (length(args) == 1L) share_column_name(args[[1]], env)
    if (is_null(ext_col)) {
      abort_samplyr(
        c(
          "{.fn extend_links} requires exactly one column name.",
          "i" = "The links are extended within a cluster, so the column that
                 gives the cluster of each target unit is required."
        ),
        class = "samplyr_error_share_weights_within",
        call = call
      )
    }
    return(list(mode = "extended", col = ext_col))
  }
  col <- share_column_name(expr, env)
  if (!is_null(col)) {
    return(list(mode = "cluster", col = col))
  }

  abort_samplyr(
    c(
      "{.arg within} must be a column name, {.code NULL}, or
       {.fn extend_links}.",
      "x" = "Got {.code {as_label(expr)}}."
    ),
    class = "samplyr_error_share_weights_within",
    call = call
  )
}

#' @noRd
parse_multiplicity <- function(quo, call = caller_env()) {
  expr <- quo_get_expr(quo)
  env <- quo_get_env(quo)

  if (is_call(expr, "weighted_links", ns = marker_namespaces)) {
    return(parse_weighted_links(expr, env, call = call))
  }

  if (is_null(expr)) {
    abort_samplyr(
      c(
        "{.arg multiplicity} must be given.",
        "i" = "It is the population number of links to a target unit, summed
               over the whole source population and not over the sample.",
        "i" = "Name a column of {.arg targets} that contains it, or give
               {.code multiplicity = complete_links()} to state that
               {.arg links} is the complete population register.",
        "i" = "Counting the links given, without that statement, would bias
               every weight whose links are only partly recorded."
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }
  if (is_call(expr, "complete_links", ns = marker_namespaces)) {
    if (length(as.list(expr)) != 1L) {
      abort_samplyr(
        "{.fn complete_links} accepts no arguments.",
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
    return(list(
      mode = "complete_links",
      scale = "binary",
      col = NULL,
      total_col = NULL
    ))
  }
  col <- share_column_name(expr, env)
  if (!is_null(col)) {
    return(list(
      mode = "supplied",
      scale = "binary",
      col = col,
      total_col = NULL
    ))
  }

  abort_samplyr(
    c(
      "{.arg multiplicity} must be a column of {.arg targets},
       {.fn complete_links}, or {.fn weighted_links}.",
      "x" = "Got {.code {as_label(expr)}}."
    ),
    class = "samplyr_error_share_weights_multiplicity",
    call = call
  )
}

#' Read `weighted_links(col, total = )`
#'
#' Two separate things are read: the column of `links` that contains the
#' link importance, and the source of the population total of that
#' importance. The second is the choice `complete_links()` makes for counts,
#' made the same way, because it prevents the same bias.
#' @noRd
parse_weighted_links <- function(expr, env, call = caller_env()) {
  # Match marker formals to accept documented argument names.
  matched <- tryCatch(
    as.list(match.call(weighted_links, expr))[-1],
    error = function(e) NULL
  )
  value_expr <- matched$x
  total_expr <- matched$total
  value_col <- if (!is_null(value_expr)) share_column_name(value_expr, env)

  if (is_null(value_col) || is_null(total_expr)) {
    abort_samplyr(
      c(
        "{.fn weighted_links} requires a column of {.arg links} and a
         {.arg total}.",
        "i" = "{.code weighted_links(importance, total = population_total)},
               or {.code total = complete_links()} to state that
               {.arg links} is the complete population register."
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }

  if (is_call(total_expr, "complete_links", ns = marker_namespaces)) {
    # Preserve the legacy stored mode for file compatibility.
    return(list(
      mode = "complete_weighted_links",
      scale = "quantitative",
      col = value_col,
      total_col = NULL
    ))
  }
  total_col <- share_column_name(total_expr, env)
  if (!is_null(total_col)) {
    return(list(
      mode = "weighted_links",
      scale = "quantitative",
      col = value_col,
      total_col = total_col
    ))
  }

  abort_samplyr(
    c(
      "{.arg total} must be a column of {.arg targets} or
       {.fn complete_links}.",
      "x" = "Got {.code {as_label(total_expr)}}."
    ),
    class = "samplyr_error_share_weights_multiplicity",
    call = call
  )
}

#' Name the required arguments the call left out
#'
#' All of them at once rather than the first, because a call that omits one
#' usually omits its partner: `by` and `to` are the two halves of one join,
#' and `targets` and `links` are the two tables it runs over.
#' @noRd
check_share_required <- function(absent, call = caller_env()) {
  if (length(absent) == 0L) {
    return(invisible(NULL))
  }
  says <- c(
    x = "the sample of the source population",
    targets = "the target register, one row per target unit",
    links = "the link table, one row per source-target link",
    by = "the columns matching the sample to {.arg links}",
    to = "the columns matching {.arg targets} to {.arg links}"
  )
  abort_samplyr(
    c(
      "{.fn share_weights} requires {cli::qty(length(absent))}{?an argument/
       arguments} that the call does not give.",
      "x" = "Missing: {.arg {absent}}.",
      stats::setNames(
        vapply(
          absent,
          function(a) {
            cli::format_inline("{.arg {a}} is {says[[a]]}.")
          },
          character(1)
        ),
        rep("i", length(absent))
      )
    ),
    class = "samplyr_error_share_weights_input",
    call = call
  )
}

#' Stop with an error for an occasion used as the source of a transformation
#'
#' The `.weight` of an occasion includes the activation factor `m_b / a_bt`,
#' randomized over the source units of a block. Sharing from it would pass
#' that factor to target units, and a target cluster can be linked to source
#' units of different panels, so no single factor applies to it.
#'
#' The master is accepted. Its assignment record is dropped, for the same
#' reason: a panel belongs to a selected source unit, and the rows of the
#' result are target units.
#' @noRd
check_share_source_not_occasion <- function(x, call = caller_env()) {
  occasion <- sample_occasion(x)
  if (is_null(occasion)) {
    return(invisible(NULL))
  }
  realized <- sample_occasion_phrase(x)
  abort_samplyr(
    c(
      "{.fn share_weights} does not accept an occasion.",
      "x" = "This sample contains {realized}, returned from a master by
             activation.",
      "i" = "A shared weight is one number per target unit, and a target
             cluster can be linked to source units of different panels, so no
             single activation factor applies to a target unit.",
      "i" = "Share the weights of the master:
             {.code share_weights(master, targets = ..., links = ...)}."
    ),
    class = "samplyr_error_share_weights_occasion",
    call = call
  )
}

#' Reject a source sample drawn with a reserve, finalized or not
#'
#' The weights of an unfinalized list describe the whole list, and the
#' exports of shared weights cannot build a finalized stage.
#' @noRd
check_share_source_no_reserve <- function(x, call = caller_env()) {
  stages <- unsettled_reserve_stages(x)
  finalized <- holds_settled_reserve(x)
  if (length(stages) == 0L && !finalized) {
    return(invisible(NULL))
  }
  problem <- if (length(stages) > 0L) {
    "{cli::qty(length(stages))}Stage{?s} {stages} {?has/have} a reserve that
     is not finalized."
  } else {
    "The reserve of this sample was finalized with
     {.code execute(sample, response_status = )}."
  }
  abort_samplyr(
    c(
      "{.fn share_weights} requires a source sample drawn without a reserve.",
      "x" = problem,
      "i" = "The exports of shared weights build the source design stage by
             stage. The finite population correction of a finalized stage is
             unknown, because its respondents are a random subset of a number
             of respondents that was not observed.",
      "i" = "Draw the source sample without a reserve. A finalized reserve is
             exported by ultimate clusters with {.fn as_svydesign}, without
             shared weights."
    ),
    class = if (length(stages) > 0L) {
      "samplyr_error_reserve_unsettled"
    } else {
      "samplyr_error_reserve_full_export"
    },
    call = call
  )
}

#' @noRd
check_share_table <- function(value, arg, call = caller_env()) {
  if (!is.data.frame(value)) {
    abort_samplyr(
      "{.arg {arg}} must be a data frame.",
      class = "samplyr_error_share_weights_input",
      call = call
    )
  }
  if (nrow(value) == 0L) {
    abort_samplyr(
      c(
        "{.arg {arg}} has no rows.",
        "i" = "{.fn share_weights} requires at least one row in
               {.arg {arg}}."
      ),
      class = "samplyr_error_share_weights_input",
      call = call
    )
  }
  value
}

#' Read a `c(local = "links_column")` mapping
#'
#' The join direction of dplyr, which users already know. Keys inferred from
#' common names are rejected, as in `frame_ref`, because a column name
#' common to two tables does not show that the column has the same meaning.
#' @noRd
parse_join_map <- function(
  map,
  arg,
  local,
  local_label,
  links,
  call = caller_env()
) {
  nms <- names(map)
  if (
    !is.character(map) || length(map) == 0L || is_null(nms) || !all(nzchar(nms))
  ) {
    abort_samplyr(
      c(
        "{.arg {arg}} must be a named character vector.",
        "i" = "Name the columns as a join does:
               {.code {arg} = c(local_column = \"links_column\")}."
      ),
      class = "samplyr_error_share_weights_keys",
      call = call
    )
  }

  missing_local <- setdiff(nms, names(local))
  if (length(missing_local) > 0) {
    abort_samplyr(
      c(
        "{.arg {arg}} names {cli::qty(length(missing_local))}{?a column/columns}
         {local_label} does not have.",
        "x" = "Missing: {.field {missing_local}}."
      ),
      class = "samplyr_error_share_weights_keys",
      call = call
    )
  }
  missing_link <- setdiff(unname(map), names(links))
  if (length(missing_link) > 0) {
    abort_samplyr(
      c(
        "{.arg {arg}} names {cli::qty(length(missing_link))}{?a column/columns}
         {.arg links} does not have.",
        "x" = "Missing: {.field {missing_link}}."
      ),
      class = "samplyr_error_share_weights_keys",
      call = call
    )
  }
  map
}

## Input validation

#' @noRd
validate_share_inputs <- function(
  x,
  targets,
  links,
  by,
  to,
  within,
  mult,
  call = caller_env()
) {
  check_key_types(x, links, by, "by", call = call)
  check_key_types(targets, links, to, "to", call = call)
  check_no_missing_keys(x, names(by), "the sample", call = call)
  check_no_missing_keys(targets, names(to), "targets", call = call)
  check_no_missing_keys(links, unname(c(by, to)), "links", call = call)

  if (anyDuplicated(as.data.frame(links)[unname(c(by, to))]) > 0L) {
    abort_samplyr(
      c(
        "Each link must appear once in {.arg links}.",
        "x" = "Some source and target pair appears on more than one row.",
        "i" = "A link counted twice increases the numerator of its target and
               the denominator of its cluster, which changes the weights.",
        "i" = "Reduce {.arg links} to distinct pairs."
      ),
      class = "samplyr_error_share_weights_links",
      call = call
    )
  }

  # A unit drawn more than once has a row per hit, distinguished by its draw
  # in this phase or, recorded by a later phase, in an earlier phase.
  draws <- hit_columns(names(x))
  src_keys <- make_group_key(as.data.frame(x), c(names(by), draws))
  if (anyDuplicated(src_keys) > 0L) {
    abort_samplyr(
      c(
        "{.arg by} must identify the rows of the sample.",
        "x" = "{sum(duplicated(src_keys))} row{?s} repeat{?s/} a key.",
        "i" = "Each sample row adds its weight to the targets it links to,
               so rows that share a key add that weight once per row while
               the link counts once.",
        "i" = "Give the links at the level of the sample's rows, or reduce
               the sample to the linked unit first."
      ),
      class = "samplyr_error_share_weights_keys",
      call = call
    )
  }

  tgt_keys <- make_group_key(as.data.frame(targets), names(to))
  if (anyDuplicated(tgt_keys) > 0L) {
    abort_samplyr(
      c(
        "{.arg to} must identify target rows uniquely.",
        "x" = "{sum(duplicated(tgt_keys))} row{?s} repeat{?s/} a key.",
        "i" = "Each weight belongs to one target unit, so a key must identify
               one row."
      ),
      class = "samplyr_error_share_weights_keys",
      call = call
    )
  }

  if (!is_null(within$col) && !within$col %in% names(targets)) {
    abort_samplyr(
      c(
        "{.arg within} names {.field {within$col}}, which {.arg targets} does
         not have."
      ),
      class = "samplyr_error_share_weights_within",
      call = call
    )
  }
  if (!is_null(within$col) && anyNA(targets[[within$col]])) {
    abort_samplyr(
      c(
        "{.field {within$col}} has missing values.",
        "i" = "A target unit with no cluster cannot be given the cluster's
               weight."
      ),
      class = "samplyr_error_share_weights_within",
      call = call
    )
  }

  if (identical(mult$mode, "supplied")) {
    check_supplied_multiplicity(
      x,
      targets,
      links,
      by,
      to,
      mult$col,
      within,
      call = call
    )
  }
  if (identical(mult$scale, "quantitative")) {
    check_weighted_links(
      targets,
      links,
      within,
      mult,
      x = x,
      by = by,
      to = to,
      call = call
    )
  }

  invisible(NULL)
}

#' @noRd
check_weighted_links <- function(
  targets,
  links,
  within,
  mult,
  x,
  by,
  to,
  call = caller_env()
) {
  # No accepted normalization exists for this extended weighted case.
  if (identical(within$mode, "extended")) {
    abort_samplyr(
      c(
        "{.fn weighted_links} and {.fn extend_links} cannot be combined.",
        "x" = "An extended link requires an importance, and samplyr defines
               none for it.",
        "i" = "Use {.fn extend_links} with counted links, or keep the cluster
               and use {.fn weighted_links} with it."
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }

  if (!mult$col %in% names(links)) {
    abort_samplyr(
      "{.fn weighted_links} names {.field {mult$col}}, which {.arg links} does
       not have.",
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }
  value <- links[[mult$col]]
  if (!is.numeric(value) || !all(is.finite(value)) || any(value < 0)) {
    abort_samplyr(
      c(
        "{.field {mult$col}} must be finite non-negative numbers with no
         missing values.",
        "i" = "It is the importance of a link, and a negative importance would
               subtract one target unit's representation from another's."
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }

  if (!is_null(mult$total_col)) {
    if (!mult$total_col %in% names(targets)) {
      abort_samplyr(
        "{.arg total} names {.field {mult$total_col}}, which {.arg targets}
         does not have.",
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
    total <- targets[[mult$total_col]]
    if (!is.numeric(total) || !all(is.finite(total)) || any(total < 0)) {
      abort_samplyr(
        c(
          "{.field {mult$total_col}} must be finite non-negative numbers with
           no missing values.",
          "i" = "It is the population total of the link importances."
        ),
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
    # The population total covers at least the links the sample shows, as a
    # supplied count of links does.
    src_key_sample <- make_group_key(as.data.frame(x), names(by))
    src_key_links <- make_group_key(as.data.frame(links), unname(by))
    link_tgt <- match(
      make_group_key(as.data.frame(links), unname(to)),
      make_group_key(as.data.frame(targets), names(to))
    )
    usable <- (src_key_links %in% src_key_sample) & !is.na(link_tgt)
    sampled <- vapply(split(value[usable], link_tgt[usable]), sum, numeric(1))
    at <- as.integer(names(sampled))
    too_low <- sampled > total[at] * (1 + sqrt(.Machine$double.eps))
    if (any(too_low)) {
      abort_samplyr(
        c(
          "{.field {mult$total_col}} is smaller than the importance of the
           sampled links.",
          "x" = "{sum(too_low)} target row{?s} {?has/have} sampled links
                 whose importances sum to more than the value of
                 {.field {mult$total_col}}.",
          "i" = "{.field {mult$total_col}} is the total of the importances of
                 every link in the source population, so it must be at least
                 the total of the links in the sample."
        ),
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' @noRd
check_supplied_multiplicity <- function(
  x,
  targets,
  links,
  by,
  to,
  col,
  within,
  call = caller_env()
) {
  if (!col %in% names(targets)) {
    abort_samplyr(
      "{.arg multiplicity} names {.field {col}}, which {.arg targets} does not
       have.",
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }
  value <- targets[[col]]
  if (
    !is.numeric(value) ||
      !all(is.finite(value)) ||
      any(value < 0) ||
      any(value != trunc(value))
  ) {
    abort_samplyr(
      c(
        "{.field {col}} must be whole numbers, zero or more, with no missing
         values.",
        "i" = "It is a count of links in the source population. For links
               with an importance, use {.fn weighted_links}."
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }

  # Extended multiplicity must be constant within target cluster.
  if (identical(within$mode, "extended")) {
    cl <- make_group_key(as.data.frame(targets), within$col)
    varies <- tapply(value, cl, function(v) length(unique(v)) > 1L)
    if (any(varies)) {
      abort_samplyr(
        c(
          "{.field {col}} must be constant within each target cluster.",
          "x" = "{sum(varies)} cluster{?s} {?has/have} more than one value.",
          "i" = "With {.fn extend_links} the multiplicity is that of the
                 extended structure, in which every unit of a cluster has the
                 same links, so it is constant within the cluster.",
          "i" = "Supply the extended multiplicity, or use
                 {.fn complete_links}, so that {.fn share_weights} counts the
                 links after the extension."
        ),
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
  }

  src_key_sample <- make_group_key(as.data.frame(x), names(by))
  src_key_links <- make_group_key(as.data.frame(links), unname(by))
  tgt_key_targets <- make_group_key(as.data.frame(targets), names(to))
  tgt_key_links <- make_group_key(as.data.frame(links), unname(to))
  link_tgt <- match(tgt_key_links, tgt_key_targets)
  usable <- (src_key_links %in% src_key_sample) & !is.na(link_tgt)

  if (any(usable)) {
    if (identical(within$mode, "extended")) {
      cl_key <- make_group_key(as.data.frame(targets), within$col)
      cl_index <- vctrs::vec_group_loc(cl_key)
      cl_of_tgt <- match(cl_key, cl_index$key)
      pairs <- vctrs::vec_unique(data.frame(
        cl = cl_of_tgt[link_tgt[usable]],
        src = src_key_links[usable],
        stringsAsFactors = FALSE
      ))
      sampled <- tabulate(pairs$cl, nbins = nrow(cl_index))[cl_of_tgt]
    } else {
      pairs <- vctrs::vec_unique(data.frame(
        tgt = link_tgt[usable],
        src = src_key_links[usable],
        stringsAsFactors = FALSE
      ))
      sampled <- tabulate(pairs$tgt, nbins = nrow(targets))
    }
    too_low <- sampled > value
    if (any(too_low)) {
      n_bad <- sum(too_low)
      abort_samplyr(
        c(
          "{.field {col}} must be at least the number of distinct sampled
           links.",
          "x" = "{n_bad} target row{?s} {?has/have} more distinct sampled links
                 in {.arg links} than the value of {.field {col}}.",
          "i" = "{.field {col}} counts links in the whole source population, so
                 it must be at least the count observed in the sample."
        ),
        class = "samplyr_error_share_weights_multiplicity",
        call = call
      )
    }
  }

  invisible(NULL)
}

#' @noRd
check_key_types <- function(local, links, map, arg, call = caller_env()) {
  for (i in seq_along(map)) {
    lhs <- local[[names(map)[[i]]]]
    rhs <- links[[unname(map)[[i]]]]
    if (!share_key_types_compatible(lhs, rhs)) {
      abort_samplyr(
        c(
          "{.arg {arg}} must match columns of compatible types.",
          "x" = "{.field {names(map)[[i]]}} is {.cls {class(lhs)[[1]]}} and
                 {.field {unname(map)[[i]]}} is {.cls {class(rhs)[[1]]}}.",
          "i" = "Keys are compared as values, so a number and the text of that
                 number are different units."
        ),
        class = "samplyr_error_share_weights_keys",
        call = call
      )
    }
  }
  invisible(NULL)
}

#' @noRd
share_key_types_compatible <- function(lhs, rhs) {
  numeric_like <- function(v) is.numeric(v) && !is.factor(v)
  if (numeric_like(lhs) && numeric_like(rhs)) {
    return(TRUE)
  }
  # Compare factors and labels as character-like keys.
  chr_like <- function(v) is.character(v) || is.factor(v)
  if (chr_like(lhs) && chr_like(rhs)) {
    return(TRUE)
  }
  identical(class(lhs), class(rhs))
}

#' @noRd
check_no_missing_keys <- function(data, cols, label, call = caller_env()) {
  bad <- cols[vapply(cols, function(cl) anyNA(data[[cl]]), logical(1))]
  if (length(bad) == 0) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Key columns of {label} have missing values.",
      "x" = "Missing in {.field {bad}}.",
      "i" = "A missing key matches no row, so the rows with a missing key
             would be left out of the weights."
    ),
    class = "samplyr_error_share_weights_keys",
    call = call
  )
}

## The method itself

#' Steps 1 to 4 of the generalized weight share method
#'
#' Returns the operator, the two link columns over all target rows, which
#' target rows the result keeps, and the coverage counts. The weight itself is
#' left to `apply_share_operator()`, so the map and the arithmetic stay
#' separable and the same map serves every replicate.
#' @noRd
gwsm_compute <- function(
  x,
  targets,
  links,
  by,
  to,
  within,
  mult,
  call = caller_env()
) {
  n_src <- nrow(x)
  n_tgt <- nrow(targets)

  src_key_sample <- make_group_key(as.data.frame(x), names(by))
  src_key_links <- make_group_key(as.data.frame(links), unname(by))
  tgt_key_targets <- make_group_key(as.data.frame(targets), names(to))
  tgt_key_links <- make_group_key(as.data.frame(links), unname(to))

  cluster_key <- if (identical(within$mode, "singleton")) {
    tgt_key_targets
  } else {
    make_group_key(as.data.frame(targets), within$col)
  }
  cl_index <- vctrs::vec_group_loc(cluster_key)
  cluster_of_target <- match(cluster_key, cl_index$key)
  n_clusters <- nrow(cl_index)

  link_tgt <- match(tgt_key_links, tgt_key_targets)
  src_index <- vctrs::vec_group_loc(src_key_sample)
  link_src_grp <- match(src_key_links, src_index$key)

  # Missing linked targets invalidate a claimed complete register.
  orphaned <- !is.na(link_src_grp) & is.na(link_tgt)
  if (any(orphaned)) {
    abort_samplyr(
      c(
        "{.arg links} contains target units that are not in
         {.arg targets}.",
        "x" = "{sum(orphaned)} link{?s} from selected source units name{?s/} a
               target that is not in the register.",
        "i" = "Every target unit linked to a selected unit must be in
               {.arg targets}, or its cluster would be returned without all
               its units."
      ),
      class = "samplyr_error_share_weights_coverage",
      call = call
    )
  }

  # Binary links are quantitative links with unit importance.
  link_value <- if (identical(mult$scale, "quantitative")) {
    as.numeric(links[[mult$col]])
  } else {
    rep(1, nrow(links))
  }

  population <- gwsm_population_links(
    links,
    link_tgt,
    link_value,
    src_key_links,
    cluster_of_target,
    n_tgt,
    n_clusters,
    targets,
    within,
    mult
  )

  contrib <- gwsm_contributions(
    link_tgt,
    link_src_grp,
    link_value,
    src_index,
    cluster_of_target,
    cl_index,
    within
  )

  denom <- population$denominator[unlist(
    cl_index$loc[contrib$cluster],
    use.names = FALSE
  )]
  if (any(denom <= 0)) {
    abort_samplyr(
      c(
        "A target cluster reached by the sample must have links in the
         source population.",
        "x" = "{sum(denom <= 0)} contribution{?s} would divide by zero.",
        "i" = if (identical(mult$scale, "quantitative")) {
          "The total importance of the links of a target cluster must be
           positive (Lavall\u00e9e 2007, Constraint 4.1)."
        } else {
          "This cluster is linked to a selected unit, so the total of its
           link importances in the population cannot be zero."
        },
        # Compare totals only when the caller supplied one.
        "i" = if (mult$mode %in% c("supplied", "weighted_links")) {
          "The total given for this cluster is zero, but the cluster is
           linked to a selected unit."
        } else {
          "With {.fn complete_links}, the total of a cluster is the sum of
           its importances in {.arg links}, and every importance of this
           cluster is zero."
        }
      ),
      class = "samplyr_error_share_weights_multiplicity",
      call = call
    )
  }
  # A link of importance 0 contributes nothing and reaches no cluster.
  contrib <- lapply(contrib, function(v) v[contrib$count > 0])
  reached <- unique(contrib$cluster)
  kept <- cluster_of_target %in% reached

  # Expand contributions to keep weights constant within cluster.
  units_of <- cl_index$loc[contrib$cluster]
  reps <- lengths(units_of)
  target_row <- unlist(units_of, use.names = FALSE)
  source_row <- rep(contrib$source, reps)
  numer <- rep(contrib$count, reps)
  denom <- population$denominator[target_row]

  # Index operator rows against the result.
  position <- cumsum(kept)
  operator <- new_share_operator(
    target_row = position[target_row],
    source_row = source_row,
    share = numer / denom,
    n_target = sum(kept),
    n_source = n_src
  )

  orphan_clusters <- cl_index$key[population$cluster_total <= 0]

  list(
    operator = operator,
    unit_links = population$unit,
    cluster_links = population$denominator,
    kept = kept,
    n_clusters = n_clusters,
    n_reached = length(reached),
    orphan_clusters = orphan_clusters,
    # Digest target clusters without storing the register.
    cluster_digest = rlang::hash(sort(enc2utf8(cl_index$key), method = "radix"))
  )
}

#' Population link totals: step 2, and the one that is not about the sample
#'
#' The denominator sums over the whole source population. Each branch reads
#' the values supplied by the user or counts a table declared complete.
#' @noRd
gwsm_population_links <- function(
  links,
  link_tgt,
  link_value,
  src_key_links,
  cluster_of_target,
  n_tgt,
  n_clusters,
  targets,
  within,
  mult
) {
  known <- !is.na(link_tgt)

  if (identical(within$mode, "extended")) {
    # Extended multiplicity counts source units reaching the cluster.
    unit <- if (identical(mult$mode, "supplied")) {
      as.numeric(targets[[mult$col]])
    } else {
      cl_of_link <- cluster_of_target[link_tgt[known]]
      pairs <- unique(data.frame(
        cluster = cl_of_link,
        source = src_key_links[known],
        stringsAsFactors = FALSE
      ))
      per_cluster <- tabulate(pairs$cluster, nbins = n_clusters)
      per_cluster[cluster_of_target]
    }
    # Every cluster member has the cluster total.
    return(list(
      unit = unit,
      denominator = unit,
      cluster_total = cluster_totals(
        unit,
        cluster_of_target,
        n_clusters,
        mean_within = TRUE
      )
    ))
  }

  supplied_col <- switch(
    mult$mode,
    supplied = mult$col,
    weighted_links = mult$total_col,
    NULL
  )
  unit <- if (!is_null(supplied_col)) {
    as.numeric(targets[[supplied_col]])
  } else {
    # Sum importance over the asserted complete register.
    totals <- numeric(n_tgt)
    if (any(known)) {
      agg <- rowsum(link_value[known], group = link_tgt[known], reorder = TRUE)
      totals[as.integer(rownames(agg))] <- agg
    }
    totals
  }
  total <- cluster_totals(unit, cluster_of_target, n_clusters)
  list(
    unit = unit,
    denominator = total[cluster_of_target],
    cluster_total = total
  )
}

#' @noRd
cluster_totals <- function(
  unit,
  cluster_of_target,
  n_clusters,
  mean_within = FALSE
) {
  if (mean_within) {
    # Any member states the cluster-constant value.
    out <- numeric(n_clusters)
    out[cluster_of_target] <- unit
    return(out)
  }
  as.numeric(rowsum(unit, group = cluster_of_target, reorder = TRUE)[
    match(seq_len(n_clusters), sort(unique(cluster_of_target)))
  ])
}

#' Numerator counts: which sample rows reach which target cluster, how often
#' @noRd
gwsm_contributions <- function(
  link_tgt,
  link_src_grp,
  link_value,
  src_index,
  cluster_of_target,
  cl_index,
  within
) {
  usable <- !is.na(link_tgt) & !is.na(link_src_grp)
  if (!any(usable)) {
    return(list(cluster = integer(0), source = integer(0), count = numeric(0)))
  }

  cl <- cluster_of_target[link_tgt[usable]]
  grp <- link_src_grp[usable]
  value <- link_value[usable]

  if (identical(within$mode, "extended")) {
    # Count source presence once per extended cluster.
    keep <- !duplicated(data.frame(cl = cl, grp = grp))
    cl <- cl[keep]
    grp <- grp[keep]
    value <- value[keep]
  }

  # Each selected occurrence contributes its own weight.
  rows <- src_index$loc[grp]
  reps <- lengths(rows)
  long <- data.frame(
    cluster = rep(cl, reps),
    source = unlist(rows, use.names = FALSE)
  )
  long_value <- rep(value, reps)

  agg <- vctrs::vec_group_loc(long)
  order_in_groups <- unlist(agg$loc, use.names = FALSE)
  group_id <- rep(seq_len(nrow(agg)), lengths(agg$loc))
  list(
    cluster = agg$key$cluster,
    source = agg$key$source,
    count = as.numeric(rowsum(long_value[order_in_groups], group = group_id))
  )
}
