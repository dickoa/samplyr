## What a sample's own draws fix, for variance_estimators() without a frame

#' Pool sizes and takes of each stage, read from what a sample drew
#'
#' The sample's recorded digest has the shape of the ex ante digest the
#' frame route builds, so the same builder reads it. A later stage keeps
#' only the pools of the parents the sample selected, each stage only the
#' units it selected, and certainty counts
#' come from the sample's rows, since a summary digest bins an element
#' stage's chances. The sample's rows stand for the frame where declared
#' variance strata are read, each pool found by its parent's key in the
#' previous stage's record. A stage whose certainty counts or variance
#' strata the record does not give has no fact and stays a risk. `NULL`
#' without a complete digest.
#' @noRd
sample_variance_facts <- function(sample, design, traits, call = caller_env()) {
  digest <- get_frame_digest(sample)
  if (
    is_null(digest) ||
      !identical(digest$status, "complete") ||
      length(digest$stages) != length(traits)
  ) {
    return(NULL)
  }
  certain <- list()
  keys <- list()
  unknown <- logical(length(traits))
  for (pos in seq_along(digest$stages)) {
    record <- digest$stages[[pos]]
    if (pos > 1L) {
      # As the digest's summary reads it, a pool under a parent the sample
      # did not select is resolved from the design alone.
      drawn <- record$pools$chance_status != "design_resolved"
      record$pools <- record$pools[drawn, , drop = FALSE]
    }
    units <- record$units
    if (!is_null(units) && !is_null(record$selected)) {
      picked <- paste(units$pool_id, units$unit_id) %in%
        paste(record$selected$pool_id, record$selected$unit_id)
      record$units <- units[picked, , drop = FALSE]
    }
    keys[[record$stage_id]] <- if (pos == 1L) {
      rep("", nrow(record$pools))
    } else {
      above <- digest$stages[[pos - 1L]]$selected
      as.character(above$key[match(record$pools$parent_unit, above$unit_id)])
    }
    counts <- pool_certainty_counts(record, sample = sample)
    # Without a rule, a stage drawn with replacement takes no unit for sure,
    # as the export reads `.certainty_k`.
    flag <- sample[[paste0(".certainty_", traits[[pos]]$stage)]]
    if (
      anyNA(counts) &&
        identical(traits[[pos]]$kind, "wr") &&
        !stage_declares_certainty(sample, traits[[pos]]$stage) &&
        !any(flag %in% TRUE)
    ) {
      counts <- rep(0L, length(counts))
    }
    unknown[pos] <- anyNA(counts) &&
      traits[[pos]]$kind %in% c("pps_wor", "wr")
    certain[[record$stage_id]] <- counts
    digest$stages[[pos]] <- record
  }
  attr(digest, "exante_pool_certain") <- certain
  attr(digest, "exante_pool_keys") <- keys
  rows <- as.data.frame(sample)
  facts <- variance_facts_from_digest(
    digest,
    design,
    traits,
    frame = rows,
    realized = TRUE,
    call = call
  )
  unread <- vapply(
    seq_along(traits),
    function(pos) {
      k <- traits[[pos]]$stage
      !is_null(design$stages[[k]]$strata$variance_strata) &&
        is_null(declared_digest_pool_groups(design, k, rows, digest, pos))
    },
    logical(1)
  )
  facts[!unknown & !unread]
}
