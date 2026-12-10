#' The roles of the columns execution adds for each stage
#'
#' Stage `k`'s column of a role is named `.<role>_<k>`, such as `.draw_2`.
#' @noRd
stage_column_roles <- c(
  "weight",
  "fpc",
  "draw",
  "certainty",
  "reserve",
  "zone",
  "variance_group"
)

#' The name of stage `k`'s column of `role`
#' @noRd
stage_column <- function(role, k) {
  paste0(".", role, "_", k)
}

#' The hit columns of stages `k`, none when `k` is empty
#'
#' A unit or pool of stage `k` is qualified by the hits of stages 1 to
#' `k - 1`, and a first stage has none. `stage_column()` would name `.draw_`
#' for no stage, a column a frame may hold.
#' @noRd
draw_columns <- function(k) {
  if (length(k) == 0L) {
    return(character(0))
  }
  stage_column("draw", k)
}

#' The pattern of the stage columns of one or more roles
#' @noRd
stage_column_pattern <- function(role) {
  paste0("^\\.(", paste(role, collapse = "|"), ")_[0-9]+$")
}

#' The names among `nms` that are stage columns of `role`, in their order
#' @noRd
stage_columns <- function(nms, role) {
  grep(stage_column_pattern(role), nms, value = TRUE)
}

#' The stage number of each stage column of `role`
#' @noRd
stage_column_stage <- function(cols, role) {
  as.integer(sub(paste0("^\\.", role, "_"), "", cols))
}

#' Is each name a column that a sample carries from execution?
#'
#' Exact names, not prefixes: `.weight_adj` is the user's. These columns
#' are protected in a sample and stripped when it is reused as a frame.
#' @noRd
is_samplyr_column <- function(nms) {
  exact <- c(
    ".weight",
    ".sample_id",
    ".stage",
    ".panel",
    ".replicate",
    ".period",
    ".subround",
    ".visit"
  )
  nms %in%
    exact |
    grepl(stage_column_pattern(stage_column_roles), nms) |
    grepl("^\\.phase[0-9]+_(row|draw_[0-9]+)$", nms)
}

#' The phase a sample is, counting the phases it was drawn from
#' @noRd
sample_phase_index <- function(x) {
  k <- 1L
  prev <- sample_prev_phase(x)
  while (is.list(prev) && is_tbl_sample(prev$sample)) {
    k <- k + 1L
    prev <- sample_prev_phase(prev$sample)
  }
  k
}

#' The column of a later phase that numbers the rows of this sample
#'
#' A sample reused as a frame gives each of its rows its position, in a
#' column named after its phase, so that a later phase's rows link back to
#' it without any identifier the design declares.
#' @noRd
phase_row_column <- function(x) {
  paste0(".phase", sample_phase_index(x), "_row")
}

#' The columns telling apart the hits of one unit
#'
#' `.draw_k` of this phase's stages, and `.phase<j>_draw_k` carried from an
#' earlier phase.
#' @noRd
hit_columns <- function(nms) {
  grep("^\\.(phase[0-9]+_)?draw_[0-9]+$", nms, value = TRUE)
}

#' The hit numbers of a sample, under the names a later phase reads them by
#'
#' `.draw_k` numbers the hits of a stage that can take a unit more than
#' once. A later phase drawn from the sample carries it as `.phase<j>_draw_k`,
#' so its design can stratify within each hit.
#' @return Named character vector, the carried names by the sample's own.
#' @noRd
phase_draw_columns <- function(x) {
  own <- stage_columns(names(x), "draw")
  stats::setNames(
    sub("^\\.draw_", paste0(".phase", sample_phase_index(x), "_draw_"), own),
    own
  )
}

#' A frame as a new phase drawn from it reads it
#'
#' A sample gains the columns [execute()] gives a new phase drawn from it,
#' its row positions and hit numbers. Any other frame is returned as is.
#' @noRd
with_phase_carried_columns <- function(frame) {
  if (!is_tbl_sample(frame)) {
    return(frame)
  }
  df <- as.data.frame(frame)
  df[[phase_row_column(frame)]] <- seq_len(nrow(df))
  with_phase_draw_columns(df, frame)
}

#' A sample's rows with its hit numbers under their carried names
#' @noRd
with_phase_draw_columns <- function(df, x) {
  carried <- phase_draw_columns(x)
  for (own in names(carried)) {
    df[[carried[[own]]]] <- df[[own]]
  }
  df
}

#' The column names execution writes, which an input may not hold
#'
#' The columns a sample carries, and the ones execution uses on the way
#' before naming them by stage or dropping them. The latter never reach a
#' sample, and `._prev_phase_weight` must survive the stripping of a
#' reused frame.
#' @return The members of `nms` that are reserved.
#' @noRd
samplyr_reserved_names <- function(nms) {
  working <- c(
    ".fpc",
    ".pik",
    ".draw",
    ".certainty",
    ".reserve",
    ".zone",
    ".variance_group",
    "._prev_phase_weight"
  )
  unique(nms[is_samplyr_column(nms) | nms %in% working])
}

#' The generated columns of a sample, in column order
#'
#' Stripped from a sample reused as a frame, and guarded by
#' `dplyr_col_modify.tbl_sample()`.
#' @noRd
samplyr_internal_cols <- function(x) {
  names(x)[is_samplyr_column(names(x))]
}
