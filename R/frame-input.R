#' Supply sampling frames and stage registers
#'
#' A frame is a data frame or a nonempty ordered list of data frames. A data
#' frame and a one-element list that contains it have the same meaning.
#' [execute()] also accepts one data frame per stage as separate arguments
#' in `...`.
#'
#' @section Frames in a call:
#' Frames are matched by position, so a name given to a frame in `...` or in
#' a list is a label. Arguments after `...` must be named in full, and a
#' frame label close to one of them (`seedd`, or the singular `stage`, `rep`
#' or `panel`) is an error. A single unnamed list of data frames cannot be
#' combined with separate frames. Names inside the list are labels, so a
#' misspelled argument must be written outside the list to be reported. The
#' column names of a frame must be unique and must differ from the column
#' names of the execution output, such as `.weight`, `.sample_id`, `.stage`,
#' `.weight_k` or `.fpc_k` for stage `k`.
#'
#' @section One hierarchy or separate registers:
#' A single hierarchy contains the rows of the requested stages, including
#' the parent identifiers. Identifiers of a lower stage can repeat across
#' parent units, because each unit is identified by its ancestry from the
#' earlier stages. Variables that describe a selected cluster, such as its
#' measure of size and its stratum, must be constant within the cluster.
#'
#' Separate registers describe one sampling level each and are matched to
#' the requested stages by position. List names label the registers in
#' messages, and do not reorder stages or define joins. The register of a
#' stage contains the identifier of its units, when the stage has
#' [cluster_by()], and the identifiers of the units of the stages above. The
#' register of the first stage does not require the identifiers of lower
#' stages.
#'
#' @section Columns copied from one register to the next:
#' With one register per stage, each register is given in full. [execute()]
#' restricts it to the units selected at the stage above and copies onto it
#' the variables of the earlier stages, so a lower register does not need to
#' be filtered or to repeat the stratification columns of the stages above.
#' A stratification column of an earlier stage can be absent from a
#' register, but a copy of it in the register with different values is an
#' error. The measure of size of each earlier stage is copied too, so the
#' sample contains the values from which the inclusion probabilities of
#' every stage were computed.
#'
#' Every other column with one value per unit of its register, such as a
#' coordinate or an area name, is copied as well, so the sample has the
#' columns of one merged frame. The whole register is read, so the columns
#' copied do not depend on the units selected. A column that varies within a
#' unit is not copied. A column added to a sample between two calls exists
#' on its rows only, and is copied when it has one value per unit there.
#' When a register has a column of the same name, the column of the register
#' is kept, and a variable of that name used at the stage of the register
#' must be a column of the register.
#'
#' Before any stage is drawn, every later stage is checked on all the units
#' it could reach, as [validate_frame()] checks them, so a defect in a unit
#' not selected with the given seed is still an error. [execute()] applies
#' the same transition between stages with one frame for every stage, with
#' one register per stage, and in a continuation. With one random number
#' stream shared by the calls, with `stages` given at every intermediate
#' call, and with the candidate units of each pool in the same order, the
#' three forms select the same sample.
#'
#' @section Continuing fieldwork:
#' Use `execute(partial_sample, next_register)` to continue the same design
#' after listing. The earlier selection and weights are kept, the columns of
#' the selected units are copied onto the register as described in "Columns
#' copied from one register to the next", and without `stages` every
#' remaining stage is executed. When one frame could be the register of the
#' next stage or a frame of several remaining stages, the two give
#' different samples, so `execute()` and [validate_frame()] require
#' `stages` and stop with an error without it.
#'
#' A listing built from the partial sample, for example with
#' [dplyr::reframe()] or [tidyr::uncount()], can contain its generated
#' columns (`.weight`, `.fpc_1`, ...). A continuation removes them before
#' selection, except `.draw_k`. A unit selected more than once by a method
#' with replacement has one row per selection in the sample, so a listing
#' built from those rows lists the unit once per selection, and its
#' `.draw_k` values identify the rows of each selection. A listing without
#' `.draw_k` lists each unit once, and the rows of the unit are sampled for
#' every selection. Build such a listing from the unique selected units, and
#' keep `.draw_k` whenever a listing expands the rows of the sample. A
#' listing that keeps `.draw_k` must list every selection of the units it
#' contains, and no other.
#'
#' Passing the original design as `.data` starts a new execution at stage 1
#' and treats a `tbl_sample` frame as a previous phase. When that frame is a
#' partial result of the same design, `execute()` gives a warning and draws
#' the new phase. A data frame that still contains sampling attributes or
#' generated columns cannot be the frame of a new execution of a design. To
#' use such rows as an unrelated frame, remove both.
#'
#' Use `execute(new_design, previous_sample)` to select a new phase from an
#' earlier sample. This records an additional probability sampling
#' operation, distinct from continuing the unfinished stages of a design.
#'
#' Frame checks apply before selection. Column names must be unambiguous,
#' design variables must be present, and keys and cluster-level variables
#' must satisfy the identity rules of the design. A frame fingerprint in a
#' saved design records the data given, and does not certify that the
#' design can be executed on it.
#'
#' @section Size of a sample from a large frame:
#' After a partial execution on one frame, the sample contains every row
#' under the selected units, because the next stage is drawn from those
#' rows. On a frame of persons, the stage-1 sample of a two-stage design
#' contains every person of the selected EAs. With stage 1 drawn from a
#' register of EAs, one row per EA, the partial sample has one row per
#' selected EA, and the person frame is passed when the design continues, as
#' in `execute(partial, persons)`. The design is the same.
#'
#' A factor column keeps all its levels in the sample, as any subset of a
#' factor in R, so an identifier stored as a factor with many levels uses
#' about as much memory in the sample as in the frame. `droplevels()` on the
#' sample removes the unused levels, and identifiers stored as character
#' have no levels.
#'
#' @section Other data frame classes:
#' A frame of a class that extends `data.frame`, other than a tibble, is
#' read by its columns. Every column keeps its class, and the methods of the
#' frame class (for example a subsetting rule that always keeps a column)
#' are not used, so the sample is the one that the same columns in a plain
#' data frame give. The sample is a tibble for every frame class.
#'
#' The grouping of a grouped or rowwise frame is ignored, and the result is
#' not grouped. Grouping does not stratify a design. Strata are declared
#' with [stratify_by()]. The first time a grouped frame is passed in a
#' session, a message states that its grouping is ignored.
#'
#' @seealso [execute()], [validate_frame()], [frame_summary()],
#'   [write_design()], `vignette("introduction")`
#' @family reference topics
#' @name frame_input_grammar
NULL

#' Bring one supplied frame to the form every function reads
#'
#' samplyr subsets, groups and joins frames as plain data frames. A class
#' that extends `data.frame` can change what those operations do, for
#' example with a `[` method that keeps a column regardless of the columns
#' requested. So a frame whose class samplyr does not know is read by its
#' columns alone, with base `.subset2()`, into a tibble. The columns and
#' their classes are kept, and the methods of the frame class are not.
#'
#' Plain data frames, tibbles and samplyr's samples are left unchanged.
#' Grouped and rowwise frames are not among them, so they are rebuilt too.
#' This drops the grouping, so that a `group_by()` does not reach the joins
#' between stages or the output. A grouped sample keeps its
#' class, which two-phase sampling needs, and its grouping is not read. The
#' user is told once per session, since grouping can be a mistaken attempt
#' to stratify.
#' @noRd
prepare_frame <- function(frame) {
  if (dplyr::is_grouped_df(frame) || inherits(frame, "rowwise_df")) {
    inform_samplyr(
      c(
        "samplyr ignores the grouping of a grouped or rowwise frame.",
        "i" = "Grouping does not stratify a design. Declare strata with
               {.fn stratify_by}."
      ),
      class = "samplyr_message_frame_ungrouped",
      .frequency = "once",
      .frequency_id = "samplyr_frame_ungrouped"
    )
  }
  if (is_known_frame_class(frame)) {
    return(frame)
  }
  columns <- lapply(seq_along(frame), function(i) .subset2(frame, i))
  names(columns) <- names(frame)
  tibble::new_tibble(columns, nrow = .row_names_info(frame, 2L))
}

#' Frame classes whose subsetting samplyr relies on as it is
#' @noRd
is_known_frame_class <- function(frame) {
  cls <- class(frame)
  identical(cls, "data.frame") ||
    identical(cls, c("tbl_df", "tbl", "data.frame")) ||
    is_tbl_sample(frame)
}

#' Canonicalize any public frame input into one ordered collection
#'
#' @param frame A data frame, or a list of data frames.
#' @param arg The caller's argument name, for the message.
#' @return A list with `frames` (unnamed, ordered), `labels` (character, `""`
#'   where absent), `n_supplied`, and `input_was_list`. The last is a
#'   diagnostic only: it must never change acceptance or persisted schema,
#'   which is what made a singleton list write a different file.
#' @noRd
normalize_frame_input <- function(
  frame,
  arg = "frame",
  call = rlang::caller_env()
) {
  # Data frames are lists, so this test comes first.
  if (is.data.frame(frame)) {
    return(list(
      frames = list(prepare_frame(frame)),
      labels = "",
      n_supplied = 1L,
      input_was_list = FALSE
    ))
  }

  if (!is.list(frame)) {
    abort_samplyr(
      c(
        "{.arg {arg}} must be a data frame or a list of data frames.",
        "x" = "Got {.cls {class(frame)[[1]]}}."
      ),
      class = "samplyr_error_frame_not_data_frame",
      call = call
    )
  }

  if (length(frame) == 0L) {
    abort_samplyr(
      c(
        "{.arg {arg}} must contain at least one data frame.",
        "x" = "An empty list supplies no frame at all.",
        "i" = "Pass the frames the design samples from, one per stage, or a
               single shared hierarchy."
      ),
      class = "samplyr_error_frame_count",
      call = call
    )
  }

  labels <- names(frame) %||% rep("", length(frame))
  labels[is.na(labels)] <- ""
  for (i in seq_along(frame)) {
    if (!is.data.frame(frame[[i]])) {
      abort_samplyr(
        c(
          "{frame_token(i, labels[[i]])} must be a data frame.",
          "x" = "Got {.cls {class(frame[[i]])[[1]]}}.",
          "i" = "Frames are supplied positionally, in stage order."
        ),
        class = "samplyr_error_frame_not_data_frame",
        call = call
      )
    }
  }

  for (i in seq_along(frame)) {
    frame[[i]] <- prepare_frame(frame[[i]])
  }

  # Preserve collection names as diagnostic frame labels.
  list(
    frames = frame,
    labels = labels,
    n_supplied = length(frame),
    input_was_list = TRUE
  )
}

#' Apply the rules execute() enforces before it samples
#'
#' A preflight that accepts a frame that execution rejects is worse than no
#' preflight, so both call the same checks.
#'
#' @param allow_generated Passed through: a continuation frame has the
#'   generated columns of the stages already run.
#' @param allow_stripped `TRUE` where the caller is not starting a fresh
#'   execution, so a sample whose class was dropped cannot silently rerun
#'   stage 1.
#' @noRd
check_frames_executable <- function(
  frames,
  labels = NULL,
  allow_generated = FALSE,
  allow_stripped = TRUE,
  require_rows = TRUE,
  call = rlang::caller_env()
) {
  labels <- labels %||% rep("", length(frames))

  for (i in seq_along(frames)) {
    if (require_rows && nrow(frames[[i]]) == 0L) {
      abort_samplyr(
        "{sentence_frame_token(i, labels[[i]])} has 0 rows.",
        class = "samplyr_error_frame_empty",
        call = call
      )
    }
    if (!allow_stripped) {
      check_stripped_sample_frame(frames[[i]], i, labels[[i]], call = call)
    }
    validate_execute_frame_names(
      frames[[i]],
      index = i,
      label = labels[[i]],
      allow_generated = allow_generated ||
        is_tbl_sample(frames[[i]]),
      call = call
    )
  }

  invisible(NULL)
}

#' `frame_token()` at the start of a sentence
#' @noRd
sentence_frame_token <- function(frame_index, frame_label = NULL) {
  token <- frame_token(frame_index, frame_label)
  substr(token, 1L, 1L) <- "F"
  token
}

#' Stop with an error for a sample whose class was dropped, as the frame of
#' a new execution
#'
#' An operation that drops the class, such as `tidyr::uncount()`, can leave
#' both the sample attributes and every generated design column on a frame
#' that looks plain. Starting a design from it would run stage 1 again
#' without a message.
#' @noRd
check_stripped_sample_frame <- function(
  frame,
  index,
  label = "",
  call = rlang::caller_env()
) {
  if (!looks_like_stripped_tbl_sample(frame)) {
    return(invisible(NULL))
  }
  has_provenance <- is_sampling_design(attr(frame, "design")) &&
    !is_null(attr(frame, "stages_executed"))

  abort_samplyr(
    c(
      "{sentence_frame_token(index, label)} looks like a {.cls tbl_sample}
       whose class was dropped.",
      "x" = "Executing it from a {.cls sampling_design} would start a fresh
             execution at stage 1 and could silently produce incorrect
             weights.",
      "i" = "For operational multi-stage sampling, continue from the
             unmodified partial sample and pass this object only as the
             listing frame:
             {.code partial_sample |> execute(listing_frame)}.",
      if (has_provenance) {
        c(
          "i" = "For a genuinely new sampling phase, restore the previous
                 sample explicitly with {.fn as_tbl_sample} before using it
                 as the new design's frame."
        )
      },
      "i" = "Generated columns such as {.field .weight}, {.field .weight_k},
             {.field .fpc_k}, {.field .sample_id}, and {.field .stage} are
             evidence of an earlier execution."
    ),
    class = "samplyr_error_stripped_sample_frame",
    call = call
  )
}

#' How many frames a design or an executed sample can be serialized with
#'
#' Fingerprints record which frames a design was written against. A count the
#' design could not have been executed with, or one that contradicts the
#' receipt of an executed sample, describes a call that never happened.
#' Rejecting it when the file is written means that the contradictory file is
#' never created, rather than diagnosed when it is read.
#' @noRd
check_serialization_frame_count <- function(
  x,
  design,
  n_supplied,
  call = rlang::caller_env()
) {
  if (is_tbl_sample(x)) {
    record <- attr(x, "metadata")$frame_schedule
    recorded <- record$n_supplied
    if (is_null(recorded) || identical(as.integer(recorded), n_supplied)) {
      return(invisible(NULL))
    }
    abort_samplyr(
      c(
        "{.arg frame} must be the {recorded} frame{?s} this sample was
         executed with, not {n_supplied}.",
        "i" = "The fingerprints written here are what {.fn replay_design}
               verifies the replay frames against, so they have to describe
               the same call."
      ),
      class = c(
        "samplyr_error_serialize_frame_count",
        "samplyr_error_frame_count"
      ),
      call = call
    )
  }

  n_stages <- length(design$stages)
  if (n_supplied == 1L || n_supplied == n_stages) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "This design has {n_stages} stage{?s} and cannot be executed with
       {n_supplied} frames.",
      "i" = "Supply one shared hierarchy, or one frame per stage
             ({n_stages})."
    ),
    class = c(
      "samplyr_error_serialize_frame_count",
      "samplyr_error_frame_count"
    ),
    call = call
  )
}

#' Validate names before execute() adds sampling columns
#' @noRd
validate_execute_frame_names <- function(
  frame,
  index,
  label = "",
  allow_generated = FALSE,
  call = rlang::caller_env()
) {
  token <- sentence_frame_token(index, label)
  nms <- names(frame)
  if (anyDuplicated(nms) > 0L) {
    duplicated_names <- unique(nms[
      duplicated(nms) | duplicated(nms, fromLast = TRUE)
    ])
    abort_samplyr(
      c(
        "{token} must have unique column names.",
        "x" = "Duplicated names: {.field {duplicated_names}}"
      ),
      class = "samplyr_error_frame_duplicate_names",
      call = call
    )
  }

  if (allow_generated) {
    return(invisible(NULL))
  }

  reserved <- samplyr_reserved_names(nms)
  if (length(reserved) > 0L) {
    abort_samplyr(
      c(
        "{token} uses column names reserved by {.pkg samplyr}.",
        "x" = "Reserved names: {.field {reserved}}",
        "i" = "Rename these input columns before calling {.fn execute}."
      ),
      class = "samplyr_error_frame_reserved_names",
      call = call
    )
  }

  invisible(NULL)
}
