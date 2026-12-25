## Design files

# The disk format is a versioned JSON envelope.
# Scalar, named vector, and data frame values become JSON values, objects,
# and row arrays. Control terms use declarative JSON and never contain R code.
# One frame has `frame.fingerprint`. Multiple frames have ordered
# `frame.fingerprints` plus `execution.frames` for stage mapping.

design_format_id <- "samplyr/design"
# Every file declares the current version. Earlier versions were never released.
design_format_version <- 6L
method_vocabulary_id <- "samplyr/common-sampling-method"
method_vocabulary_version <- 3L

# Collections use a distinct format to prevent single-design replay.
# Each component adds its name and membership column to a full design document.
frame_stack_format_id <- "samplyr/frame-stack"
frame_stack_format_version <- 1L

# Shared-weight files store the source and declarative transformation only.
shared_sample_format_id <- "samplyr/shared-sample"
shared_sample_format_version <- 1L
# The file records the call, not the row keys of the record, so its version
# is separate from that of the in-memory record.
shared_sample_transformation_version <- 1L

#' Write a sampling design to a file
#'
#' @description
#' `write_design()` writes a sampling design, or the design of an executed
#' sample, to a JSON file in the samplyr format. `read_design()` reads it
#' back as a `sampling_design` that executes as the original does.
#'
#' The file is versioned JSON that can be compared in version control. It
#' contains the complete design: stages, stratification, clustering and
#' the arguments of [draw()], including vectors and data frames of values
#' by stratum. It does not contain the frame. The register of primary units
#' of a certainty plan from svyplan, with identifiers, strata, sizes and
#' certainty flags, is part of the design and is written with it. JSON reads
#' numbers back as doubles, which represent every integer from -2^53 to 2^53
#' exactly, so a register with 64-bit integer identifiers (bit64) is written
#' only within that range. Outside it, `write_design()` stops with an error.
#' Give such identifiers as character values, or keep the design with
#' [saveRDS()], which keeps their type.
#'
#' A file written from an executed sample contains its receipt, which does
#' not contain the frame: a replay requires the frame again. The receipt
#' can contain identifiers of units and values taken from the frame. Its
#' frame digest contains the stratum labels of the pools, the identifiers
#' of the selected units, and the first-order values of the units or their
#' quantiles, and the receipt of a finalized reserve contains the fieldwork
#' codes. Treat such a file as confidential.
#'
#' @details
#' # Lifecycle
#'
#' The serialization functions and the samplyr file format are
#' experimental. They are not a standard for exchange between tools, and
#' the structure can change. `vignette("serialization")` describes the
#' content of a file and the replay workflow.
#'
#' # Frame information
#'
#' A design file does not depend on a frame. Every file records the columns
#' that each stage uses (stratification, clustering, `mos`, `prn`, `aux`,
#' `bounds`, `spread` and control variables), so a frame can be checked with
#' [validate_frame()] before execution. With `frame`, the file also records
#' a fingerprint of the frame: its dimensions and column types in the
#' `frame` block, and the R source label, the R classes and a hash of the
#' content in `tools.samplyr`.
#'
#' # Execution receipts
#'
#' When `x` is a `tbl_sample`, the file also contains an execution receipt:
#' every argument of [execute()] that affects the result (`seed`, the
#' stages executed, `panels`, `reps` and the seed of each replicate), the
#' random number generator, the package versions, the number of selected
#' units, the time of execution, and the frames read at each stage. A
#' receipt without the frames by stage is read as one call with one frame.
#' With the same frame, compatible package versions and the recorded custom
#' methods, [replay_design()] reproduces the sample. The selected rows are
#' not stored. Use a data format, such as CSV or Parquet, for them.
#'
#' A sample built by several calls of [execute()], such as a continuation
#' of stages, a new phase drawn from an earlier sample, or an occasion
#' returned from a master with panels, is marked `chained`. Its receipt
#' records every earlier call in `earlier_calls`: the seed, the stages, the
#' frames by stage, the arguments for panels and replicates, the random
#' number generator, the relation to the call before it, and, for a call
#' followed by a new phase, its design.
#'
#' A sample of a [rotation_program()] occasion is activated by the schedule
#' of the program, which no receipt contains. Its `occasion` therefore
#' records the selection, its entry period, the period and subround of the
#' program, the number of subrounds per period, and the visit of each active
#' panel. The sample and any phase drawn from it are replayed from the frame
#' of the selection alone.
#'
#' One replicate kept from a stack with `filter(.replicate == r)` is
#' recorded as `replicate`, with the `reps` of the stack, on the call whose
#' result was filtered. [replay_design()] replays the stack, keeps that
#' replicate, then replays a finalized reserve or a later call.
#'
#' A sample whose rows or design columns were modified after execution is
#' marked `modified`, and its receipt describes the original execution. A
#' new phase drawn from a modified sample is recorded from that phase on,
#' with the modified sample as its frame. Two chains cannot be recorded: a
#' continuation of a modified sample, because the replay of the earlier
#' call returns the sample before the modification, and a continuation
#' made by a version of samplyr that did not keep the seed of its parent.
#' For these, `write_design()` gives a warning with the steps of
#' [replay_design()] to follow.
#'
#' # File size
#'
#' The receipt contains the frame digest of the sample, which [execute()]
#' records by default (`frame_digest = "summary"`), with one entry per unit
#' of the frame at a cluster stage. The file grows with the frame, by about
#' 120 bytes per unit written compactly and twice that with `pretty = TRUE`.
#' A path that ends in `.gz` writes the file compressed, which makes it much
#' smaller, and [read_design()] reads it directly. A sample executed with
#' `frame_digest = "none"` gives a file of a few kilobytes, without the
#' digest used by [frame_summary()] and [replay_design()].
#'
#' # Control expressions
#'
#' The expressions of `draw(control = )` are stored as declarative JSON
#' terms (`"ascending"`, `"descending"` or `"serpentine"`, with their
#' variables), not as R code. Bare column names, `desc()` written without
#' its package, and [serp()] can be stored, and `write_design()` stops with
#' an error on any other expression.
#'
#' # Collections and shared weights
#'
#' A `frame_stack` from [stack_frames()] is written as
#' `samplyr/frame-stack`. Each component is a complete `samplyr/design`
#' document with its name and membership column, and the file also records
#' the key of the collection and the overlaps declared with
#' [declared_overlaps()]. [read_design()] returns the designs and receipts
#' of the components, not the collection, which requires the registers.
#'
#' A sample with weights shared by [share_weights()] is written as
#' `samplyr/shared-sample`. It records the source sample, the arguments of
#' the transformation and two integrity records. The links and the target
#' register are given again to [replay_design()], as a frame is.
#'
#' Frames, target registers and link tables are never written. An object
#' that requires them is rejected rather than written in part: a collection
#' with overlaps from [exante_overlaps()], which are values by unit, and a
#' collection with a component whose weights are shared, which has no place
#' for a link table. Write the sample alone, or the collection without
#' them, and rebuild the object after reading. [saveRDS()] keeps any of
#' these objects complete.
#'
#' # Document validation
#'
#' [read_design()] and `write_design()` check the document before the
#' object is built or the file is written, with R checks generated from the
#' same source as the JSON Schemas of the package. Unknown executable
#' fields, duplicate JSON keys, malformed structures and contradictory
#' method descriptors are rejected, and so is a nonempty
#' `required_extensions` array at any level, because no executable
#' extension is supported. The reader accepts version 6 of the design
#' format and version 1 of the frame-stack and shared-sample formats. An
#' optional `execution.frame_digest` has its own version check, and a
#' digest of an unknown version is dropped with a warning. The checks that
#' require a frame run in [validate_frame()] and [execute()]. Validation
#' errors name [read_design()], even when it is called inside
#' `replay_design(read_design(path), frame)`.
#'
#' The `design`, `frame` and `execution` blocks are declarative JSON, with
#' version 3 of the method vocabulary. Its descriptors are not a finalized
#' external vocabulary of methods. The `tools.samplyr` block contains what
#' R requires to rebuild and replay the object: the exact method names, the
#' R classes, the hash of the frame and the execution environment. Unknown
#' namespaces in the top-level `annotations` and `tools` objects are kept
#' when a file is written again, and do not change the selection.
#' `system.file("schema", "README.md", package = "samplyr")` gives the
#' schemas and the notes on compatibility.
#'
#' @param x A `sampling_design`, a `tbl_sample`, whose design is written with
#'   an execution receipt, a `frame_stack`, or a sample with shared weights.
#' @param path The path of the file, usually with a `.json` extension. A
#'   path that ends in `.gz`, such as `design.json.gz`, is written with gzip
#'   compression.
#' @param frame Optional. The frame, whose fingerprint (name, dimensions,
#'   column types and a hash of the content) is recorded so that it can be
#'   checked later. A data frame is the frame of the design. A list of data
#'   frames gives the stage registers in the order [execute()] received
#'   them, each with its own fingerprint. A list of one data frame is one
#'   frame, as described in [frame_input_grammar]. The number of frames must
#'   be one with which the design can be executed, and for an executed
#'   sample, the number its receipt records. For a sample built by several
#'   calls, give one element per call that read frames, the first call and
#'   each continuation, in call order: the frame of that call, or the list
#'   of its registers. One data frame stands for all of them when every call
#'   read that frame. For a `frame_stack`, give a list named by component,
#'   with the frame of each component, matched by name. For a sample with
#'   shared weights, give the register of the source sample.
#'   `vignette("serialization")` gives what the hash covers.
#' @param ... These dots are for future extensions and must be empty.
#'   `pretty` follows `...`, so it is matched by exact name.
#' @param pretty Whether to indent the JSON. Defaults to `TRUE` for files
#'   and `FALSE` for [design_json()].
#'
#' @return `write_design()` returns `x` invisibly. `read_design()` returns a
#'   `sampling_design`, a `frame_stack_design` for a collection file, or a
#'   `shared_sample_design` for a file of a sample with shared weights. The
#'   frame information and the execution receipt of the file are the
#'   `"frame_info"` and `"execution"` attributes.
#'
#' @examples
#' design <- sampling_design(title = "Household Survey") |>
#'   stratify_by(region, alloc = "proportional") |>
#'   draw(n = 200, method = "systematic", control = c(province, ea_id))
#'
#' path <- tempfile(fileext = ".json")
#' write_design(design, path, frame = bfa_eas)
#'
#' restored <- read_design(path)
#' restored
#'
#' ## The restored design selects the same units
#' s1 <- execute(design, bfa_eas, seed = 42)
#' s2 <- execute(restored, bfa_eas, seed = 42)
#' identical(s1$ea_id, s2$ea_id)
#'
#' ## A file written from a sample contains an execution receipt
#' write_design(s1, path, frame = bfa_eas)
#' attr(read_design(path), "execution")$seed
#'
#' ## The replay of the receipt reproduces the sample
#' s3 <- replay_design(read_design(path), bfa_eas)
#' identical(s3$ea_id, s1$ea_id)
#'
#' unlink(path)
#'
#' @seealso [replay_design()] for reproducing a sample from its receipt,
#'   [design_json()] for in-memory JSON, [validate_frame()] for
#'   checking a frame against a design, [get_design()] for extracting the
#'   design from a sample.
#' @family serialization
#' @export
write_design <- function(x, path, frame = NULL, ..., pretty = TRUE) {
  check_keyword_args(enquos(...), "pretty")
  if (!is_character(path) || length(path) != 1 || is.na(path)) {
    abort_samplyr(
      "{.arg path} must be a single file path",
      class = "samplyr_error_serialize_argument"
    )
  }
  frame_label <- frame_label_for(enquo(frame), frame)
  json <- build_design_json(
    x,
    frame = frame,
    frame_label = frame_label,
    pretty = pretty,
    fn_name = "write_design"
  )
  if (grepl("\\.gz$", path, ignore.case = TRUE)) {
    con <- gzfile(path, "w")
    on.exit(close(con), add = TRUE)
    writeLines(json, con, useBytes = TRUE)
  } else {
    writeLines(json, path, useBytes = TRUE)
  }
  invisible(x)
}

#' Convert a sampling design to JSON
#'
#' Renders a design (or the design stored in a `tbl_sample`) as a JSON
#' string in the same format written by [write_design()]. Useful for
#' storing designs in databases or sending them over APIs. [read_design()]
#' accepts the resulting string as well as file paths.
#'
#' @inheritParams write_design
#'
#' @return A JSON string (class `json`).
#'
#' @examples
#' design <- sampling_design() |>
#'   stratify_by(region) |>
#'   draw(n = 100)
#'
#' json <- design_json(design, pretty = TRUE)
#' json
#'
#' # read_design() accepts the JSON string directly
#' restored <- read_design(json)
#' identical(
#'   execute(restored, bfa_eas, seed = 7)$ea_id,
#'   execute(design, bfa_eas, seed = 7)$ea_id
#' )
#' @seealso [write_design()], [read_design()]
#' @family serialization
#' @export
design_json <- function(x, frame = NULL, ..., pretty = FALSE) {
  check_keyword_args(enquos(...), "pretty")
  frame_label <- frame_label_for(enquo(frame), frame)
  build_design_json(
    x,
    frame = frame,
    frame_label = frame_label,
    pretty = pretty,
    fn_name = "design_json"
  )
}

#' @param file The path of a local file, plain or compressed with gzip, or
#'   a JSON string returned by [design_json()]. `read_design()` does not read
#'   a URL. Download the file first and read the local copy.
#' @rdname write_design
#' @export
read_design <- function(file) {
  if (!is_character(file) || length(file) != 1) {
    abort_samplyr(
      "{.arg file} must be a single file path or JSON string",
      class = "samplyr_error_serialize_argument"
    )
  }
  # Never let design reading fetch URL-shaped input.
  if (!grepl("^[[:space:]]*[{[]", file)) {
    if (grepl("^[A-Za-z][A-Za-z0-9+.-]+://", file)) {
      abort_samplyr(
        c(
          "{.arg file} must be a local file path or a JSON string, not a URL.",
          "i" = "Download the file first and read the local copy."
        ),
        class = "samplyr_error_serialize_argument"
      )
    }
    if (!file.exists(file)) {
      abort_samplyr(
        "{.arg file} is not valid JSON or a path to an existing file.",
        class = "samplyr_error_design_file_malformed"
      )
    }
  }
  json <- if (grepl("^[[:space:]]*[{[]", file)) {
    file
  } else {
    paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  call <- current_env()
  payload <- tryCatch(
    jsonlite::fromJSON(json, simplifyVector = FALSE),
    error = function(cnd) {
      abort_samplyr(
        "{.arg file} is not valid JSON or a readable file.",
        parent = cnd,
        class = "samplyr_error_design_file_malformed",
        call = call
      )
    }
  )
  validate_design_document(payload)
  if (identical(payload$format, frame_stack_format_id)) {
    decode_frame_stack_payload(payload)
  } else if (identical(payload$format, shared_sample_format_id)) {
    decode_shared_sample_payload(payload)
  } else {
    decode_design_payload(payload)
  }
}

#' Verify that registered methods a design names are present and have the
#' metadata recorded in the design.
#'
#' A design names its custom method by string, so the registry at run time,
#' not the design, determines what that string resolves to. Both functions
#' that execute a design must check it.
#'
#' `strict = TRUE` is [replay_design()], which reproduces one specific
#' sample, so every recorded field must agree. `strict = FALSE` is
#' [execute()], which draws a new sample. There the four contract fields
#' must still agree, because they define the interpretation of the sample:
#' `variance_family` alone determines the variance at export, and the
#' recorded value is the one in the result. A changed implementation under
#' an unchanged contract gives a warning only, since the design is unchanged
#' and the method may have been registered again on purpose.
#' @noRd
check_custom_methods_match_record <- function(
  design,
  strict = TRUE,
  call = caller_env()
) {
  specs <- lapply(design$stages, function(stage) stage$draw_spec)
  specs <- Filter(function(spec) !is_null(spec$method_type), specs)
  if (length(specs) == 0) {
    return(invisible(design))
  }

  for (spec in specs) {
    native_name <- sondage_method_name(spec$method)
    if (!sondage::is_registered_method(native_name)) {
      abort_samplyr(
        c(
          "Cannot {if (strict) 'replay' else 'execute'} the unregistered
           custom method {.val {spec$method}}.",
          "i" = "Register the same implementation with
                 {.fn sondage::register_method} first."
        ),
        class = "samplyr_error_replay_method_unregistered",
        call = call
      )
    }

    current <- custom_method_spec(spec$method)
    # Fingerprint registered formals and bodies for replay safety.
    current$implementation <- method_implementation_hash(current)
    recorded <- list(
      type = canonical_method_type(spec$method_type),
      fixed_size = spec$method_fixed,
      variance_family = spec$method_variance,
      probabilities = spec$method_probabilities,
      implementation = spec$method_implementation,
      supports_strata = spec$method_supports_strata
    )
    fields <- names(recorded)[!vapply(recorded, is_null, logical(1))]
    agrees <- vapply(
      fields,
      function(field) identical(recorded[[field]], current[[field]]),
      logical(1)
    )
    differing <- fields[!agrees]
    if (length(differing) == 0) {
      next
    }

    # Under `strict` every field is fatal, so the split costs nothing there.
    fatal <- if (strict) differing else setdiff(differing, "implementation")
    if (length(fatal) > 0) {
      abort_samplyr(
        c(
          "Registered method {.val {spec$method}} differs from the
           method recorded in the design file
           ({.field {fatal}} disagree{?s/}).",
          "i" = "Re-register the original implementation before
                 {if (strict) 'replaying' else 'executing'}."
        ),
        class = "samplyr_error_replay_method_mismatch",
        call = call
      )
    }

    warn_samplyr(
      c(
        "The registered method {.val {spec$method}} has a different
         implementation from the one recorded in the design.",
        "i" = "The declared properties agree, so the sample is drawn with
               the implementation registered now.",
        "i" = "Re-register the recorded implementation to reproduce the
               design as written, or {.fn draw} it again to record this one."
      ),
      class = "samplyr_warning_method_implementation_drift"
    )
  }
  invisible(design)
}

#' Evaluate replay under its recorded RNG configuration, restoring the
#' caller's RNG kind and state afterwards.
#' @noRd
with_replay_rng <- function(rng, code, call = caller_env()) {
  if (is_null(rng)) {
    return(force(code))
  }

  kind <- decode_chr(rng$kind)
  normal_kind <- decode_chr(rng$normal_kind)
  sample_kind <- decode_chr(rng$sample_kind)
  if (
    length(kind) != 1 || length(normal_kind) != 1 || length(sample_kind) != 1
  ) {
    abort_samplyr(
      "The execution receipt contains an invalid RNG configuration.",
      class = "samplyr_error_replay_rng",
      call = call
    )
  }

  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  if (had_seed) {
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  }
  on.exit(
    {
      do.call(
        RNGkind,
        list(
          kind = old_kind[[1]],
          normal.kind = old_kind[[2]],
          sample.kind = old_kind[[3]]
        )
      )
      if (had_seed) {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    },
    add = TRUE
  )

  tryCatch(
    do.call(
      RNGkind,
      list(
        kind = kind,
        normal.kind = normal_kind,
        sample.kind = sample_kind
      )
    ),
    error = function(cnd) {
      abort_samplyr(
        "Cannot restore the RNG configuration recorded for this execution.",
        parent = cnd,
        class = "samplyr_error_replay_rng",
        call = call
      )
    }
  )
  force(code)
}

## Encoding

#' @noRd
build_design_json <- function(
  x,
  frame,
  frame_label,
  pretty,
  fn_name,
  call = caller_env()
) {
  payload <- if (is_shared_sample_design(x) || is_frame_stack_design(x)) {
    restored_document_payload(x, frame, frame_label, fn_name, call)
  } else if (is_shared_weight_sample(x)) {
    shared_sample_payload(
      x,
      frame = frame,
      frame_label = frame_label,
      fn_name = fn_name,
      call = call
    )
  } else if (is_frame_stack(x)) {
    frame_stack_payload(
      x,
      frame = frame,
      frame_label = frame_label,
      fn_name = fn_name,
      call = call
    )
  } else {
    design_payload(
      x,
      frame = frame,
      frame_label = frame_label,
      fn_name = fn_name,
      call = call
    )
  }
  json <- json_shortest_numbers(jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    dataframe = "rows",
    digits = I(17),
    na = "null",
    null = "null",
    pretty = pretty
  ))
  validate_design_document(
    jsonlite::fromJSON(json, simplifyVector = FALSE),
    call = call
  )
  json
}

#' @noRd
is_shared_weight_sample <- function(x) {
  is_tbl_sample(x) && identical(sample_weight_contract(x), "shared")
}

#' Encode a shared-weight sample as its source and its transformation
#'
#' The file records the selection the links start from, and the arguments
#' passed to `share_weights()`. It does not record the links, the target
#' register, or the transformed rows. Those are supplied again at replay, as
#' a frame is, so no unit-level data and no linkage is written.
#'
#' Two integrity records are written with it, and replay is checked against
#' them. They have three fields each and use only data the record already
#' contains, so the file needs no fingerprint of the link table. With a wrong
#' `links` or `targets`, the result does not match.
#' @noRd
shared_sample_payload <- function(
  x,
  frame = NULL,
  frame_label = NULL,
  fn_name,
  call = caller_env()
) {
  record <- attr(x, "metadata")$weight_share
  check_weight_share_record_writable(record, fn_name, call = call)

  list(
    format = shared_sample_format_id,
    format_version = shared_sample_format_version,
    transformation = encode_weight_share_call(record),
    # Encode the source as an ordinary sample.
    source = design_payload(
      record$source_sample,
      frame = frame,
      frame_label = frame_label,
      fn_name = fn_name,
      call = call
    )
  )
}

#' Stop with an error for a transformation this version cannot write
#'
#' As for the panel assignment record, a record that names an algorithm or a
#' schema version unknown to this version of samplyr is rejected rather than
#' written under the current one, because the file would then describe a
#' transformation that was never performed.
#' @noRd
check_weight_share_record_writable <- function(
  record,
  fn_name,
  call = caller_env()
) {
  if (
    !identical(record$algorithm, weight_share_record_algorithm) ||
      !identical(record$version, supported_weight_share_record_versions)
  ) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} cannot write this transformation record.",
        "x" = "It states algorithm {.val {record$algorithm}} at version
               {.val {record$version}}, and this version of samplyr writes
               {.val {weight_share_record_algorithm}} at version
               {.val {supported_weight_share_record_versions}}.",
        "i" = "{.fn saveRDS} keeps the complete object."
      ),
      class = "samplyr_error_serialize_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' @noRd
encode_weight_share_call <- function(record) {
  spec <- record$call
  list(
    algorithm = record$algorithm,
    version = shared_sample_transformation_version,
    # JSON objects preserve named join pairs.
    by = as.list(spec$by),
    to = as.list(spec$to),
    within = list(mode = spec$within$mode, col = spec$within$col),
    multiplicity = list(
      mode = spec$multiplicity$mode,
      scale = spec$multiplicity$scale,
      col = spec$multiplicity$col,
      total_col = spec$multiplicity$total_col
    ),
    target_scope = spec$target_scope,
    source_integrity = integrity_for_file(record$source_integrity),
    result_integrity = integrity_for_file(record$result_integrity)
  )
}

#' Encode a frame collection as one document
#'
#' The envelope has what makes the components a collection: the shared
#' `key`, and per component its name and membership column. The rest is the
#' design document of each component, built by the same encoder as a single
#' sample, so the two stay consistent.
#'
#' `frame` is a list keyed by component name. It has one frame per component
#' rather than one for the collection, because the components are separate
#' selections and generally have separate registers. Frames are
#' fingerprinted, never written, exactly as for a single design.
#' @noRd
frame_stack_payload <- function(
  x,
  frame = NULL,
  frame_label = NULL,
  fn_name,
  call = caller_env()
) {
  # Gate the collection before encoding components.
  check_overlap_spec_portable(attr(x, "overlaps"), fn_name, call = call)
  names_x <- names(x)
  membership <- attr(x, "membership")
  frames <- frame_stack_component_frames(frame, names_x, fn_name, call = call)

  components <- lapply(seq_along(x), function(i) {
    nm <- names_x[[i]]
    # design_payload() applies the component weight gate.
    component <- design_payload(
      x[[i]],
      frame = frames[[nm]],
      frame_label = if (is_null(frames[[nm]])) NULL else nm,
      fn_name = fn_name,
      call = call
    )
    # Put component identity before its design payload.
    c(list(name = nm, membership = unname(membership[[nm]])), component)
  })

  payload <- list(
    format = frame_stack_format_id,
    format_version = frame_stack_format_version,
    key = attr(x, "key"),
    components = components
  )
  payload$overlaps <- encode_overlap_spec(attr(x, "overlaps"))
  payload
}

#' Encode a declared overlap specification, and reject a resolved one
#'
#' A declared specification names one column per frame and states its scale.
#' That is the entire specification, and the estimator reads it.
#'
#' A specification built from `exante_overlaps()` is resolved when the
#' collection is formed, and the collection then has one matrix per frame,
#' with the inclusion probability or expected hits of each selected unit.
#' That is microdata, which this format never writes.
#'
#' The branch tests `cols`, not the class. A resolved record is a bare list
#' without a class, so `is_exante_overlap_spec()` is FALSE for it, and a
#' class test would fall through to the declared branch and write
#' `cols: null`, which drops the matrices. `print.frame_stack()`
#' distinguishes the two the same way. The error prevents the loss of the
#' specification: the collection would read back as complete and be
#' exported under a different estimator, which gives a different total
#' rather than an error.
#' @noRd
encode_overlap_spec <- function(overlaps) {
  if (is_null(overlaps)) {
    return(NULL)
  }
  list(
    scale = overlaps$scale,
    # Names preserve frame mapping without object order.
    cols = as.list(overlaps$cols)
  )
}

#' @noRd
check_overlap_spec_portable <- function(
  overlaps,
  fn_name,
  call = caller_env()
) {
  if (is_null(overlaps)) {
    return(invisible(NULL))
  }
  if (is_resolved_overlaps(overlaps)) {
    abort_samplyr(
      c(
        "{.fn {fn_name}} is not defined for a collection whose overlaps come
         from {.fn exante_overlaps}.",
        "x" = "They are resolved when the collection is formed, into one
               inclusion probability or expected number of hits per selected
               unit. These are values by unit, which the
               format does not write, and the call that produced them is not
               recorded.",
        "i" = "Rebuild the collection without them, and pass
               {.fn exante_overlaps} to {.fn stack_frames} again after reading.
               Its registers are the frames from which the components are
               replayed.",
        "i" = "Overlaps from {.fn declared_overlaps} name columns of the
               components, and are written with the collection."
      ),
      class = "samplyr_error_serialize_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

#' The frame supplied for each component, checked against the collection
#'
#' A collection's components are separate selections, so one data frame for
#' all of them describes a call that never happened. Names rather than
#' position: a list in the wrong order would fingerprint each component
#' against another's register and report a mismatch naming the wrong frame.
#' @noRd
frame_stack_component_frames <- function(
  frame,
  names_x,
  fn_name,
  required = FALSE,
  call = caller_env()
) {
  if (is_null(frame)) {
    # Frames are optional for saving and required for replay.
    if (!required) {
      return(setNames(vector("list", length(names_x)), names_x))
    }
  }
  if (!is.list(frame) || is.data.frame(frame)) {
    abort_samplyr(
      c(
        "{.arg frame} must be a named list with one entry per component.",
        "x" = "A {.cls frame_stack} has one register per component, so a
               single frame cannot describe it.",
        "i" = "Write it as {.code frame = list({paste(names_x,
               collapse = ' = , ')} = )}."
      ),
      class = "samplyr_error_serialize_frame_stack_frame",
      call = call
    )
  }
  supplied <- names(frame) %||% rep("", length(frame))
  missing <- setdiff(names_x, supplied)
  extra <- setdiff(supplied, names_x)
  if (length(missing) > 0 || length(extra) > 0) {
    abort_samplyr(
      c(
        "{.arg frame} must name every component of the collection, and only
         those.",
        if (length(missing) > 0) {
          c("x" = "No frame for {.val {missing}}.")
        },
        if (length(extra) > 0) {
          c(
            "x" = "{.val {extra}} {?is/are} not {?a component/components} of
                   this collection."
          )
        }
      ),
      class = "samplyr_error_serialize_frame_stack_frame",
      call = call
    )
  }
  frame[names_x]
}

#' @param fn_name The public function this was reached through. It is
#'   required rather than defaulted, so each new entry point passes its name.
#'   The errors below name it, and a message naming a function the user did
#'   not call is worse than the missing-argument error.
#' @noRd
design_payload <- function(
  x,
  frame = NULL,
  frame_label = NULL,
  fn_name,
  call = caller_env()
) {
  execution <- NULL
  execution_environment <- NULL
  if (is_tbl_sample(x)) {
    # Reject transformed samples before receipt encoding.
    check_weight_contract_serialize(x, fn_name, call = call)
    execution <- encode_execution(x, call = call)
    execution_environment <- occasion_draw_final_call(
      x
    )$execution_environment %||%
      attr(x, "metadata")$execution_environment
    if (is_null(execution$seed) && !identical(execution$random_stream, FALSE)) {
      warn_samplyr(
        c(
          "{.arg x} was executed without a seed.",
          "i" = "The execution receipt cannot reproduce the sample. For a
               receipt that does, execute the design again with {.arg seed}."
        ),
        class = "samplyr_warning_receipt_no_seed"
      )
    }
    if (isTRUE(execution$chained) && !is_null(execution[["earlier_calls"]])) {
      unseeded <- vapply(
        execution[["earlier_calls"]],
        function(entry) {
          !identical(entry$transition, "occasion") &&
            is_null(entry$seed) &&
            !identical(entry$random_stream, FALSE)
        },
        logical(1)
      )
      if (any(unseeded)) {
        warn_samplyr(
          c(
            "An earlier call of {.fn execute} that produced {.arg x} had no
           seed.",
            "i" = "The execution receipt cannot reproduce the sample. For a
                 receipt that does, execute that call and the later calls
                 again with {.arg seed}."
          ),
          class = "samplyr_warning_receipt_no_seed"
        )
      }
    } else if (isTRUE(execution$chained)) {
      recipe <- chained_replay_recipe(
        execution$seed,
        frame_record_or_default(
          attr(x, "metadata")$frame_schedule,
          get_stages_executed(x)
        )$stages,
        execution_environment$rng,
        modified = isTRUE(execution$earlier_modified)
      )
      warn_samplyr(
        c(
          "{.arg x} was produced by several calls of {.fn execute}, a
           continuation of stages or several phases.",
          "i" = "The receipt cannot record this chain, so {.fn replay_design}
                 alone cannot reproduce the sample. Follow these steps.",
          recipe$bullets
        ),
        class = "samplyr_warning_receipt_chained",
        seed = recipe$seed,
        stages = recipe$stages
      )
    }
    if (isTRUE(execution$modified)) {
      warn_samplyr(
        c(
          "{.arg x} was modified after execution, in its rows or design
         columns.",
          "i" = "The receipt describes the original execution, and
               {.fn replay_design} reproduces the original sample, not this
               object."
        ),
        class = "samplyr_warning_modified_sample"
      )
    }
    design <- get_design(x)
    if (is_null(design)) {
      abort_samplyr(
        "{.arg x} has no stored design.",
        call = call,
        class = "samplyr_error_tbl_sample_missing_attributes"
      )
    }
  } else if (is_sampling_design(x)) {
    design <- x
    execution <- attr(x, "execution")
    if (!is_null(execution$frames$n_supplied)) {
      execution$frames <- encode_frame_schedule(execution$frames)
    }
    execution_environment <- attr(
      x,
      "design_tools"
    )$samplyr$execution$environment
  } else {
    abort_samplyr(
      "{.arg x} must be a {.cls sampling_design} or a {.cls tbl_sample}",
      call = call,
      class = "samplyr_error_design_expected"
    )
  }
  validate_sampling_design(design, call = call)
  check_controls_serializable(design, call = call)

  # Reject frame counts inconsistent with the design or receipt.
  if (!is_null(frame) && !is_null(execution[["earlier_calls"]])) {
    flat <- flatten_chain_frames(
      frame,
      chain_frame_counts(encoded_chain_calls(execution)),
      labels = frame_label,
      class = c(
        "samplyr_error_serialize_frame_count",
        "samplyr_error_frame_count"
      ),
      call = call
    )
    frame <- flat$frames
    frame_label <- flat$labels
    check_start_frames(frame, encoded_chain_calls(execution), call = call)
  } else if (!is_null(frame)) {
    supplied <- normalize_frame_input(frame, call = call)
    if (is_tbl_sample(x) && !isTRUE(execution$chained)) {
      check_start_frames(supplied$frames, call = call)
    }
    check_serialization_frame_count(
      x,
      design,
      supplied$n_supplied,
      call = call
    )
  }
  if (
    is_tbl_sample(x) &&
      is_null(frame) &&
      is_null(recorded_fingerprints(attr(design, "portable_frame_info")))
  ) {
    warn_samplyr(
      c(
        "{.arg x} is written without a frame fingerprint.",
        "i" = "The receipt can be replayed, but {.fn replay_design} cannot
             check that the frame given is the frame of the execution.",
        "i" = "To check the frame at replay, give {.arg frame} to
             {.fn {fn_name}}."
      ),
      class = "samplyr_warning_no_fingerprint"
    )
  }

  payload <- list(
    format = design_format_id,
    format_version = design_format_version,
    schema = list(
      method_vocabulary = list(
        id = method_vocabulary_id,
        version = method_vocabulary_version
      )
    ),
    design = encode_design(design)
  )
  payload$annotations <- attr(design, "design_annotations")
  payload$frame <- encode_frame_info(design, frame, frame_label)
  payload$execution <- execution
  payload$format_version <- design_format_version
  payload$tools <- attr(design, "design_tools") %||% list()
  payload$tools$samplyr <- encode_samplyr_metadata(
    design,
    frame,
    frame_label,
    execution_environment
  )
  payload
}

## Sampling method vocabulary

# Common identifiers retain distinctions missing from the broader DDI terms.

#' @noRd
encode_method <- function(spec) {
  entry <- sampling_method_dictionary()[[spec$method]]
  if (is_null(entry)) {
    entry <- list(
      id = "tool_specific",
      family = switch(
        canonical_method_type(spec$method_type) %||% "",
        balanced_wor = "balanced",
        wr = "probability_proportional_to_size",
        wor = "probability_proportional_to_size",
        "tool_specific"
      ),
      algorithm = "tool_specific",
      replacement = switch(
        canonical_method_type(spec$method_type) %||% "",
        wr = "with_replacement",
        balanced_wor = "without_replacement",
        wor = "without_replacement",
        "tool_specific"
      ),
      sample_size = if (is_null(spec$method_fixed)) {
        "tool_specific"
      } else if (isTRUE(spec$method_fixed)) {
        "fixed"
      } else {
        "random"
      },
      probability_type = "tool_specific",
      ddi = list(
        code = "Probability",
        uri = paste0(
          "http://rdf-vocabulary.ddialliance.org/cv/",
          "SamplingProcedure/1.1.4/0d2765b"
        )
      )
    )
  }
  list(
    id = entry$id,
    family = entry$family,
    algorithm = entry$algorithm,
    replacement = entry$replacement,
    sample_size = entry$sample_size,
    probability_type = entry$probability_type,
    probability_quantity = entry$probability_quantity %||%
      if (identical(spec$method_type, "wr")) {
        "expected_hits"
      } else {
        "inclusion_probability"
      },
    probability_quality = entry$probability_quality %||%
      spec$method_probabilities %||%
      "unknown",
    standards = list(list(
      vocabulary = "DDI SamplingProcedure",
      version = "1.1.4",
      code = entry$ddi$code,
      uri = entry$ddi$uri
    ))
  )
}

#' @noRd
encode_design <- function(design) {
  out <- list()
  if (!is_null(design$title)) {
    out$title <- design$title
  }
  out$stages <- lapply(design$stages, encode_stage)
  out
}

#' @noRd
encode_stage <- function(stage) {
  out <- list()
  if (!is_null(stage$label)) {
    out$label <- stage$label
  }

  if (!is_null(stage$strata)) {
    strata <- list(vars = I(stage$strata$vars))
    strata$alloc <- stage$strata$alloc
    strata$variance <- encode_value(stage$strata[["variance"]])
    strata$cost <- encode_value(stage$strata$cost)
    strata$cv <- encode_value(stage$strata$cv)
    strata$importance <- encode_value(stage$strata$importance)
    strata$power <- stage$strata$power
    if (!is_null(stage$strata$variance_strata)) {
      strata$variance_strata <- I(stage$strata$variance_strata)
    }
    out$strata <- strata
  }

  if (!is_null(stage$clusters)) {
    out$clusters <- list(vars = I(declared_cluster_vars(stage$clusters)))
    # Absent means nested, so files written before the field read the same.
    if (isFALSE(stage$clusters$nest)) {
      out$clusters$nest <- FALSE
    }
  }

  if (!is_null(stage$draw_spec)) {
    spec <- stage$draw_spec
    draw <- list()
    draw$n <- encode_size(spec$n)
    draw$frac <- encode_value(spec$frac)
    draw$method <- encode_method(spec)
    draw$mos <- spec$mos
    draw$prn <- spec$prn
    if (!is_null(spec$aux)) {
      draw$aux <- I(spec$aux)
    }
    if (!is_null(spec$bounds)) {
      draw$bounds <- I(spec$bounds)
    }
    if (!is_null(spec$spread)) {
      draw$spread <- I(spec$spread)
    }
    draw$min_n <- encode_value(spec$min_n)
    draw$max_n <- encode_value(spec$max_n)
    draw$round <- spec$round
    if (!is_null(spec$control)) {
      draw$control <- encode_control(spec$control)
    }
    draw$certainty_size <- encode_value(spec$certainty_size)
    draw$certainty_prop <- encode_value(spec$certainty_prop)
    draw$certainty_overflow <- spec$certainty_overflow
    if (!is_null(spec$certainty_plan)) {
      draw$certainty_plan <- encode_certainty_plan(spec$certainty_plan)
    }
    draw$on_empty <- spec$on_empty
    # The default stays unwritten, so readers that predate it read the file.
    if (identical(spec$on_capped, "error")) {
      draw$on_capped <- spec$on_capped
    }
    if (!is_null(spec$reserve)) {
      # JSON has no infinity, so a list of the entire pool is written as "Inf".
      draw$reserve <- if (is.infinite(spec$reserve)) "Inf" else spec$reserve
    }
    out$draw <- draw
  }

  # A stage with nothing declared yet is an empty object, not an array.
  if (length(out) == 0L) {
    out <- stats::setNames(list(), character(0))
  }
  out
}

#' Encode a certainty-plan bridge spec (since design format 4)
#'
#' Plain data throughout: the register as row objects, the per-stratum
#' vectors as JSON objects. `take_2`, the plan's nominal sample size below
#' the PSUs, may contain NA (a plan with no recorded sample size), which the
#' writer turns into null and the decoder restores. JSON reads a number back
#' as a double, which represents every integer from -2^53 to 2^53 exactly,
#' so a register of 64-bit integer ids outside that range is rejected, since
#' an id there can read back as its neighbor.
#' @noRd
encode_certainty_plan <- function(spec) {
  ids <- spec$register$psu_id
  if (inherits(ids, "integer64")) {
    limit <- vctrs::vec_cast(2^53, ids[0])
    beyond <- !is.na(ids) & (ids > limit | ids < -limit)
    if (any(beyond)) {
      n_beyond <- sum(beyond)
      abort_samplyr(
        c(
          "A design file stores 64-bit integer PSU ids only from -2^53 to
           2^53.",
          "x" = "The register of the certainty plan has {n_beyond}
                 id{?s} outside that range, such as
                 {.val {shown_values(ids[beyond], 2)}}.",
          "i" = "JSON reads numbers back as doubles, which represent every integer
                 within that range exactly. Outside it, an id can be read
                 back as a different integer.",
          "i" = "Give the ids as character values, in the register of the
                 plan and in the frames, or keep the design with
                 {.fn saveRDS}, which keeps their type."
        ),
        class = "samplyr_error_serialize_unsupported",
        call = NULL
      )
    }
  }
  out <- list(
    role = spec$role,
    register = spec$register,
    n_psu_draw = as.list(spec$n_psu_draw),
    take_2 = as.list(spec$take_2),
    strata_var = spec$strata_var,
    id_var = spec$id_var,
    svyplan_version = spec$svyplan_version
  )
  # Only a zoned plan writes these, so an unzoned block is unchanged.
  if (!is_null(spec$n_psu_per_zone)) {
    out$n_psu_per_zone <- spec$n_psu_per_zone
  }
  out
}

#' Encode a per-stratum value (scalar, named vector, or data frame)
#' @noRd
encode_value <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  if (is.data.frame(x)) {
    return(encode_key_columns(x))
  }
  if (!is.atomic(x)) {
    abort_samplyr(
      "Cannot serialize a value of class {.cls {class(x)}}",
      class = "samplyr_error_serialize_unsupported"
    )
  }
  nms <- names(x)
  if (!is_null(nms)) {
    return(as.list(x))
  }
  if (length(x) == 1) {
    return(x)
  }
  I(x)
}

#' A table with its date-time columns written as their key text
#'
#' The frame side labels a date-time key with `key_value_text()`, so the file
#' writes the same text, the date alone at midnight and the fraction of a
#' second kept.
#' @noRd
encode_key_columns <- function(x) {
  for (col in names(x)[vapply(x, inherits, logical(1), "POSIXt")]) {
    x[[col]] <- key_value_text(x[[col]])
  }
  x
}

#' A stage size, with a take-all stratum written `"Inf"`
#'
#' JSON has no infinity, so a named size or a table's `n` column has the
#' string `"Inf"`, as for `reserve`.
#' @noRd
encode_size <- function(x) {
  whole <- function(v) is.numeric(v) & !is.na(v) & v == Inf
  if (is.data.frame(x) && any(whole(x[["n"]]))) {
    x[["n"]] <- lapply(x[["n"]], function(v) if (whole(v)) "Inf" else v)
    return(encode_key_columns(x))
  }
  if (is.atomic(x) && !is_null(names(x)) && any(whole(x))) {
    return(lapply(as.list(x), function(v) if (whole(v)) "Inf" else v))
  }
  encode_value(x)
}

#' @noRd
decode_size <- function(x) {
  rlang::local_error_call(caller_env())
  inf <- function(e) if (identical(e, "Inf")) Inf else e
  if (is.list(x) && length(x) > 0L && all(vapply(x, is.list, logical(1)))) {
    x <- lapply(x, function(r) {
      if (identical(r$n, "Inf")) {
        r$n <- Inf
      }
      r
    })
  } else if (is.list(x)) {
    x <- lapply(x, inf)
  }
  out <- decode_value(x)
  n <- if (is.data.frame(out)) out[["n"]] else out
  if (!is_null(n) && !is.numeric(n)) {
    abort_samplyr(
      "Design file contains a stage size that is not a number or {.val Inf}.",
      class = "samplyr_error_design_file_malformed"
    )
  }
  out
}

## Control expressions

#' @noRd
check_controls_serializable <- function(design, call = caller_env()) {
  for (stage in design$stages) {
    for (quo in stage$draw_spec$control %||% list()) {
      if (!control_expr_serializable(quo_get_expr(quo))) {
        abort_samplyr(
          c(
            "Cannot serialize the control expression
             {.code {as_label(quo)}}.",
            "i" = "Only bare column names, {.fn desc}, and {.fn serp} calls
                   on bare column names can be written to a design file.",
            "i" = "Namespace prefixes are not supported: write
                   {.code desc(pop)}, not {.code dplyr::desc(pop)}."
          ),
          call = call,
          class = "samplyr_error_serialize_unsupported"
        )
      }
    }
  }
  invisible(design)
}

#' @noRd
encode_control <- function(control_quos) {
  lapply(control_quos, function(quo) {
    expr <- quo_get_expr(quo)
    if (is.symbol(expr)) {
      return(list(
        type = "ascending",
        variables = I(as.character(expr))
      ))
    }

    operation <- as.character(expr[[1]])
    type <- switch(
      operation,
      desc = "descending",
      serp = "serpentine"
    )
    variables <- vapply(as.list(expr)[-1], as.character, character(1))
    list(type = type, variables = I(variables))
  })
}

#' @noRd
decode_control <- function(control, call = caller_env()) {
  rlang::local_error_call(call)
  if (is_null(control)) {
    return(NULL)
  }

  env <- control_eval_env()
  lapply(control, function(term) {
    expr <- decode_control_term(term, call = call)
    new_quosure(expr, env)
  })
}

#' Decode the declarative control grammar
#' @noRd
decode_control_term <- function(term, call = caller_env()) {
  if (!is.list(term) || is_null(names(term))) {
    abort_samplyr(
      "Design file contains a malformed control term.",
      class = "samplyr_error_design_file_malformed",
      call = call
    )
  }

  type <- term$type
  variables <- term$variables
  valid_variables <- is.list(variables) &&
    length(variables) > 0 &&
    all(vapply(
      variables,
      function(x) is.character(x) && length(x) == 1 && nzchar(x),
      logical(1)
    ))
  if (
    !is.character(type) ||
      length(type) != 1 ||
      !type %in% c("ascending", "descending", "serpentine") ||
      !valid_variables
  ) {
    abort_samplyr(
      c(
        "Design file contains an invalid control term.",
        "i" = "Each term requires a supported {.field type} and a nonempty
               {.field variables} array."
      ),
      class = "samplyr_error_design_file_malformed",
      call = call
    )
  }
  if (type != "serpentine" && length(variables) != 1) {
    abort_samplyr(
      "Control type {.val {type}} requires exactly one variable.",
      call = call,
      class = "samplyr_error_serialize_unsupported"
    )
  }

  variables <- unlist(variables, use.names = FALSE)
  symbols <- lapply(variables, rlang::sym)
  switch(
    type,
    ascending = symbols[[1]],
    descending = rlang::call2("desc", symbols[[1]]),
    serpentine = rlang::call2("serp", !!!symbols)
  )
}

#' Allowlist for control expressions in design files
#'
#' A control expression can be serialized (and deserialized) only if it is
#' a bare column name or a desc()/serp() call on bare column names. This
#' keeps design files declarative: reading one can never run arbitrary
#' code. Namespaced calls are rejected too (ns = ""): is_call() would
#' otherwise match pkg::desc(), and evaluating that from a design file
#' loads an arbitrary installed package.
#' @noRd
control_expr_serializable <- function(expr) {
  if (is.symbol(expr)) {
    return(TRUE)
  }
  if (is_call(expr, c("desc", "serp"), ns = "")) {
    args <- as.list(expr)[-1]
    operation <- as.character(expr[[1]])
    valid_arity <- if (identical(operation, "desc")) {
      length(args) == 1
    } else {
      length(args) > 0
    }
    return(valid_arity && all(vapply(args, is.symbol, logical(1))))
  }
  FALSE
}

#' @noRd
control_eval_env <- function() {
  rlang::new_environment(
    list(desc = dplyr::desc, serp = serp),
    parent = baseenv()
  )
}

## Frame information

#' The label, or labels, of the `frame` argument regardless of its shape
#'
#' The expression is read before `frame` is evaluated: forcing the argument
#' first gives `enquo()` the value rather than the call that produced it,
#' and every label would be lost.
#' @noRd
frame_label_for <- function(frame_quo, frame) {
  expr <- quo_get_expr(frame_quo)
  if (is_null(frame) || is.data.frame(frame)) {
    if (is_null(expr)) {
      return(NULL)
    }
    return(as_label(expr))
  }
  frame_arg_labels(expr, frame)
}

#' One diagnostic label per supplied frame
#'
#' Labels are presentation only, so they are taken wherever they read best:
#' the list's own names first, then the expression each element was written as,
#' which is usually the register's variable name.
#' @noRd
frame_arg_labels <- function(expr, frames) {
  n <- length(frames)
  labels <- names(frames) %||% rep("", n)
  if (
    is.call(expr) &&
      is.symbol(expr[[1]]) &&
      identical(as.character(expr[[1]]), "list") &&
      length(expr) == n + 1L
  ) {
    args <- as.list(expr)[-1]
    arg_names <- names(args) %||% rep("", n)
    for (i in seq_len(n)) {
      if (!nzchar(labels[i])) {
        labels[i] <- if (nzchar(arg_names[i])) {
          arg_names[i]
        } else {
          as_label(args[[i]])
        }
      }
    }
  }
  labels[!nzchar(labels)] <- NA_character_
  labels
}

#' A data frame is one frame. A list is the ordered stage frames
#' @noRd
as_frame_list <- function(frame, call = caller_env()) {
  normalize_frame_input(frame, call = call)$frames
}

#' @noRd
encode_frame_info <- function(design, frame, frame_label) {
  stored <- attr(design, "portable_frame_info")
  if (is_null(frame) && !is_null(stored)) {
    return(stored)
  }
  info <- list(required_variables = design_requirements(design))
  if (!is_null(frame)) {
    frames <- as_frame_list(frame)
    # One frame remains singular even inside `list(frame)`.
    if (length(frames) == 1L) {
      info$fingerprint <- portable_frame_fingerprint(frames[[1]])
    } else {
      info$fingerprints <- unname(lapply(frames, portable_frame_fingerprint))
    }
  }
  info
}

#' Encode metadata that belongs to the samplyr/R implementation
#' @noRd
encode_samplyr_metadata <- function(
  design,
  frame,
  frame_label,
  execution_environment = NULL
) {
  out <- list(
    version = as.character(utils::packageVersion("samplyr")),
    language = list(
      name = "R",
      version = as.character(getRversion())
    ),
    dependencies = list(
      sondage = as.character(utils::packageVersion("sondage")),
      svyplan = as.character(utils::packageVersion("svyplan"))
    ),
    design = list(
      stages = lapply(design$stages, encode_samplyr_stage_metadata)
    )
  )
  if (!is_null(frame)) {
    # One supplied frame has one representation.
    frames <- as_frame_list(frame)
    out$frame <- if (length(frames) == 1L) {
      samplyr_frame_fingerprint(frames[[1]], frame_label[1])
    } else {
      list(
        frames = lapply(seq_along(frames), function(i) {
          samplyr_frame_fingerprint(frames[[i]], frame_label[i])
        })
      )
    }
  } else {
    out$frame <- attr(design, "design_tools")$samplyr$frame
  }
  if (!is_null(execution_environment)) {
    out$execution <- list(environment = execution_environment)
  }
  out
}

#' @noRd
encode_samplyr_stage_metadata <- function(stage) {
  spec <- stage$draw_spec
  if (is_null(spec)) {
    return(list())
  }
  list(
    method = list(
      name = spec$method,
      registry_type = spec$method_type,
      fixed_size = spec$method_fixed,
      variance_family = spec$method_variance,
      probabilities = spec$method_probabilities,
      implementation = spec$method_implementation,
      supports_strata = spec$method_supports_strata
    )
  )
}

#' Derive the frame variables a design requires, stage by stage
#' @noRd
design_requirements <- function(design) {
  reqs <- list()
  add_req <- function(vars, role, stage) {
    lapply(vars, function(var) {
      list(name = var, role = role, stage = stage)
    })
  }

  for (i in seq_along(design$stages)) {
    stage <- design$stages[[i]]
    spec <- stage$draw_spec
    reqs <- c(
      reqs,
      add_req(stage$strata$vars, "strata", i),
      add_req(stage$strata$variance_strata, "variance_strata", i),
      add_req(declared_cluster_vars(stage$clusters), "clusters", i),
      add_req(spec$mos, "mos", i),
      add_req(spec$prn, "prn", i),
      add_req(spec$aux, "aux", i),
      add_req(spec$bounds, "bounds", i),
      add_req(spec$spread, "spread", i),
      add_req(extract_control_vars(spec$control), "control", i)
    )
  }
  reqs
}

## Execution receipts

#' @param call The public call the receipt is being written for, so a record
#'   this build cannot write out is reported against `write_design()`,
#'   `design_json()` or `replay_design()` rather than against an internal
#'   encoder.
#' @noRd
encode_execution <- function(sample, call = caller_env()) {
  # One replicate of a stack is replayed from the stack, then kept.
  sample <- normalize_extracted_replicate(sample)
  check_disposition_sizes(sample, call = call)
  meta <- attr(sample, "metadata") %||% list()
  if (isTRUE(sample_occasion(sample)$provisional)) {
    abort_samplyr(
      c(
        if (schedule_has_cohorts(sample_panel_record(sample)$schedule)) {
          "An occasion of a master whose panels open several cohorts has no
           receipt, since such a master is never complete."
        } else {
          "An occasion of a master whose later stages are not all drawn has no
           receipt."
        },
        "i" = "Write the master instead. Its receipt records every occasion
               drawn so far, and {.code execute(master, period = p, subround =
               s)} gives the occasion again."
      ),
      class = "samplyr_error_serialize_occasion_provisional",
      call = call
    )
  }
  if (is_occasion_window(sample)) {
    abort_samplyr(
      c(
        "A window of several occasions has no receipt.",
        "i" = "Write the master instead. {.code execute(master,
               {occasion_code(sample_panel_record(sample)$schedule,
               sample_occasion(sample)$occasion)})} gives the window again."
      ),
      class = "samplyr_error_serialize_occasion_window",
      call = call
    )
  }
  receipt <- list()
  receipt$seed <- attr(sample, "seed")
  if (is_null(receipt$seed) && identical(meta$random_stream, FALSE)) {
    receipt$random_stream <- FALSE
  }
  receipt$stages_executed <- I(as.integer(get_stages_executed(sample)))
  receipt$n_selected <- meta$n_selected %||% nrow(sample)
  if (!is_null(meta$executed_at)) {
    receipt$executed_at <- format(
      meta$executed_at,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    )
  }
  receipt$reps <- meta$reps
  if (!is_null(meta$extracted_from)) {
    receipt$reps <- as.integer(meta$extracted_from$reps)
    receipt$replicate <- as.integer(meta$extracted_from$replicate)
  }
  if (!is_null(meta$replicate_seeds)) {
    receipt$replicate_seeds <- I(as.integer(meta$replicate_seeds))
  }
  if (!is_null(meta$panels)) {
    receipt$panels <- as.integer(meta$panels)
  }
  if (!is_null(sample_panel_record(sample))) {
    receipt$panel_assignment <- encode_panel_assignment(
      sample_panel_record(sample),
      call = call
    )
  }
  receipt$frames <- encode_frame_schedule(
    frame_record_or_default(
      meta$frame_schedule,
      get_stages_executed(sample)
    )
  )
  if (!is_null(sample_occasion(sample))) {
    receipt$occasion <- encode_occasion(sample_occasion(sample))
  }
  if (settled_here(sample_reserve_settlement(sample))) {
    receipt$settlement <- encode_reserve_settlement(
      sample_reserve_settlement(sample)
    )
  }
  receipt$disposition <- encode_disposition(
    disposition_recorded_here(sample_dispositions(sample))
  )
  # The last occasion's draw is the final call.
  final <- occasion_draw_final_call(sample)
  if (!is_null(final)) {
    receipt$seed <- final$seed
    receipt$executed_at <- format(
      final$executed_at,
      "%Y-%m-%dT%H:%M:%SZ",
      tz = "UTC"
    )
    receipt$frames <- encode_frame_schedule(
      frame_record_or_default(final$frame_schedule, final$stages)
    )
    receipt$occasion <- encode_occasion_draw(final)
  }
  # A chain contains every earlier call that can be replayed.
  if (
    !is_null(meta$continued_from) ||
      !is_null(sample_prev_phase(sample)) ||
      !is_null(final)
  ) {
    receipt$chained <- TRUE
    chain <- execution_chain(sample)
    if (!is_null(chain)) {
      receipt$transition <- chain$transition
      receipt[["earlier_calls"]] <- encode_execution_chain(chain)
    } else if (isTRUE(meta$continued_from$realization_modified)) {
      receipt$earlier_modified <- TRUE
    }
  }
  # A modified parent is recorded as earlier_modified, not here.
  if (length(sample_realization_status(sample)$mods) > 0L) {
    receipt$modified <- TRUE
  }
  # Do not encode an invalidated frame digest.
  digest <- read_frame_digest(sample)
  if (!is_null(digest) && !identical(digest$status, "invalidated")) {
    receipt$frame_digest <- digest
  }
  receipt
}

#' Keep the replicate recorded in a receipt from the replayed stack
#'
#' Filters as `filter(.replicate == r)` does, so the result is a verified
#' extraction with its stack ids, then makes it a separate sample, as the
#' recorded sample was. A receipt names only a replicate that had rows, but
#' on another frame, under `fingerprint = "warn"` or weaker, the replayed
#' replicate can be empty. It then becomes an empty sample, as the same draw
#' gives when run alone.
#' @noRd
replay_extract_replicate <- function(
  sample,
  replicate,
  reps,
  call = caller_env()
) {
  if (is_null(replicate)) {
    return(sample)
  }
  r <- suppressWarnings(as.integer(replicate))
  n <- if (length(reps) == 1L) suppressWarnings(as.integer(reps)) else NA
  if (
    length(r) != 1L ||
      is.na(r) ||
      is.na(n) ||
      r < 1L ||
      r > n ||
      !".replicate" %in% names(sample)
  ) {
    abort_samplyr(
      c(
        "The receipt selects replicate {.val {replicate}}, which the replayed
         execution does not contain.",
        "i" = if (is.na(n)) {
          "It records no replicates for that call."
        } else {
          "That call drew {n} replicate{?s}."
        }
      ),
      class = "samplyr_error_replay_replicate",
      call = call
    )
  }
  out <- dplyr::filter(sample, .data$.replicate == r)
  normalize_extracted_replicate(out, r = r)
}

#' Was the `settlement` made by this call, rather than copied from a parent?
#' @noRd
settled_here <- function(record) {
  !is_null(record) && !isTRUE(record$carried)
}

#' The record of a call that recorded units, rather than copied them
#' @noRd
disposition_recorded_here <- function(records) {
  here <- Filter(function(r) !isTRUE(r$carried), records %||% list())
  if (length(here) == 0L) NULL else here[[1L]]
}

#' Stop with an error for a record without the sizes of its units not fielded
#'
#' Replay restores the sizes from the file, so a record made before they
#' were kept cannot be written. Earlier phases are read too.
#' @noRd
check_disposition_sizes <- function(sample, call = caller_env()) {
  for (record in sample_dispositions(sample)) {
    if (is_null(record$sizes)) {
      abort_samplyr(
        c(
          "{.fn write_design} cannot write the record of stage
           {record$stage}, which has no sizes of the units not fielded.",
          "i" = "Record the codes again with
                 {.code execute(sample, response_status = , unit_size = )}.",
          "i" = "{.fn saveRDS} keeps the complete object."
        ),
        class = "samplyr_error_serialize_unsupported",
        call = call
      )
    }
  }
  prev <- sample_prev_phase(sample)$sample
  if (is_tbl_sample(prev)) {
    check_disposition_sizes(prev, call = call)
  }
  invisible(NULL)
}

#' The codes of every unit of a recorded stage, in `.sample_id` order
#'
#' Replay draws the same units from the seed and records them again, so the
#' categories are written with the name and type of the response status
#' column and the name of the size column.
#' @noRd
encode_disposition <- function(record) {
  if (is_null(record)) {
    return(NULL)
  }
  type <- record$column_type
  list(
    stage = as.integer(record$stage),
    codes = I(as.integer(record$codes)),
    column = record$column,
    column_type = c(
      list(kind = type$kind),
      if (!is_null(type$levels)) list(levels = I(as.character(type$levels))),
      if (!is_null(type$words)) list(words = isTRUE(type$words))
    ),
    unit_size = record$unit_size,
    sizes = I(as.double(record$sizes))
  )
}

#' The outcome category of every listed unit, in `.sample_id` order
#'
#' Replay draws the same list from the seed and finalizes it again, so the
#' categories are written, 0 for a unit not released by the field office,
#' with the name and type of the response status column that replay
#' rebuilds.
#' @noRd
encode_reserve_settlement <- function(record) {
  out <- list(
    stage = as.integer(record$stage),
    codes = I(as.integer(record$codes))
  )
  type <- record$column_type
  if (!is_null(record$column) && !is_null(type)) {
    out$column <- record$column
    out$column_type <- c(
      list(kind = type$kind),
      if (!is_null(type$levels)) list(levels = I(as.character(type$levels))),
      if (!is_null(type$words)) list(words = isTRUE(type$words))
    )
  }
  out
}

#' The frozen panel assignment
#'
#' Replay reproduces `.panel` from the seed, so the values themselves are not
#' written. What is written is what the values cannot be recomputed from: the
#' algorithm and its version, the assignment-unit identities in pool order,
#' the block sizes, and the realized block-by-panel quotas. Those are the
#' denominators a later activation of a subset of panels is computed against.
#'
#' The record is read here under its stated version, as for a design file.
#' Filling in a field the record does not have, such as a stage, would give a
#' well-formed file describing an assignment that was never recorded.
#' @noRd
encode_panel_assignment <- function(record, call = caller_env()) {
  record <- prepare_panel_record(record, "An execution receipt", call = call)
  list(
    algorithm = record$algorithm,
    version = as.integer(record$version),
    panels = as.integer(record$panels),
    # Record the validated assignment stage.
    assignment_stage = record$assignment_stage,
    block_size = as.integer(record$block_size),
    r_min = as.integer(record$r_min),
    unit = record$unit,
    key_vars = I(as.character(record$key_vars)),
    # Pool columns include assignment strata and realized ancestors.
    pool_vars = I(as.character(record$pool_vars %||% character(0))),
    control_ordered = isTRUE(record$control_ordered),
    certainty = record$certainty,
    small_pool_policy = record$small_pool_policy %||% "error",
    # Store the schedule needed to reproduce panel blocks.
    schedule = if (!is_null(record[["schedule"]])) {
      data.frame(
        panel = as.integer(record[["schedule"]]$panel),
        period = as.integer(record[["schedule"]]$period),
        subround = as.integer(record[["schedule"]]$subround),
        active = as.logical(record[["schedule"]]$active),
        visit = as.integer(record[["schedule"]]$visit)
      )
    },
    # A schedule edited after the execution is rejected when the file is read.
    schedule_checksum = if (!is_null(record[["schedule"]])) {
      schedule_checksum(record[["schedule"]])
    }
    # Store the assignment law, not reproducible realized pools.
  )
}

#' The assignment stage a receipt recorded
#'
#' `NULL` for a first-stage assignment, which is what omitting the argument
#' replays. Anything else has to be passed back explicitly: replay re-executes
#' the design, and an execution given no `panel_stage` assigns from the first
#' stage, so a lower-stage master would otherwise replay as a different
#' assignment of the same sample rather than failing.
#'
#' @param record The prepared assignment record. Its stage is a whole number of
#'   1 or more under every readable version, so there is nothing to test here
#'   but whether it is the first: a version-1 or version-2 record means stage 1
#'   regardless of its content, and a version-3 record that does not state a
#'   stage was rejected before this was called.
#' @noRd
decode_panel_stage_argument <- function(record) {
  stage <- record$assignment_stage
  if (is_null(stage) || stage <= 1L) {
    return(NULL)
  }
  stage
}

#' The small-pool policy a scheduled receipt recorded
#'
#' `NULL` unless the receipt both has a schedule and names a policy. A
#' version-1 receipt names none because none was applied, so omitting the
#' argument replays it under the current default. That rule is stricter than
#' the one it was drawn under, which is the intended direction: an assignment
#' that would now be rejected is not reproduced without a message.
#' @noRd
decode_small_pool_argument <- function(record, panels) {
  if (!is.data.frame(panels)) {
    return(NULL)
  }
  policy <- record$small_pool_policy
  if (is_null(policy) || identical(policy, "error")) {
    return(NULL)
  }
  as.character(policy)[1]
}

#' Rebuild the `panels` argument a receipt recorded
#'
#' Reads back the same shape the original call was given: `subrounds()` when
#' the record assigned certainty units, a schedule when the master declared
#' one, otherwise the panel count. A receipt written before schedules
#' existed has only the count, which is what it was executed with.
#' @param record The receipt's record, as `prepare_receipt_record()` returns
#'   it.
#' @noRd
decode_panel_argument <- function(receipt, record) {
  if (is_null(receipt$panels)) {
    return(NULL)
  }
  # Periods store their diagonal schedule, but replaying it as a schedule
  # would keep certainty units separate and active at every occasion.
  if (identical(record$certainty, "assigned")) {
    return(subrounds(as.integer(receipt$panels)))
  }
  schedule <- record[["schedule"]]
  if (is_null(schedule) || length(schedule) == 0) {
    return(as.integer(receipt$panels))
  }
  # `prepare_receipt_record()` checked the rows and typed them.
  schedule[c("panel", "period", "subround", "active", "visit")]
}

#' The occasion of a sample returned by `execute(master, period = )`
#'
#' The activation probabilities are recorded per block rather than per unit:
#' a unit's probability is its block's, and the block a unit belongs to is
#' already recoverable from the assignment record.
#' @noRd
encode_occasion <- function(record) {
  # Occasion pools preserve activation facts that replay cannot rebuild.
  out <- list(
    occasion = as.integer(record$occasion),
    active_panels = I(as.integer(record$active_panels)),
    schedule_digest = record$schedule_digest,
    pools = lapply(record$pools, function(pool) {
      out <- list()
      if (!is_null(pool$stratum)) {
        out$stratum <- lapply(pool$stratum, function(v) as.character(v)[1])
      }
      out$class <- pool$class
      # Preserve why a pool is permanent.
      out$activation <- pool$activation
      if (!is.na(pool$permanent_reason %||% NA_character_)) {
        out$permanent_reason <- pool$permanent_reason
      }
      out$blocks <- I(as.integer(pool$blocks))
      out$take <- I(as.integer(pool$take))
      out$probability <- I(as.numeric(pool$probability))
      out
    })
  )
  # A program's schedule activated the occasion, and no receipt contains the
  # program, so its part of the occasion is recorded here.
  if (!is_null(record$selection)) {
    out$selection <- as.character(record$selection)
    out$entry_period <- as.integer(record$entry_period)
    out$period <- as.integer(record$period)
    out$subround <- as.integer(record$subround)
    out$n_subrounds <- as.integer(record$n_subrounds)
    out$visits <- I(as.integer(record$visits))
  }
  out
}

#' How the recorded call mapped frames to stages
#'
#' Written for every executed sample so a reader never has to infer the mapping,
#' though a receipt without it is read as the one-frame call it can only have
#' been.
#' @noRd
encode_frame_schedule <- function(record) {
  out <- list(
    mode = record$mode,
    count = as.integer(record$n_supplied),
    stages = I(as.integer(record$stages)),
    stage_frame_index = I(as.integer(record$stage_frame_index))
  )
  if (!is_null(record$labels)) {
    out$labels <- I(as.character(record$labels))
  }
  out
}

#' @noRd
decode_frame_schedule <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  labels <- NULL
  if (!is_null(x$labels)) {
    labels <- vapply(
      x$labels,
      function(l) if (is_null(l)) NA_character_ else as.character(l)[1],
      character(1)
    )
  }
  list(
    mode = decode_chr(x$mode),
    n_supplied = as.integer(x$count),
    labels = labels,
    stages = as.integer(unlist(x$stages)),
    stage_frame_index = as.integer(unlist(x$stage_frame_index))
  )
}

#' Decode a frame digest read back from a design file
#'
#' Rebuilds the digest tables from the row-wise JSON representation,
#' checks the digest schema version, and validates the result. Schema
#' version errors propagate from the caller. Other malformed optional
#' digest content drops with a warning.
#' @noRd
decode_frame_digest <- function(x) {
  check_frame_digest_version(x$version)

  chr1 <- function(v) {
    if (is_null(v)) NULL else as.character(v)[1]
  }
  chrs <- function(v) {
    if (is_null(v)) NULL else as.character(unlist(v))
  }

  frames <- lapply(x$frames, function(f) {
    list(
      frame_id = as.integer(f$frame_id),
      fingerprint_exact = chr1(f$fingerprint_exact),
      fingerprint_roles = chr1(f$fingerprint_roles),
      n_rows = as.integer(f$n_rows),
      roles = decode_digest_table(
        f$roles,
        c(column = "chr", role = "chr", stage = "int")
      ),
      scope = chr1(f$scope)
    )
  })

  stages <- lapply(x$stages, function(s) {
    strata <- chrs(s$strata)
    pool_spec <- c(
      pool_id = "int",
      parent_unit = "int",
      parent_occurrence = "int",
      cohort = "int",
      n_excluded = "int",
      N = "int",
      n_target = "dbl",
      n_reserve = "int",
      n_expected = "dbl",
      n_realized = "int",
      scope = "chr",
      chance_status = "chr",
      chance = "dbl",
      n_descendants = "int",
      setNames(rep("chr", length(strata)), strata)
    )
    diagnostics <- NULL
    if (!is_null(s$diagnostics)) {
      diagnostics <- list()
      diagnostics$balance <- decode_digest_table(
        s$diagnostics$balance,
        c(
          pool_id = "int",
          term = "chr",
          target = "dbl",
          realized = "dbl",
          residual = "dbl"
        )
      )
      diagnostics$bounds <- decode_digest_table(
        s$diagnostics$bounds,
        c(
          pool_id = "int",
          term = "chr",
          level = "chr",
          expected = "dbl",
          lower = "dbl",
          upper = "dbl",
          realized = "dbl",
          satisfied = "lgl"
        )
      )
      if (!is_null(s$diagnostics$spatial)) {
        sp <- s$diagnostics$spatial
        diagnostics$spatial <- list(
          variables = chrs(sp$variables),
          dimensions = as.integer(sp$dimensions),
          ranges = decode_digest_table(
            sp$ranges,
            c(variable = "chr", min = "dbl", max = "dbl")
          ),
          n_duplicate_coordinates = as.integer(
            sp$n_duplicate_coordinates
          )
        )
      }
      diagnostics <- Filter(Negate(is_null), diagnostics)
      if (length(diagnostics) == 0) diagnostics <- NULL
    }
    new_digest_stage(
      stage_id = as.integer(s$stage_id),
      frame_ref = as.integer(s$frame_ref),
      unit_level = chr1(s$unit_level),
      scope = chr1(s$scope),
      chance_kind = chr1(s$chance_kind),
      probabilities = chr1(s$probabilities),
      order_kind = chr1(s$order_kind),
      storage = chr1(s$storage),
      pools = decode_digest_table(s$pools, pool_spec),
      units = decode_digest_table(
        s$units,
        c(
          unit_id = "int",
          pool_id = "int",
          unit_order = "int",
          chance = "dbl",
          is_certainty = "lgl",
          n_descendants = "int"
        )
      ),
      chance_distribution = decode_digest_table(
        s$chance_distribution,
        c(pool_id = "int", quantile = "dbl", chance = "dbl", n_units = "int")
      ),
      selected = decode_digest_table(
        s$selected,
        c(
          pool_id = "int",
          unit_id = "int",
          occurrence = "int",
          replicate = "int",
          key = "chr",
          sample_row = "int"
        )
      ),
      strata = strata,
      diagnostics = diagnostics
    )
  })

  digest <- new_frame_digest(
    frames = frames,
    stages = stages,
    privacy = digest_privacy(
      mode = chr1(x$privacy$mode) %||% "summary",
      stable_keys = isTRUE(x$privacy$stable_keys),
      labels_retained = isTRUE(x$privacy$labels_retained)
    ),
    status = chr1(x$status) %||% "complete"
  )
  validate_frame_digest(digest)
  digest
}

#' Rebuild one digest table from row-wise JSON
#'
#' `spec` names the known columns and their types ("int", "dbl",
#' "chr", "lgl"). Columns absent from every row stay absent. JSON
#' nulls become typed NA.
#' @noRd
decode_digest_table <- function(rows, spec) {
  if (is_null(rows) || length(rows) == 0) {
    return(NULL)
  }
  present <- unique(unlist(lapply(rows, names)))
  cols <- intersect(names(spec), present)
  out <- lapply(cols, function(col) {
    values <- lapply(rows, function(row) row[[col]])
    switch(
      spec[[col]],
      int = vapply(
        values,
        function(v) {
          if (is_null(v)) NA_integer_ else as.integer(v)
        },
        integer(1)
      ),
      dbl = vapply(
        values,
        function(v) {
          if (is_null(v)) NA_real_ else as.double(v)
        },
        numeric(1)
      ),
      chr = vapply(
        values,
        function(v) {
          if (is_null(v)) NA_character_ else as.character(v)
        },
        character(1)
      ),
      lgl = vapply(
        values,
        function(v) {
          if (is_null(v)) NA else as.logical(v)
        },
        logical(1)
      )
    )
  })
  names(out) <- cols
  as.data.frame(out, check.names = FALSE)
}

## Decoding

#' Rebuild a shared-weight sample's source design and transformation
#'
#' Returns the source design with its receipt, plus the transformation to
#' re-apply. `replay_design()` executes the first against the register and the
#' second against the links and targets it is given.
#' @noRd
decode_shared_sample_payload <- function(payload, call = caller_env()) {
  version <- payload$format_version
  if (
    !is.numeric(version) ||
      length(version) != 1 ||
      is.na(version) ||
      version < 1 ||
      version != floor(version) ||
      version > shared_sample_format_version
  ) {
    abort_samplyr(
      c(
        "Shared-weight sample file format version {.val {version}} is not
         supported.",
        "i" = "This version of samplyr reads format versions up to
               {.val {shared_sample_format_version}}. Update samplyr to read
               this file."
      ),
      call = call,
      class = "samplyr_error_design_file_unsupported"
    )
  }
  spec <- decode_weight_share_call(payload$transformation, call = call)
  restored <- new_shared_sample_design(
    decode_design_payload(payload$source, call = call),
    transformation = spec
  )
  attr(restored, "wrapper_document") <- payload[
    intersect(
      c("format", "format_version", "annotations", "tools"),
      names(payload)
    )
  ]
  restored
}

#' @noRd
decode_weight_share_call <- function(transformation, call = caller_env()) {
  rlang::local_error_call(call)
  algorithm <- decode_chr(transformation$algorithm)
  version <- transformation$version
  # Check transformation type before reading its fields.
  if (
    !identical(algorithm, weight_share_record_algorithm) ||
      !is.numeric(version) ||
      length(version) != 1 ||
      is.na(version) ||
      version != shared_sample_transformation_version
  ) {
    abort_samplyr(
      c(
        "This file records a transformation that this version of samplyr
       cannot replay.",
        "x" = "It states algorithm {.val {algorithm}} at version
               {.val {version}}.",
        "i" = "A replay under the rules of a different algorithm would give
               weights different from those of the sample."
      ),
      class = "samplyr_error_weight_share_record_unsupported",
      call = call
    )
  }

  chr_map <- function(x) {
    if (is_null(x) || length(x) == 0) {
      return(NULL)
    }
    out <- vapply(x, function(v) decode_chr(v) %||% NA_character_, character(1))
    names(out) <- names(x)
    out
  }
  spec <- list(
    by = chr_map(transformation$by),
    to = chr_map(transformation$to),
    within = list(
      mode = decode_chr(transformation$within$mode),
      col = decode_chr(transformation$within$col)
    ),
    multiplicity = list(
      mode = decode_chr(transformation$multiplicity$mode),
      scale = decode_chr(transformation$multiplicity$scale),
      col = decode_chr(transformation$multiplicity$col),
      total_col = decode_chr(transformation$multiplicity$total_col)
    ),
    target_scope = decode_chr(transformation$target_scope),
    source_integrity = decode_integrity(transformation$source_integrity),
    result_integrity = decode_integrity(transformation$result_integrity)
  )
  if (
    is_null(spec$by) ||
      is_null(spec$to) ||
      anyNA(spec$by) ||
      anyNA(spec$to) ||
      is_null(names(spec$by)) ||
      is_null(names(spec$to)) ||
      !is_scalar_string(spec$within$mode) ||
      !is_scalar_string(spec$multiplicity$mode) ||
      !is_scalar_string(spec$target_scope)
  ) {
    abort_samplyr(
      c(
        "Shared-weight sample file has an unreadable transformation.",
        "i" = "It records the join maps, how links are grouped, how the
               denominator is formed, and the scope. None can be inferred
               from the others."
      ),
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  spec
}

#' @noRd
decode_integrity <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  list(
    n_rows = as.integer(x$n_rows),
    cols = vapply(x$cols, as.character, character(1)),
    hash = decode_chr(x$hash)
  )
}

#' Rebuild a frame collection's designs from its document
#'
#' Returns the collection's counterpart to what a design file returns: the
#' designs and receipts that rebuild it, not the collection itself, which
#' needs the registers. `replay_design()` turns one into the other.
#' @noRd
decode_frame_stack_payload <- function(payload, call = caller_env()) {
  rlang::local_error_call(call)
  version <- payload$format_version
  if (
    !is.numeric(version) ||
      length(version) != 1 ||
      is.na(version) ||
      version < 1 ||
      version != floor(version) ||
      version > frame_stack_format_version
  ) {
    abort_samplyr(
      c(
        "Frame collection file format version {.val {version}} is not
         supported.",
        "i" = "This version of samplyr reads format versions up to
               {.val {frame_stack_format_version}}. Update samplyr to read
               this file."
      ),
      call = call,
      class = "samplyr_error_design_file_unsupported"
    )
  }
  components <- payload$components
  if (!is.list(components) || length(components) == 0) {
    abort_samplyr(
      "Frame collection file has no {.field components} entry",
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  # One column, or the columns of a compound key.
  key <- decode_chr(payload$key)
  if (
    !is.character(key) ||
      length(key) == 0L ||
      anyNA(key) ||
      !all(nzchar(key)) ||
      anyDuplicated(key) > 0L
  ) {
    abort_samplyr(
      "Frame collection file has no {.field key} entry",
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }

  names_x <- vapply(
    components,
    function(component) {
      decode_chr(component$name) %||% NA_character_
    },
    character(1)
  )
  membership <- vapply(
    components,
    function(component) {
      decode_chr(component$membership) %||% NA_character_
    },
    character(1)
  )
  if (anyNA(names_x) || anyNA(membership) || anyDuplicated(names_x) > 0) {
    abort_samplyr(
      c(
        "Frame collection file has a component without a usable
         {.field name} or {.field membership}.",
        "i" = "Each component records its name and the column that gives the
               frames of its units. Neither can be inferred from the other
               components."
      ),
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  names(membership) <- names_x

  designs <- lapply(components, decode_design_payload, call = call)
  names(designs) <- names_x

  restored <- new_frame_stack_design(
    designs,
    membership = membership,
    key = key,
    overlaps = decode_overlap_spec(payload$overlaps, names_x, call = call)
  )
  attr(restored, "wrapper_document") <- payload[
    intersect(
      c("format", "format_version", "annotations", "tools"),
      names(payload)
    )
  ]
  restored
}

#' @noRd
decode_overlap_spec <- function(overlaps, frames, call = caller_env()) {
  rlang::local_error_call(call)
  if (is_null(overlaps)) {
    return(NULL)
  }
  cols <- vapply(
    overlaps$cols,
    function(col) {
      decode_chr(col) %||% NA_character_
    },
    character(1)
  )
  scale <- decode_chr(overlaps$scale)
  if (anyNA(cols) || !setequal(names(cols), frames) || is_null(scale)) {
    abort_samplyr(
      c(
        "Frame collection file has an unreadable {.field overlaps} entry.",
        "i" = "It names one column per frame and the scale those columns are
               on. A partial mapping would export under a different
               estimator."
      ),
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  # Validate decoded specifications through the constructor.
  new_overlap_spec(scale, as.list(cols[frames]), call = call)
}

#' @noRd
decode_design_payload <- function(payload, call = caller_env()) {
  rlang::local_error_call(call)
  if (!identical(payload$format, design_format_id)) {
    abort_samplyr(
      "This is not a samplyr design file
       (expected {.field format} = {.val {design_format_id}}).",
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  version <- payload$format_version
  if (
    !is.numeric(version) ||
      length(version) != 1 ||
      is.na(version) ||
      version != design_format_version
  ) {
    abort_samplyr(
      c(
        "Design file format version {.val {version}} is not supported.",
        "i" = "This version of samplyr reads format version
               {.val {design_format_version}} only."
      ),
      class = "samplyr_error_design_file_unsupported",
      call = call
    )
  }
  if (!is.list(payload$design) || !is.list(payload$design$stages)) {
    abort_samplyr(
      "Design file has no {.field design.stages} entry",
      class = "samplyr_error_design_file_malformed",
      call = call
    )
  }
  vocabulary <- payload$schema$method_vocabulary
  if (
    !identical(vocabulary$id, method_vocabulary_id) ||
      !is.numeric(vocabulary$version) ||
      length(vocabulary$version) != 1 ||
      vocabulary$version != method_vocabulary_version
  ) {
    abort_samplyr(
      "Design file uses an unsupported sampling method vocabulary.",
      class = "samplyr_error_design_file_unsupported",
      call = call
    )
  }

  samplyr_tools <- payload$tools$samplyr
  design <- decode_design_body(
    payload$design,
    samplyr_tools$design$stages,
    call = call
  )

  attr(design, "frame_info") <- decode_frame_info(
    payload$frame,
    samplyr_tools$frame
  )
  attr(design, "portable_frame_info") <- payload$frame
  attr(design, "design_tools") <- payload$tools
  attr(design, "design_annotations") <- payload$annotations
  execution <- payload$execution
  if (!is_null(execution$frame_digest)) {
    execution$frame_digest <- tryCatch(
      decode_frame_digest(execution$frame_digest),
      error = function(e) {
        if (inherits(e, "samplyr_error_digest_version")) {
          stop(e)
        }
        warn_samplyr(
          c(
            "The frame digest stored with this design could not be read
           and was dropped.",
            "i" = cli_literal(conditionMessage(e))
          ),
          class = "samplyr_warning_digest_unavailable"
        )
        NULL
      }
    )
  }
  execution$frames <- decode_frame_schedule(execution$frames)
  attr(design, "execution") <- execution
  design
}

#' A design from its `title` and `stages`, with the samplyr method record of
#' each stage
#'
#' Shared by the file's design and the design of each earlier phase of a
#' chained receipt.
#' @noRd
decode_design_body <- function(body, tool_stages, call = caller_env()) {
  rlang::local_error_call(call)
  tool_stages <- tool_stages %||% list()
  stages <- lapply(seq_along(body$stages), function(i) {
    tool_stage <- if (length(tool_stages) >= i) tool_stages[[i]] else NULL
    stage <- decode_stage(
      body$stages[[i]],
      tool_stage = tool_stage,
      call = call
    )
    if (!is_null(stage$strata$variance_strata)) {
      check_variance_strata_spec(
        stage$strata$variance_strata,
        stage$strata$vars,
        call = call
      )
      check_variance_strata_plan(
        stage$strata,
        stage$draw_spec$certainty_plan,
        call = call
      )
      check_variance_strata_method(stage$strata, stage$draw_spec, call = call)
    }
    # The allocation inputs stratify_by() accepts, as execute() checks them.
    validate_stored_strata(stage$strata, call = call)
    stage
  })
  check_decoded_certainty_take(stages, call = call)
  design <- new_sampling_design(
    title = decode_chr(body$title),
    stages = stages,
    current_stage = length(stages),
    validated = FALSE
  )
  validate_sampling_design(design, call = call)
}

#' @noRd
decode_stage <- function(
  stage,
  tool_stage = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  strata <- NULL
  if (!is_null(stage$strata)) {
    strata <- new_stratum_spec(
      vars = decode_chr(stage$strata$vars),
      alloc = decode_chr(stage$strata$alloc),
      # Exact, since `$variance` would match `variance_strata`.
      variance = decode_value(stage$strata[["variance"]]),
      cost = decode_value(stage$strata$cost),
      cv = decode_value(stage$strata$cv),
      importance = decode_value(stage$strata$importance),
      power = decode_num(stage$strata$power),
      variance_strata = null_if_empty(decode_chr(stage$strata$variance_strata))
    )
  }

  clusters <- NULL
  if (!is_null(stage$clusters)) {
    clusters <- new_cluster_spec(
      vars = decode_chr(stage$clusters$vars),
      nest = !isFALSE(stage$clusters$nest)
    )
  }

  draw_spec <- NULL
  if (!is_null(stage$draw)) {
    draw <- stage$draw
    method <- decode_method(
      draw$method,
      tool_method = tool_stage$method
    )
    draw_spec <- new_draw_spec(
      n = decode_size(draw$n),
      frac = decode_value(draw$frac),
      method = method$name,
      mos = decode_chr(draw$mos),
      prn = decode_chr(draw$prn),
      aux = decode_chr(draw$aux),
      bounds = decode_chr(draw$bounds),
      spread = decode_chr(draw$spread),
      min_n = decode_value(draw$min_n),
      max_n = decode_value(draw$max_n),
      round = decode_chr(draw$round) %||% "up",
      control = decode_control(draw$control),
      certainty_size = decode_value(draw$certainty_size),
      certainty_prop = decode_value(draw$certainty_prop),
      certainty_overflow = decode_chr(draw$certainty_overflow) %||% "error",
      certainty_plan = decode_certainty_plan(draw$certainty_plan),
      on_empty = decode_chr(draw$on_empty) %||% "error",
      on_capped = decode_chr(draw$on_capped) %||% "warn",
      reserve = decode_reserve(draw$reserve),
      method_type = method$registry_type,
      method_fixed = method$fixed_size,
      method_variance = method$variance_family,
      method_probabilities = method$probabilities,
      method_implementation = method$implementation,
      method_supports_strata = method$supports_strata
    )
  }

  new_sampling_stage(
    label = decode_chr(stage$label),
    strata = strata,
    clusters = clusters,
    draw_spec = draw_spec
  )
}

#' Decode a common method descriptor, preferring a matching samplyr extension
#' when one is present. A file produced by another tool can omit the extension
#' and still be read when its common identifier maps to a built-in method.
#' @noRd
decode_method <- function(
  method,
  tool_method = NULL,
  call = caller_env()
) {
  rlang::local_error_call(call)
  if (!is.list(method) || !is.character(method$id) || length(method$id) != 1) {
    abort_samplyr(
      "Design file contains an invalid sampling method.",
      class = "samplyr_error_design_file_malformed",
      call = call
    )
  }

  common_id <- method$id
  dictionary <- sampling_method_dictionary()
  by_common_id <- vapply(dictionary, `[[`, character(1), "id")
  common_match <- names(dictionary)[match(common_id, by_common_id)]
  if (!is.na(common_match)) {
    expected <- dictionary[[common_match]]
    fields <- c(
      "family",
      "algorithm",
      "replacement",
      "sample_size",
      "probability_type"
    )
    fields <- c(
      fields,
      intersect(
        c("probability_quantity", "probability_quality"),
        names(method)
      )
    )
    matches <- vapply(
      fields,
      function(field) {
        identical(decode_chr(method[[field]]), expected[[field]])
      },
      logical(1)
    )
    if (!all(matches)) {
      abort_samplyr(
        "Common sampling method {.val {common_id}} has contradictory
         properties.",
        call = call,
        class = "samplyr_error_design_file_malformed"
      )
    }
  }

  if (!is_null(tool_method)) {
    # Validate metadata as a list before using `$`.
    if (!is.list(tool_method)) {
      abort_samplyr(
        "Design file contains invalid samplyr method metadata.",
        class = "samplyr_error_design_file_malformed",
        call = call
      )
    }
    name <- decode_chr(tool_method$name)
    if (is_null(name) || length(name) != 1) {
      abort_samplyr(
        "Design file contains invalid samplyr method metadata.",
        class = "samplyr_error_design_file_malformed",
        call = call
      )
    }
    known <- dictionary[[name]]
    if (!is_null(known) && !identical(known$id, common_id)) {
      abort_samplyr(
        c(
          "Common and samplyr sampling methods disagree.",
          "i" = "Common method {.val {common_id}} does not describe
                 samplyr method {.val {name}}."
        ),
        call = call,
        class = "samplyr_error_design_file_malformed"
      )
    }
    if (is_null(known) && !identical(common_id, "tool_specific")) {
      abort_samplyr(
        "Unknown samplyr method {.val {name}} must use common method
         {.val tool_specific}.",
        call = call,
        class = "samplyr_error_design_file_malformed"
      )
    }
    registered <- c(
      "registry_type",
      "fixed_size",
      "variance_family",
      "implementation",
      "supports_strata"
    )
    stated <- registered[vapply(
      tool_method[registered],
      function(v) any(!is.na(unlist(v))),
      logical(1)
    )]
    if (!is_null(known) && length(stated) > 0L) {
      abort_samplyr(
        c(
          "Built-in method {.val {name}} has fields of a registered
           method.",
          "x" = "It states {.field {stated}}, which only a method
                 registered with {.fn sondage::register_method} records."
        ),
        call = call,
        class = "samplyr_error_design_file_malformed"
      )
    }
    quality <- method$probability_quality
    native_quality <- decode_chr(tool_method$probabilities)
    if (
      !is_null(quality) &&
        !is_null(native_quality) &&
        !identical(quality, native_quality)
    ) {
      abort_samplyr(
        "Common and samplyr probability quality disagree.",
        call = call,
        class = "samplyr_error_design_file_malformed"
      )
    }
    family <- decode_chr(tool_method$variance_family)
    # No family is recorded for a built-in method, so it decodes empty.
    if (
      length(family) == 1L &&
        !is.na(family) &&
        !family %in% known_variance_families
    ) {
      abort_samplyr(
        c(
          "Method {.val {name}} in this design file declares the variance
           family {.val {family}}, which this version of samplyr does not
           read.",
          "i" = "A newer samplyr may read the file."
        ),
        call = call,
        class = "samplyr_error_design_file_unsupported"
      )
    }
    return(list(
      name = name,
      registry_type = decode_chr(tool_method$registry_type),
      fixed_size = decode_flag(tool_method$fixed_size),
      variance_family = family,
      probabilities = decode_chr(quality %||% native_quality),
      implementation = decode_chr(tool_method$implementation),
      supports_strata = decode_flag(tool_method$supports_strata)
    ))
  }

  if (is.na(common_match)) {
    abort_samplyr(
      c(
        "Common sampling method {.val {common_id}} has no samplyr mapping.",
        "i" = "Add a {.field tools.samplyr} method extension to reproduce
               a tool-specific method."
      ),
      call = call,
      class = "samplyr_error_design_file_malformed"
    )
  }
  list(
    name = common_match,
    registry_type = NULL,
    fixed_size = NULL,
    variance_family = NULL,
    probabilities = decode_chr(method$probability_quality),
    implementation = NULL,
    supports_strata = NULL
  )
}

#' Reconstruct samplyr's native frame metadata view from the portable and
#' namespaced representations.
#' @noRd
decode_frame_info <- function(
  frame,
  tool_frame = NULL
) {
  if (!is_null(frame[["fingerprints"]])) {
    tool_frames <- tool_frame$frames %||% list()
    return(list(
      required_variables = frame$required_variables,
      fingerprints = lapply(seq_along(frame[["fingerprints"]]), function(i) {
        decode_frame_fingerprint(
          frame[["fingerprints"]][[i]],
          if (length(tool_frames) >= i) tool_frames[[i]] else NULL
        )
      })
    ))
  }
  if (is_null(frame[["fingerprint"]])) {
    return(frame)
  }
  list(
    required_variables = frame$required_variables,
    fingerprint = decode_frame_fingerprint(frame[["fingerprint"]], tool_frame)
  )
}

#' @noRd
decode_frame_fingerprint <- function(
  portable,
  tool_frame = NULL
) {
  tool_columns <- tool_frame$columns %||% list()
  class_by_name <- setNames(
    lapply(tool_columns, function(x) decode_chr(x$class)),
    vapply(tool_columns, function(x) decode_chr(x$name), character(1))
  )
  columns <- lapply(portable$columns, function(column) {
    name <- decode_chr(column$name)
    native_class <- class_by_name[[name]]
    list(
      name = name,
      type = native_class[[1]] %||% portable_type_to_r(column$type)
    )
  })
  source <- tool_frame$source
  hash <- tool_frame$hash
  fingerprint <- list(
    nrow = decode_num(portable$row_count),
    ncol = decode_num(portable$column_count),
    columns = columns
  )
  if (!is_null(source$value)) {
    fingerprint$name <- decode_chr(source$value)
  }
  if (!is_null(hash$value)) {
    fingerprint$hash <- decode_chr(hash$value)
  }
  fingerprint
}

#' @noRd
portable_type_to_r <- function(type) {
  switch(
    decode_chr(type),
    boolean = "logical",
    integer = "integer",
    number = "numeric",
    string = "character",
    categorical = "factor",
    ordered_categorical = "ordered",
    date = "Date",
    date_time = "POSIXct",
    duration = "difftime",
    binary = "raw",
    composite = "list",
    "tool_specific"
  )
}

#' Decode a per-stratum value: scalar, named vector, or data frame
#' @noRd
decode_value <- function(x) {
  rlang::local_error_call(caller_env())
  if (is_null(x) || (is.list(x) && length(x) == 0)) {
    return(NULL)
  }
  if (!is.list(x)) {
    return(x)
  }
  nms <- names(x)
  if (!is_null(nms) && all(nzchar(nms))) {
    return(unlist(x))
  }
  if (all(vapply(x, is.list, logical(1)))) {
    return(decode_rows(x))
  }
  unlist(x)
}

#' Decode a certainty-plan bridge spec (since design format 4)
#'
#' Shape checks only: the execute-time gates are the validators for what the
#' spec means against a frame, and they run for deserialized designs too.
#' The reader rejects a block that the gates could misread: missing columns,
#' wrong types, or sample sizes that are not positive whole numbers.
#' @noRd
decode_certainty_plan <- function(x, call = caller_env()) {
  rlang::local_error_call(call)
  if (is_null(x)) {
    return(NULL)
  }
  malformed <- function(what) {
    abort_samplyr(
      "Design file contains an invalid certainty plan: {what}.",
      class = "samplyr_error_design_file_malformed",
      call = call
    )
  }
  if (!is.list(x)) {
    malformed("not a plan block")
  }

  role <- decode_chr(x$role)
  if (is_null(role) || length(role) != 1 || !role %in% c("select", "take")) {
    malformed("unknown stage role")
  }
  strata_var <- decode_chr(x$strata_var)
  id_var <- decode_chr(x$id_var)
  if (
    is_null(strata_var) ||
      length(strata_var) != 1 ||
      !nzchar(strata_var) ||
      is_null(id_var) ||
      length(id_var) != 1 ||
      !nzchar(id_var)
  ) {
    malformed("the stratum and PSU id variables must be single names")
  }

  register <- decode_value(x$register)
  needed <- c("psu_id", "stratum", "N", "certainty", "take_2")
  if (
    !is.data.frame(register) ||
      !all(needed %in% names(register)) ||
      nrow(register) == 0
  ) {
    malformed("the register must have psu_id, stratum, N, certainty, take_2")
  }
  zoned <- "zone" %in% names(register)
  paired <- "variance_stratum" %in% names(register)
  register <- as.data.frame(
    register[, c(needed, if (zoned) "zone", if (paired) "variance_stratum")],
    stringsAsFactors = FALSE
  )
  register$stratum <- as.character(register$stratum)
  if (anyNA(register$psu_id) || anyDuplicated(register$psu_id)) {
    malformed("register PSU ids must be present and unique")
  }
  if (!is.logical(register$certainty) || anyNA(register$certainty)) {
    malformed("the register's certainty column must be logical")
  }
  if (
    !is.numeric(register$N) ||
      anyNA(register$N) ||
      any(!is.finite(register$N)) ||
      any(register$N <= 0)
  ) {
    malformed("register sizes must be positive and finite")
  }
  if (
    !is.numeric(register$take_2) ||
      anyNA(register$take_2) ||
      any(!is.finite(register$take_2)) ||
      any(register$take_2 < 1) ||
      any(register$take_2 != floor(register$take_2))
  ) {
    malformed("register take_2 values must be positive whole numbers")
  }
  # Stored as in the plan's normalized register, integer or not.
  register$N <- as.numeric(register$N)
  register$take_2 <- as.numeric(register$take_2)

  decode_named_counts <- function(v, what, allow_na = FALSE) {
    if (!is.list(v) || is_null(names(v)) || !all(nzchar(names(v)))) {
      malformed(paste(what, "must be named"))
    }
    out <- vapply(
      v,
      function(e) if (is_null(e)) NA_real_ else as.numeric(e),
      numeric(1)
    )
    bad <- if (allow_na) {
      !is.na(out) & (out < 1 | out != floor(out))
    } else {
      is.na(out) | out < 0 | out != floor(out)
    }
    if (any(bad)) {
      malformed(paste(what, "must contain whole numbers"))
    }
    out
  }
  n_psu_draw <- decode_named_counts(x$n_psu_draw, "n_psu_draw")
  take_2 <- decode_named_counts(x$take_2, "take_2", allow_na = TRUE)

  zone_m <- x$n_psu_per_zone
  if (zoned != !is_null(zone_m)) {
    malformed("zones and PSUs per zone must be recorded together")
  }
  if (zoned) {
    zone <- register$zone
    if (all(is.na(zone))) {
      zone <- as.integer(zone)
    }
    if (
      !is.numeric(zone) || any(!is.na(zone) & (zone < 1 | zone != floor(zone)))
    ) {
      malformed("register zones must be positive whole numbers or null")
    }
    register$zone <- as.integer(zone)
    if (!is.numeric(zone_m) || length(zone_m) != 1 || !zone_m %in% c(1, 2)) {
      malformed("a zoned plan must draw one or two PSUs per zone")
    }
  }
  if (paired != (zoned && identical(as.numeric(zone_m), 1))) {
    malformed(
      "variance strata are recorded exactly for a plan drawing one PSU per zone"
    )
  }
  if (paired) {
    group <- register$variance_stratum
    # A plan whose PSUs are all certain has no zones or variance strata.
    if (all(is.na(group))) {
      group <- as.integer(group)
    }
    if (
      !is.numeric(group) ||
        any(!is.na(group) & (group < 1 | group != floor(group)))
    ) {
      malformed(
        "register variance strata must be positive whole numbers or null"
      )
    }
    register$variance_stratum <- as.integer(group)
  }

  out <- list(
    role = role,
    register = register,
    n_psu_draw = n_psu_draw,
    take_2 = take_2,
    strata_var = strata_var,
    id_var = id_var,
    svyplan_version = decode_chr(x$svyplan_version)
  )
  if (zoned) {
    out$n_psu_per_zone <- as.integer(zone_m)
  }
  out
}

#' Rebuild a data frame from JSON row objects
#' @noRd
decode_rows <- function(rows) {
  rlang::local_error_call(caller_env())
  cols <- names(rows[[1]])
  # JSON objects are unordered, so each row is read by its names.
  consistent <- vapply(
    rows,
    function(row) {
      length(row) == length(cols) &&
        !anyDuplicated(names(row)) &&
        setequal(names(row), cols)
    },
    logical(1)
  )
  if (is_null(cols) || !all(consistent)) {
    abort_samplyr(
      "Design file contains a malformed table entry",
      class = "samplyr_error_design_file_malformed"
    )
  }
  values <- lapply(cols, function(col) {
    unlist(lapply(rows, function(row) row[[col]] %||% NA))
  })
  names(values) <- cols
  tibble::as_tibble(values)
}

#' @noRd
decode_chr <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  as.character(unlist(x))
}

#' A decoded vector, or NULL when empty, since an empty array spells null
#' @noRd
null_if_empty <- function(x) {
  if (length(x) == 0L) NULL else x
}

#' @noRd
decode_num <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  as.numeric(unlist(x))
}

#' @noRd
decode_reserve <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  if (identical(unlist(x), "Inf")) {
    return(Inf)
  }
  as.integer(decode_num(x))
}

#' @noRd
decode_flag <- function(x) {
  if (is_null(x)) {
    return(NULL)
  }
  as.logical(unlist(x))
}

#' Capture the implementation state that affects a sample realization
#' @noRd
capture_execution_environment <- function() {
  rng <- RNGkind()
  list(
    language = list(
      name = "R",
      version = as.character(getRversion())
    ),
    packages = list(
      samplyr = loaded_version("samplyr"),
      sondage = loaded_version("sondage"),
      svyplan = loaded_version("svyplan")
    ),
    rng = list(
      kind = unname(rng[[1]]),
      normal_kind = unname(rng[[2]]),
      sample_kind = unname(rng[[3]])
    )
  )
}

#' How to reproduce a sample built by more than one `execute()` call
#'
#' A receipt contains the final call only. That call requires the sample it ran
#' on, rebuilt from that sample's own receipt, and the final call's seed and
#' stages, which the receipt does contain. A continuation's final call starts
#' after stage 1. A new phase starts again at stage 1, on the earlier phase as
#' its frame. A direct `execute()` does not set the recorded RNG kind the way
#' `replay_design()` does, so the recipe names it.
#' @noRd
chained_replay_recipe <- function(seed, stages, rng = NULL, modified = FALSE) {
  stages <- as.integer(unlist(stages))
  stages_txt <- if (
    length(stages) > 1L &&
      identical(stages, seq(min(stages), max(stages)))
  ) {
    paste0(min(stages), ":", max(stages))
  } else if (length(stages) == 1L) {
    as.character(stages)
  } else {
    paste0("c(", paste(stages, collapse = ", "), ")")
  }
  continuation <- length(stages) > 0L && min(stages) > 1L
  call_txt <- if (continuation) {
    paste0(
      "execute(earlier, frame, seed = ",
      seed,
      ", stages = ",
      stages_txt,
      ")"
    )
  } else {
    paste0("execute(design, earlier, seed = ", seed, ")")
  }
  bullets <- c(
    "i" = if (continuation && modified) {
      "The sample this call continued, {.var earlier}, was modified after
       its execution, so no receipt rebuilds it. Keep that modified sample."
    } else if (continuation) {
      "Rebuild the sample this call continued, {.var earlier}, with
       {.fn replay_design} from its own receipt, written with
       {.fn write_design} before this call."
    } else {
      "Rebuild the earlier phase, {.var earlier}, with {.fn replay_design}
       from its own receipt, written with {.fn write_design} before this
       call."
    },
    "i" = paste0(
      "Then run this call again: {.code ",
      call_txt,
      "}",
      if (continuation) ", with the frame this call was given." else "."
    )
  )
  kind <- unlist(rng[c("kind", "normal_kind", "sample_kind")])
  if (length(kind) == 3L) {
    kind_txt <- paste0(
      "RNGkind(\"",
      kind[[1]],
      "\", \"",
      kind[[2]],
      "\", \"",
      kind[[3]],
      "\")"
    )
    bullets <- c(
      bullets,
      "i" = paste0(
        "{.fn execute} does not set the recorded RNG kind, as ",
        "{.fn replay_design} does. It was {.code ",
        kind_txt,
        "}."
      )
    )
  }
  list(bullets = bullets, seed = seed, stages = stages)
}

#' Write each number of a JSON text with the fewest digits that read back
#' to the same double
#'
#' The text comes from `toJSON(digits = I(17))`, which reads back exactly
#' but writes 0.1 as 0.10000000000000001. A number that 15 digits restore is
#' written as `toJSON(digits = NA)` writes it, the others with 16 digits or
#' as written. "Restore" means as jsonlite parses the text, the reader of a
#' design file. Strings are matched in full, so digits inside them are
#' unchanged.
#' @noRd
json_shortest_numbers <- function(json) {
  token <- paste0(
    "\"(?:[^\"\\\\]|\\\\.)*\"",
    "|-?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?"
  )
  at <- gregexpr(token, json, perl = TRUE)
  found <- regmatches(json, at)[[1]]
  long <- !startsWith(found, "\"") & nchar(gsub("[^0-9]", "", found)) > 15L
  if (!any(long)) {
    return(json)
  }
  # Equal as the reader parses them, which can differ from as.numeric().
  read_back <- function(x) {
    jsonlite::parse_json(
      paste0("[", paste(x, collapse = ","), "]"),
      simplifyVector = TRUE
    )
  }
  value <- read_back(found[long])
  text <- strsplit(
    gsub("^\\[|\\]$", "", jsonlite::toJSON(value, digits = NA)),
    ",",
    fixed = TRUE
  )[[1]]
  redo <- read_back(text) != value
  if (any(redo)) {
    text[redo] <- sprintf("%.16g", value[redo])
    redo <- redo & read_back(text) != value
  }
  text[redo] <- found[long][redo]
  found[long] <- text
  out <- as.character(json)
  regmatches(out, at) <- list(found)
  attributes(out) <- attributes(json)
  out
}

#' The version of a loaded package, written as `packageVersion()` writes it
#'
#' The loaded namespace is the code that runs. An update installed during
#' the session changes the version on disk, not that code.
#' @noRd
loaded_version <- function(pkg) {
  as.character(package_version(unname(getNamespaceVersion(pkg))))
}
