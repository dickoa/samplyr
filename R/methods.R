#' The built-in sampling methods and their traits
#'
#' One row per method, in the order the method lists below keep. `family` is
#' `equal`, `pps`, `balanced` or `spatial`; `replacement` is `without`, `with`
#' or `minimum`. The method dictionary JSON and `sondage::method_spec()` are
#' checked against this table by the tests.
#' @noRd
builtin_method_table <- data.frame(
  method = c(
    "srswor",
    "srswr",
    "systematic",
    "bernoulli",
    "pps_brewer",
    "pps_systematic",
    "pps_cps",
    "pps_sampford",
    "pps_poisson",
    "pps_sps",
    "pps_pareto",
    "pps_multinomial",
    "pps_chromy",
    "pps_systematic_mr",
    "cube",
    "lpm2",
    "scps",
    "cube_wr"
  ),
  family = c(
    rep("equal", 4L),
    rep("pps", 10L),
    "balanced",
    "spatial",
    "spatial",
    "balanced"
  ),
  replacement = c(
    "without",
    "with",
    "without",
    "without",
    rep("without", 7L),
    "with",
    "minimum",
    "minimum",
    rep("without", 3L),
    "with"
  ),
  fixed_size = c(
    TRUE,
    TRUE,
    TRUE,
    FALSE,
    rep(TRUE, 4L),
    FALSE,
    rep(TRUE, 9L)
  ),
  systematic = c(
    FALSE,
    FALSE,
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    rep(FALSE, 7L),
    TRUE,
    rep(FALSE, 4L)
  ),
  prn = c(
    TRUE,
    FALSE,
    FALSE,
    TRUE,
    rep(FALSE, 4L),
    TRUE,
    TRUE,
    TRUE,
    rep(FALSE, 5L),
    TRUE,
    FALSE
  )
)

#' The built-in methods whose row meets `condition`, in table order
#' @noRd
builtin_methods_where <- function(condition) {
  builtin_method_table$method[condition]
}

builtin_methods <- builtin_method_table$method

equal_prob_methods <- builtin_methods_where(
  builtin_method_table$family == "equal"
)

# Balanced with replacement: a unit takes the whole part of its expected
# hits, and the hits beyond it are balanced and can exceed one.
balanced_wr_methods <- builtin_methods_where(
  builtin_method_table$family == "balanced" &
    builtin_method_table$replacement == "with"
)

wr_methods <- builtin_methods_where(
  builtin_method_table$replacement == "with" &
    !builtin_methods %in% balanced_wr_methods
)

pmr_methods <- builtin_methods_where(
  builtin_method_table$replacement == "minimum"
)

multi_hit_methods <- builtin_methods_where(
  builtin_method_table$replacement != "without"
)

# Hits that depend on one another, which every export but the generalized
# replicates reads as drawn with replacement.
dependent_hit_methods <- c(pmr_methods, balanced_wr_methods)

pps_methods <- builtin_methods_where(builtin_method_table$family == "pps")

pps_wor_methods <- intersect(
  pps_methods,
  builtin_methods_where(
    builtin_method_table$replacement == "without"
  )
)

pps_wr_methods <- setdiff(pps_methods, pps_wor_methods)

# One random start walks the frame order, so pairs can have zero joint
# chance and the frame order can bias the variance approximation.
systematic_methods <- builtin_methods_where(builtin_method_table$systematic)

prn_methods <- builtin_methods_where(builtin_method_table$prn)

spatial_balanced_methods <- builtin_methods_where(
  builtin_method_table$family == "spatial"
)

balanced_methods <- builtin_methods_where(
  builtin_method_table$family %in%
    c("balanced", "spatial") &
    builtin_method_table$replacement == "without"
)

builtin_method_aliases <- c(balanced = "cube")

valid_builtin_methods <- c(builtin_methods, names(builtin_method_aliases))

jip_methods <- c(pps_methods, balanced_methods)

# Random-size Poisson methods require the Horvitz-Thompson Poisson variance.
rs_poisson_methods <- builtin_methods_where(!builtin_method_table$fixed_size)

# The variance families a registered method may declare that this version
# reads. sondage may know more, and a family outside this set is refused.
known_variance_families <- c(
  "srs",
  "pps_brewer",
  "poisson",
  "wr",
  "unsupported",
  "systematic",
  "balanced",
  "spatial",
  "pmr"
)

#' The traits of a stage's method, built-in or registered
#'
#' A registered method reads the fields its draw spec stores, a built-in one
#' its row of `builtin_method_table`. A draw spec never holds both, since
#' `draw()` resolves a built-in name first and `read_design()` refuses a
#' built-in name with registered fields.
#' @noRd
method_traits <- function(draw_spec) {
  type <- draw_spec$method_type
  if (is_null(type)) {
    return(builtin_traits[[draw_spec$method]] %||% unknown_method_traits)
  }
  list(
    registered = TRUE,
    replacement = switch(
      canonical_method_type(type),
      wor = ,
      balanced_wor = "without",
      wr = "with",
      NA_character_
    ),
    fixed_size = draw_spec$method_fixed %||% NA,
    balanced = is_balanced_type(type),
    systematic = identical(draw_spec$method_variance, "systematic")
  )
}

#' The traits of each built-in method, as `method_traits()` returns them
#' @noRd
builtin_traits <- stats::setNames(
  lapply(seq_along(builtin_methods), function(i) {
    list(
      registered = FALSE,
      replacement = builtin_method_table$replacement[[i]],
      fixed_size = builtin_method_table$fixed_size[[i]],
      balanced = builtin_method_table$family[[i]] %in% c("balanced", "spatial"),
      systematic = builtin_method_table$systematic[[i]]
    )
  }),
  builtin_methods
)

#' The traits of a name that is neither built-in nor registered
#' @noRd
unknown_method_traits <- list(
  registered = FALSE,
  replacement = NA_character_,
  fixed_size = NA,
  balanced = FALSE,
  systematic = FALSE
)

#' Return the public family prefix for a registered method
#' @noRd
custom_method_prefix <- function(method) {
  if (grepl("^pps_.+", method)) {
    return("pps")
  }
  if (grepl("^balanced_.+", method)) {
    return("balanced")
  }
  NULL
}

#' Normalize compatibility names to their canonical public form
#' @noRd
canonical_method_name <- function(method, method_type = NULL) {
  if (identical(method, "balanced")) {
    return("cube")
  }
  if (
    is_balanced_type(method_type) &&
      grepl("^pps_.+", method)
  ) {
    return(sub("^pps_", "balanced_", method))
  }
  method
}

#' Map a samplyr method name to its sondage registry name
#' @noRd
sondage_method_name <- function(method) {
  if (method %in% c("balanced", "cube", "cube_wr")) {
    return("cube")
  }
  sub("^(pps|balanced)_", "", method)
}

#' Check if a method is a custom registered method in sondage
#' @noRd
is_custom_method <- function(method) {
  if (is_null(custom_method_prefix(method))) {
    return(FALSE)
  }
  sondage_name <- sondage_method_name(method)
  sondage::is_registered_method(sondage_name)
}

#' Query metadata for a custom registered method
#' @return A list with type, fixed_size, supports_prn, or NULL.
#' @noRd
custom_method_spec <- function(method) {
  spec <- sondage::method_spec(sondage_method_name(method))
  spec$type <- canonical_method_type(spec$type)
  spec
}

#' The type of a registered method under its current name
#'
#' sondage names the balanced type without replacement "balanced_wor" and
#' still reads "balanced". A design stores the first, and both are read.
#' @noRd
canonical_method_type <- function(type) {
  if (identical(type, "balanced")) "balanced_wor" else type
}

#' Whether a registered method's type is the balanced one
#' @noRd
is_balanced_type <- function(type) {
  identical(canonical_method_type(type), "balanced_wor")
}

#' A systematic stage, built-in or registered with that variance family
#' @noRd
is_systematic_draw <- function(draw_spec) {
  method_traits(draw_spec)$systematic
}

#' Refuse a declared variance family this version of samplyr does not read
#'
#' A consumer that met an unknown family would fall back to inferring the
#' variance from the method's type, which can give a wrong variance with no
#' message. The family enters a design at `draw()` and from a design file.
#' @noRd
check_variance_family <- function(family, method, call = caller_env()) {
  if (is_null(family) || family %in% known_variance_families) {
    return(invisible(NULL))
  }
  abort_samplyr(
    c(
      "Method {.val {method}} declares the variance family {.val {family}},
       which this version of samplyr does not read.",
      "i" = "samplyr reads {.val {known_variance_families}}. A newer
             samplyr may read it, or register the method with one of
             these."
    ),
    class = "samplyr_error_unknown_variance_family",
    call = call
  )
}

#' Probabilities tier of a built-in method, NULL for non-built-ins
#' @noRd
builtin_method_probabilities <- function(method) {
  if (!method %in% builtin_methods) {
    return(NULL)
  }
  sampling_method_dictionary()[[method]]$probability_quality
}

#' Fingerprint of a registered method's implementation
#'
#' Hashes the deparsed formals and body of `sample_fn` and `joint_fn`. The
#' enclosing environment is not covered. NULL for built-ins.
#' @noRd
method_implementation_hash <- function(spec) {
  if (is_null(spec$sample_fn)) {
    return(NULL)
  }
  fingerprint_fn <- function(f) {
    if (is_null(f)) {
      return(NULL)
    }
    list(deparse(formals(f)), deparse(body(f)))
  }
  rlang::hash(list(
    sample_fn = fingerprint_fn(spec$sample_fn),
    joint_fn = fingerprint_fn(spec$joint_fn)
  ))
}

#' Refuse a method whose selection probabilities are unknown
#' @noRd
abort_unknown_probabilities <- function(method, call = rlang::caller_env()) {
  abort_samplyr(
    c(
      "Method {.val {method}} declares its selection probabilities
       unknown, so design weights cannot be computed.",
      "i" = "samplyr weights samples by the inverse of their inclusion
             probability or expected hit count. A method whose true
             selection expectations are unknown cannot produce them.",
      "i" = "Declare {.code probabilities = \"exact\"} or
             {.code \"approximate\"} at registration if the method
             honors the {.arg pik} it receives, or draw with sondage
             directly for an unweighted selection."
    ),
    class = "samplyr_error_unknown_probabilities",
    call = call
  )
}

#' Check if method is WOR (built-in or registered)
#' @noRd
is_wor_method <- function(draw_spec) {
  !method_traits(draw_spec)$replacement %in% c("with", "minimum")
}

#' Check if method is a multi-hit method (built-in or registered)
#' @noRd
is_multi_hit_method <- function(draw_spec) {
  method_traits(draw_spec)$replacement %in% c("with", "minimum")
}

#' Check if a method draws a random number of units
#' @noRd
is_random_size_method <- function(draw_spec) {
  identical(method_traits(draw_spec)$fixed_size, FALSE)
}

#' Check if a method belongs to the balanced family
#' @noRd
is_balanced_method <- function(draw_spec) {
  method_traits(draw_spec)$balanced
}

#' @noRd
sampling_method_dictionary <- local({
  dictionary <- NULL
  function() {
    if (is_null(dictionary)) {
      registry <- jsonlite::fromJSON(
        system.file(
          "schema",
          "sampling-methods-v2.json",
          package = "samplyr",
          mustWork = TRUE
        ),
        simplifyVector = FALSE
      )
      dictionary <<- setNames(
        registry$methods,
        vapply(
          registry$methods,
          function(x) x$implementations$samplyr,
          character(1)
        )
      )
    }
    dictionary
  }
})
