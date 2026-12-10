## The built-in method table against its two independent sources

test_that("the built-in method table agrees with the method dictionary", {
  table <- builtin_method_table
  dictionary <- sampling_method_dictionary()
  expect_setequal(names(dictionary), table$method)
  entry <- dictionary[table$method]
  field <- function(name) unname(vapply(entry, `[[`, character(1), name))
  expect_identical(
    field("replacement"),
    paste0(table$replacement, "_replacement")
  )
  expect_identical(
    field("sample_size"),
    ifelse(table$fixed_size, "fixed", "random")
  )
  families <- c(
    equal_probability = "equal",
    probability_proportional_to_size = "pps",
    balanced = "balanced",
    spatially_balanced = "spatial"
  )
  expect_identical(unname(families[field("family")]), table$family)
})

test_that("the built-in method table agrees with sondage where sondage registers the method", {
  table <- builtin_method_table
  spec_of <- function(m) {
    tryCatch(
      sondage::method_spec(sondage_method_name(m)),
      error = function(e) NULL
    )
  }
  known <- Filter(function(m) !is.null(spec_of(m)), table$method)
  expect_identical(
    known,
    c(
      "bernoulli",
      "pps_brewer",
      "pps_cps",
      "pps_sampford",
      "pps_poisson",
      "pps_sps",
      "pps_pareto",
      "pps_multinomial",
      "pps_chromy",
      "pps_systematic_mr",
      "lpm2",
      "scps"
    )
  )
  for (m in known) {
    spec <- spec_of(m)
    row <- table[table$method == m, ]
    expect_identical(
      spec$type == "wr",
      row$replacement != "without",
      label = paste(m, "replacement")
    )
    expect_identical(
      canonical_method_type(spec$type) == "balanced_wor",
      row$family %in% c("balanced", "spatial"),
      label = paste(m, "balance")
    )
    expect_identical(spec$fixed_size, row$fixed_size, label = paste(m, "size"))
    expect_identical(spec$supports_prn, row$prn, label = paste(m, "prn"))
  }
})

test_that("a registered method's traits come from its draw spec", {
  traits <- method_traits(list(
    method = "pps_custom",
    method_type = "wr",
    method_fixed = TRUE,
    method_variance = "systematic"
  ))
  expect_identical(traits$replacement, "with")
  expect_identical(traits$fixed_size, TRUE)
  expect_false(traits$balanced)
  expect_true(traits$systematic)
  traits <- method_traits(list(
    method = "balanced_custom",
    method_type = "balanced",
    method_fixed = FALSE
  ))
  expect_identical(traits$replacement, "without")
  expect_identical(traits$fixed_size, FALSE)
  expect_true(traits$balanced)
})
