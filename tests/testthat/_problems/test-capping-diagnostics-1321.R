# Extracted from test-capping-diagnostics.R:1321

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
count_conditions <- function(expr, class) {
  n <- 0L
  withCallingHandlers(
    force(expr),
    condition = function(cnd) {
      if (inherits(cnd, class)) {
        n <<- n + 1L
      }
      if (inherits(cnd, "warning")) {
        invokeRestart("muffleWarning")
      }
      if (inherits(cnd, "message")) {
        invokeRestart("muffleMessage")
      }
    }
  )
  n
}
capture_capped <- function(expr) {
  events <- list()
  withCallingHandlers(
    force(expr),
    samplyr_warning_size_capped = function(w) {
      events[[length(events) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  events
}
short_psu_frame <- function() {
  sizes <- c(2, 3, 4, 50, 50, 50)
  data.frame(
    psu = rep(paste0("c", seq_along(sizes)), times = sizes),
    id = seq_len(sum(sizes))
  )
}
short_psu_design <- function(take = 10) {
  sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu) |>
    draw(n = length(unique(short_psu_frame()$psu))) |>
    add_stage("unit") |>
    draw(n = take)
}
many_pool_frame <- function(n_pools, small, big_size = 50, small_size = 2) {
  sizes <- rep(big_size, n_pools)
  sizes[seq_len(small)] <- small_size
  data.frame(
    psu = rep(sprintf("c%03d", seq_len(n_pools)), times = sizes),
    id = seq_len(sum(sizes))
  )
}
many_pool_design <- function(n_pools, take = 10) {
  sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu) |>
    draw(n = n_pools) |>
    add_stage("unit") |>
    draw(n = take)
}
capture_one <- function(expr, class) {
  found <- NULL
  withCallingHandlers(
    force(expr),
    condition = function(cnd) {
      if (inherits(cnd, class)) {
        found <<- cnd
      }
      if (inherits(cnd, "warning")) {
        invokeRestart("muffleWarning")
      }
      if (inherits(cnd, "message")) {
        invokeRestart("muffleMessage")
      }
    }
  )
  found
}
short_ea_frame <- function() {
  sizes <- c(rep(12, 38), 3, 3)
  frame <- data.frame(ea = rep(sprintf("e%02d", 1:40), sizes))
  frame$hh <- seq_len(nrow(frame))
  frame$sex <- rep(c("f", "m"), length.out = nrow(frame))
  frame
}
short_ea_design <- function(variant) {
  first <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 40) |>
    add_stage()
  switch(
    variant,
    cluster = first |> cluster_by(hh) |> draw(n = 5),
    stratify = first |> stratify_by(sex) |> draw(n = 3),
    both = first |> stratify_by(sex) |> cluster_by(hh) |> draw(n = 3),
    alloc = first |> stratify_by(sex, alloc = "proportional") |> draw(n = 5),
    census = first |> cluster_by(hh) |> draw(n = 20)
  )
}
one_household_pools <- function() {
  frame <- data.frame(ea = rep(sprintf("e%d", 1:6), each = 4))
  frame$hh <- seq_len(nrow(frame))
  frame
}
subsample_households <- function(...) {
  sampling_design() |>
    add_stage("EAs") |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage("Households") |>
    cluster_by(hh) |>
    draw(n = 2) |>
    add_stage("Subsample") |>
    draw(...)
}
capture_singletons <- function(expr) {
  found <- list()
  withCallingHandlers(
    force(expr),
    samplyr_message_singleton_pool = function(m) {
      found[[length(found) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  found
}

# test -------------------------------------------------------------------------
n_by_stratum <- c(A = 5, B = 20, C = 975)
frame <- data.frame(id = 1:1000, st = rep(names(n_by_stratum), n_by_stratum))
found <- capture_singletons(
    sampling_design() |>
      stratify_by(st, alloc = "proportional") |>
      draw(n = 50, min_n = 1) |>
      execute(frame, seed = 1)
  )
expect_length(found, 1L)
expect_identical(found[[1]]$payload$pool_keys, c("A", "B"))
expect_identical(found[[1]]$payload$n_singleton, 2L)
expect_identical(found[[1]]$stage, 1L)
expect_identical(found[[1]]$payload$alloc, "proportional")
expect_match(
    conditionMessage(found[[1]]),
    'with sizes from `alloc = "proportional"`',
    fixed = TRUE
  )
text <- cli::ansi_strip(conditionMessage(found[[1]]))
expect_length(gregexpr("(^|\n)(\u2139|i) ", text)[[1]], 1L)
expect_match(text, "variance_strata", fixed = TRUE)
expect_no_match(text, "needs two selections", fixed = TRUE)
expect_identical(found[[1]]$payload$n_singleton, 6L)
expect_length(found[[1]]$payload$pool_keys, 6L)
