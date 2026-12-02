# Extracted from test-capping-diagnostics.R:2141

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
absent_phc_frame <- function() {
  villages <- data.frame(
    district = rep(paste0("d", 1:4), each = 6),
    village = sprintf("v%02d", 1:24),
    phc = rep(c("PHC", "non-PHC"), 12)
  )
  villages$phc[villages$district == "d4"] <- "non-PHC"
  frame <- villages[rep(seq_len(nrow(villages)), each = 8), ]
  frame$compound <- seq_len(nrow(frame))
  rownames(frame) <- NULL
  frame
}
absent_phc_design <- function(n, districts = 4) {
  sampling_design() |>
    add_stage() |>
    cluster_by(district) |>
    draw(n = districts) |>
    add_stage() |>
    stratify_by(phc) |>
    cluster_by(village) |>
    draw(n = n)
}
capture_allocation <- function(expr) {
  found <- list()
  withCallingHandlers(
    force(expr),
    samplyr_message_allocation = function(m) {
      found[[length(found) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  found
}
strict_psu_design <- function(on_capped = "error") {
  sampling_design() |>
    add_stage("psu") |>
    cluster_by(psu) |>
    draw(n = 2) |>
    add_stage("unit") |>
    draw(n = 10, on_capped = on_capped)
}
inherited_region_frame <- function() {
  frame <- data.frame(
    region = rep(c("North", "South"), each = 40),
    psu = rep(1:8, each = 10),
    id = 1:80
  )
  # PSUs 1, 2 and 5 are wholly urban and PSU 3 wholly rural.
  frame$ur <- ifelse(
    frame$psu %in% c(1, 2, 5) | frame$id %% 2 == 0,
    "Urban",
    "Rural"
  )
  frame$ur[frame$psu == 3] <- "Rural"
  frame
}

# test -------------------------------------------------------------------------
frame <- data.frame(region = rep(c("{a}", "b"), c(3, 20)), y = 1:23)
texts <- character(0)
sample <- withCallingHandlers(
    execute(
      sampling_design() |>
        stratify_by(region, alloc = "proportional") |>
        draw(n = 30),
      frame,
      seed = 1
    ),
    message = function(m) {
      texts <<- c(texts, conditionMessage(m))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      texts <<- c(texts, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
expect_s3_class(sample, "tbl_sample")
expect_length(grep('"{a}"', texts, fixed = TRUE), 2L)
expect_error(
    validate_frame(
      sampling_design() |> stratify_by(`{z}`) |> draw(n = 1),
      frame
    ),
    "{z}",
    fixed = TRUE
  )
