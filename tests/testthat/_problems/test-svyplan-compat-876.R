# Extracted from test-svyplan-compat.R:876

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "samplyr", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
set.seed(1193)
deff_frame <- data.frame(
  id = 1:200,
  stratum = rep(c("A", "B"), each = 100),
  cluster = rep(1:40, each = 5),
  income = rnorm(200, 50, 10),
  census_pop = rnorm(200, 100, 20)
)
fix_deff_disprop <- sampling_design() |>
  stratify_by(stratum) |>
  draw(n = c(A = 10, B = 40)) |>
  execute(deff_frame, seed = 1)
fix_deff_prop <- sampling_design() |>
  stratify_by(stratum, alloc = "proportional") |>
  draw(n = 50) |>
  execute(deff_frame, seed = 1)
fix_deff_srs <- sampling_design() |>
  draw(n = 50) |>
  execute(deff_frame, seed = 1)
fix_deff_strat_clust <- sampling_design() |>
  add_stage("psu") |>
  stratify_by(stratum) |>
  cluster_by(cluster) |>
  draw(n = c(A = 10, B = 10)) |>
  add_stage("ssu") |>
  draw(n = 3) |>
  execute(deff_frame, seed = 1)
fix_deff_clust <- sampling_design() |>
  add_stage("psu") |>
  cluster_by(cluster) |>
  draw(n = 20) |>
  add_stage("ssu") |>
  draw(n = 3) |>
  execute(deff_frame, seed = 1)
total_plans <- function() {
  list(
    n_prop = svyplan::n_prop(p = 0.3, moe = 0.05),
    n_mean = svyplan::n_mean(var = 4, moe = 0.2),
    power_prop = svyplan::power_prop(p1 = 0.3, p2 = 0.4, power = 0.8),
    n_multi = svyplan::n_multi(
      data.frame(name = c("a", "b"), p = c(0.2, 0.4), moe = 0.05)
    ),
    n_cluster = svyplan::n_cluster(
      stage_cost = c(500, 50),
      icc = 0.05,
      budget = 30000,
      unit_relvar = 1
    )
  )
}
plan_strata_frame <- function() {
  # PSUs of 30, above the plan's take of 14 per PSU.
  data.frame(
    ea = rep(sprintf("EA%03d", 1:400), each = 30),
    region = rep(c("north", "south", "east", "west"), each = 3000),
    grp = rep(c("x", "y", "z"), 4000),
    hh = 1:12000
  )
}
two_key_plan_frame <- function() {
  data.frame(
    stratum = c("North.Urban", "North.Rural", "South.Urban", "South.Rural"),
    region = c("North", "North", "South", "South"),
    residence = c("Urban", "Rural", "Urban", "Rural"),
    N = c(400, 600, 300, 700),
    sd = c(1, 1.2, 0.9, 1.1)
  )
}
two_key_element_frame <- function() {
  strata <- two_key_plan_frame()
  frame <- strata[
    rep(seq_len(nrow(strata)), strata$N),
    c("region", "residence")
  ]
  frame$id <- seq_len(nrow(frame))
  frame$cell <- paste(frame$region, frame$residence, sep = ".")
  frame
}

# test -------------------------------------------------------------------------
plan <- svyplan::n_alloc(two_key_plan_frame(), n = 200)
d <- as.data.frame(plan)
frame <- two_key_element_frame()
design <- sampling_design() |>
    stratify_by(region, residence) |>
    draw(n = plan)
expect_identical(design$stages[[1]]$strata$vars, c("region", "residence"))
expect_identical(
    design$stages[[1]]$draw_spec$n,
    data.frame(region = d$region, residence = d$residence, n = d$n_int)
  )
