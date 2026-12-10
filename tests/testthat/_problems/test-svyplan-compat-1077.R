# Extracted from test-svyplan-compat.R:1077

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
three_stage_frame <- function() {
  ea <- data.frame(stratum = rep(c("A", "B"), c(60, 120)))
  ea$ea <- paste0(
    ea$stratum,
    ave(seq_along(ea$stratum), ea$stratum, FUN = seq_along)
  )
  seg <- ea[rep(seq_len(nrow(ea)), each = 4), ]
  seg$seg <- paste(seg$ea, rep(1:4, nrow(ea)), sep = "-")
  hh <- seg[rep(seq_len(nrow(seg)), each = 20), ]
  hh$hh <- seq_len(nrow(hh))
  rownames(hh) <- NULL
  hh
}
three_stage_plan_frame <- function() {
  data.frame(
    stratum = c("A", "B"),
    N = c(4800, 9600),
    N_1 = c(60, 120),
    N_2 = c(240, 480),
    sd = c(10, 12),
    mean = c(50, 55),
    icc_1 = 0.05,
    icc_2 = 0.03,
    cost_1 = 300,
    cost_2 = 60,
    cost_3 = 10
  )
}
three_stage_design <- function(n1, n2, n3) {
  sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(ea) |>
    draw(n = n1) |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(seg) |>
    draw(n = n2) |>
    add_stage() |>
    stratify_by(stratum) |>
    draw(n = n3)
}
plan_field <- function(plan, col) {
  d <- as.data.frame(plan)
  stats::setNames(as.integer(d[[col]]), as.character(d$stratum))
}
realized_sizes <- function(s) {
  d <- as.data.frame(s)
  eas <- unique(d[c("stratum", "ea")])
  segs <- unique(d[c("stratum", "ea", "seg")])
  list(
    n_1 = c(table(eas$stratum)[c("A", "B")]),
    take_2 = c(tapply(segs$seg, segs$ea, length)),
    take_3 = c(tapply(d$hh, d$seg, length))
  )
}
sample_rows <- function(s) {
  d <- as.data.frame(s)
  d <- d[order(d$hh), c("hh", ".weight")]
  rownames(d) <- NULL
  d
}

# test -------------------------------------------------------------------------
classic <- svyplan::n_alloc(
    data.frame(stratum = c("X", "Y"), N = c(100, 200), sd = c(5, 10)),
    n = 50
  )
joint <- svyplan::n_alloc_joint(
    data.frame(stratum = c("X", "Y"), N = c(1000, 1800)),
    data.frame(stratum = c("X", "Y"), name = "y", p = c(0.5, 0.4)),
    targets = data.frame(name = "y", cv = 0.1)
  )
for (plan in list(classic, joint)) {
    expect_false(inherits(plan, "svyplan_n"))
    expect_true(is_svyplan_size(plan))
    expect_identical(coerce_svyplan_n(plan), plan_field(plan, "n_int"))
  }
