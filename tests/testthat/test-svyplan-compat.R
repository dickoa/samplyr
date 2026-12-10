test_that("draw accepts svyplan_n from n_prop", {
  n_obj <- svyplan::n_prop(p = 0.5, moe = 0.1)
  design <- sampling_design() |> draw(n = n_obj)
  frame <- data.frame(id = seq_len(500))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), as.integer(n_obj))
})

test_that("draw accepts svyplan_n from n_mean", {
  n_obj <- svyplan::n_mean(var = 100, moe = 5)
  design <- sampling_design() |> draw(n = n_obj)
  frame <- data.frame(id = seq_len(500))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), as.integer(n_obj))
})

test_that("draw accepts svyplan_n from n_multi", {
  targets <- data.frame(
    name = c("a", "b"),
    p = c(0.3, 0.1),
    moe = c(0.05, 0.03)
  )
  n_obj <- svyplan::n_multi(targets)
  design <- sampling_design() |> draw(n = n_obj)
  frame <- data.frame(id = seq_len(500))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), as.integer(n_obj))
})

test_that("draw accepts svyplan_power from power_prop", {
  n_obj <- svyplan::power_prop(p1 = 0.5, p2 = 0.6, power = 0.8)
  n_int <- as.integer(n_obj)
  design <- sampling_design() |> draw(n = n_obj)
  frame <- data.frame(id = seq_len(n_int + 100))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), n_int)
})

test_that("draw accepts svyplan_power from power_mean", {
  n_obj <- svyplan::power_mean(effect = 5, var = 200)
  design <- sampling_design() |> draw(n = n_obj)
  frame <- data.frame(id = seq_len(500))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), as.integer(n_obj))
})

test_that("draw accepts svyplan_cluster from n_cluster", {
  cl_obj <- svyplan::n_cluster(
    stage_cost = c(500, 50),
    icc = 0.05,
    budget = 100000,
    unit_relvar = 1
  )
  n_int <- prod(as.integer(cl_obj))
  design <- sampling_design() |> draw(n = cl_obj)
  frame <- data.frame(id = seq_len(n_int + 100))
  result <- execute(design, frame, seed = 1)
  expect_equal(nrow(result), n_int)
})

test_that("draw accepts svyplan n_alloc with per-stratum allocation", {
  alloc_frame <- data.frame(
    stratum = c("A", "B", "C"),
    N = c(200, 300, 500),
    sd = c(10, 15, 8)
  )
  alloc_obj <- svyplan::n_alloc(alloc_frame, n = 100, alloc = "neyman")
  n_expected <- alloc_obj$detail$n_int

  frame <- data.frame(
    id = seq_len(1000),
    stratum = rep(c("A", "B", "C"), times = c(200, 300, 500))
  )
  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = alloc_obj) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), sum(n_expected))
  for (i in seq_along(alloc_frame$stratum)) {
    lbl <- alloc_frame$stratum[i]
    expect_equal(sum(result$stratum == lbl), n_expected[i])
  }
})

test_that("coerce_svyplan_n returns named vector for n_alloc", {
  alloc_frame <- data.frame(
    stratum = c("X", "Y"),
    N = c(100, 200),
    sd = c(5, 10)
  )
  alloc_obj <- svyplan::n_alloc(alloc_frame, n = 50, alloc = "neyman")
  result <- samplyr:::coerce_svyplan_n(alloc_obj)

  expect_type(result, "integer")
  expect_named(result, c("X", "Y"))
  expect_equal(sum(result), 50L)
})

test_that("n_alloc with alloc in stratify_by errors", {
  alloc_frame <- data.frame(
    stratum = c("A", "B"),
    N = c(100, 200),
    sd = c(5, 10)
  )
  alloc_obj <- svyplan::n_alloc(alloc_frame, n = 50, alloc = "neyman")

  expect_error(
    sampling_design() |>
      stratify_by(stratum, alloc = "proportional") |>
      draw(n = alloc_obj),
    class = "samplyr_error_alloc_named_n_with_alloc"
  )
})

test_that("non-svyplan n values pass through unchanged", {
  expect_equal(samplyr:::coerce_svyplan_n(50L), 50L)
  expect_equal(samplyr:::coerce_svyplan_n(50), 50)
  df <- data.frame(stratum = "A", n = 10)
  expect_identical(samplyr:::coerce_svyplan_n(df), df)
})

test_that("svyplan prec_prop round-trip preserves n", {
  s <- svyplan::n_prop(p = 0.3, moe = 0.05)
  p <- svyplan::prec_prop(s)
  s2 <- svyplan::n_prop(p)
  expect_equal(as.integer(s), as.integer(s2))
})

test_that("svyplan n_prop with resp_rate inflates sample size", {
  n_base <- svyplan::n_prop(p = 0.3, moe = 0.05)
  n_resp <- svyplan::n_prop(p = 0.3, moe = 0.05, resp_rate = 0.8)
  expect_true(as.integer(n_resp) > as.integer(n_base))
})

test_that("svyplan predict returns sensitivity data frame", {
  x <- svyplan::n_prop(p = 0.3, moe = 0.05, deff = 1.5)
  result <- predict(x, data.frame(deff = c(1.0, 2.0)))
  expect_s3_class(result, "data.frame")
  expect_true(nrow(result) == 2)
  expect_true("n" %in% names(result))
})

test_that("strata_bound + predict + n_h workflow", {
  set.seed(1)
  x <- rlnorm(500, 5, 1.2)
  bounds <- svyplan::strata_bound(
    x,
    n_strata = 3,
    method = "cumrootf",
    cv = 0.05
  )
  labels <- paste0("S", 1:3)

  frame <- data.frame(id = seq_len(500), revenue = x)
  frame$stratum <- predict(bounds, frame$revenue, labels = labels)

  n_alloc <- setNames(as.data.frame(bounds)$n, labels)

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = n_alloc) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), sum(n_alloc))
  expect_true(all(labels %in% result$stratum))
  for (lbl in labels) {
    expect_equal(sum(result$stratum == lbl), n_alloc[[lbl]])
  }
})

set.seed(1193)
deff_frame <- data.frame(
  id = 1:200,
  stratum = rep(c("A", "B"), each = 100),
  cluster = rep(1:40, each = 5),
  income = rnorm(200, 50, 10),
  census_pop = rnorm(200, 100, 20)
)

# Disproportionate stratified: w_A = 100/10 = 10, w_B = 100/40 = 2.5
fix_deff_disprop <- sampling_design() |>
  stratify_by(stratum) |>
  draw(n = c(A = 10, B = 40)) |>
  execute(deff_frame, seed = 1)

# Proportional stratified: equal weights
fix_deff_prop <- sampling_design() |>
  stratify_by(stratum, alloc = "proportional") |>
  draw(n = 50) |>
  execute(deff_frame, seed = 1)

# SRSWOR: equal weights, no strata
fix_deff_srs <- sampling_design() |>
  draw(n = 50) |>
  execute(deff_frame, seed = 1)

# Two-stage: stratified + clustered
fix_deff_strat_clust <- sampling_design() |>
  add_stage("psu") |>
  stratify_by(stratum) |>
  cluster_by(cluster) |>
  draw(n = c(A = 10, B = 10)) |>
  add_stage("ssu") |>
  draw(n = 3) |>
  execute(deff_frame, seed = 1)

# Two-stage: clustered only (no strata)
fix_deff_clust <- sampling_design() |>
  add_stage("psu") |>
  cluster_by(cluster) |>
  draw(n = 20) |>
  add_stage("ssu") |>
  draw(n = 3) |>
  execute(deff_frame, seed = 1)

test_that("design_effect dispatches on tbl_sample", {
  deff <- design_effect(fix_deff_disprop)
  expect_type(deff, "double")
  expect_s3_class(deff, "svyplan_deff")
  expect_true(deff >= 1)
})

test_that("samplyr re-exports the svyplan planning generics", {
  expect_identical(samplyr::design_effect, svyplan::design_effect)
  expect_identical(samplyr::effective_n, svyplan::effective_n)
  expect_identical(samplyr::varcomp, svyplan::varcomp)
})

test_that("effective_n dispatches on tbl_sample", {
  eff <- effective_n(fix_deff_disprop)
  expect_type(eff, "double")
  expect_true(eff > 0)
  expect_true(eff <= nrow(fix_deff_disprop))
})

test_that("design_effect.tbl_sample matches Kish formula", {
  w <- fix_deff_disprop$.weight
  kish_deff <- length(w) / (sum(w)^2 / sum(w^2))
  expect_equal(as.double(design_effect(fix_deff_disprop)), kish_deff)
})

test_that("effective_n.tbl_sample matches Kish formula", {
  w <- fix_deff_disprop$.weight
  kish_eff <- sum(w)^2 / sum(w^2)
  expect_equal(effective_n(fix_deff_disprop), kish_eff)
})

test_that("design_effect.tbl_sample errors without .weight", {
  no_weight <- fix_deff_srs
  no_weight[[".weight"]] <- NULL
  expect_error(
    design_effect(no_weight),
    "\\.weight",
    class = "samplyr_error_modified_sample"
  )
})

test_that("SRSWOR gives deff = 1 and effective_n = n", {
  expect_equal(as.double(design_effect(fix_deff_srs)), 1)
  expect_equal(effective_n(fix_deff_srs), 50)
})

test_that("stratified proportional gives deff = 1", {
  expect_equal(as.double(design_effect(fix_deff_prop)), 1)
  expect_equal(effective_n(fix_deff_prop), nrow(fix_deff_prop))
})

test_that("stratified disproportionate Kish deff matches formula", {
  # Weights 10 (x10) and 2.5 (x40): eff_n = 200^2 / 1250 = 32, deff = 50 / 32
  expect_equal(as.double(design_effect(fix_deff_disprop)), 1.5625)
  expect_equal(effective_n(fix_deff_disprop), 32)
})

test_that("summary.tbl_sample reports deff correctly", {
  out <- capture.output(summary(fix_deff_disprop))
  expect_true(any(grepl("DEFF", out)))
})

test_that("svyplan_cluster feeds both stages of a clustered design", {
  cl <- svyplan::n_cluster(
    cv = 0.05,
    icc = 0.05,
    unit_relvar = 1,
    stage_cost = c(500, 50)
  )
  frame <- data.frame(
    ea = rep(sprintf("EA%03d", 1:200), each = 20),
    hh = 1:4000
  )
  res <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = cl) |>
    add_stage() |>
    draw(n = cl) |>
    execute(frame, seed = 1)
  stages <- as.integer(cl)
  expect_equal(length(unique(res$ea)), stages[[1]])
  expect_equal(nrow(res), prod(stages))
})

test_that("svyplan_cluster keeps the operational total in a flat design", {
  cl <- svyplan::n_cluster(
    cv = 0.05,
    icc = 0.05,
    unit_relvar = 1,
    stage_cost = c(500, 50)
  )
  total <- prod(as.integer(cl))
  frame <- data.frame(id = seq_len(total + 100))
  res <- sampling_design() |> draw(n = cl) |> execute(frame, seed = 1)
  expect_equal(nrow(res), total)
})

test_that("svyplan_cluster errors past its planned stages", {
  cl <- svyplan::n_cluster(
    cv = 0.05,
    icc = 0.05,
    unit_relvar = 1,
    stage_cost = c(500, 50)
  )
  expect_error(
    sampling_design() |>
      cluster_by(ea) |>
      draw(n = 10) |>
      add_stage() |>
      draw(n = 5) |>
      add_stage() |>
      draw(n = cl),
    class = "samplyr_error_svyplan_stage"
  )
})

test_that("stratified two-stage n_alloc plan feeds both stages", {
  fr <- data.frame(
    stratum = c("North", "South"),
    N = c(2000, 2000),
    sd = c(14, 16),
    mean = c(58, 62),
    icc_1 = c(0.04, 0.06),
    cost_1 = c(400, 550),
    cost_2 = c(45, 60)
  )
  plan <- svyplan::n_alloc(fr, cv = 0.02)
  d <- as.data.frame(plan)

  frame <- data.frame(
    region = rep(c("North", "South"), each = 2000),
    ea = rep(sprintf("EA%03d", 1:200), each = 20),
    hh = 1:4000
  )
  res <- sampling_design() |>
    stratify_by(region) |>
    cluster_by(ea) |>
    draw(n = plan) |>
    add_stage() |>
    stratify_by(region) |>
    draw(n = plan) |>
    execute(frame, seed = 2)

  eas <- unique(res[, c("ea", "region")])
  expect_equal(
    as.integer(table(eas$region)[d$stratum]),
    d$n_1_int
  )
  take <- as.integer(d$take_2_int)
  expect_equal(
    as.integer(table(res$region)[d$stratum]),
    d$n_1_int * take
  )

  # Without the repeated stratification the takes have nothing to match.
  err <- expect_error(
    sampling_design() |>
      stratify_by(region) |>
      cluster_by(ea) |>
      draw(n = plan) |>
      add_stage() |>
      draw(n = plan),
    class = "samplyr_error_alloc_invalid_input_type"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(
    msg,
    "This svyplan plan gives a sample size for each",
    fixed = TRUE
  )
  expect_match(msg, "`stratify_by(region)`", fixed = TRUE)
})

test_that("n_multi domain plans become per-domain data frames", {
  tg <- data.frame(
    name = "stunting",
    domain = c("urban", "rural"),
    p = c(0.25, 0.35),
    cv = 0.08
  )
  nm <- svyplan::n_multi(tg, domains = "domain")
  frame <- data.frame(
    domain = rep(c("urban", "rural"), each = 1000),
    id = 1:2000
  )
  res <- sampling_design() |>
    stratify_by(domain) |>
    draw(n = nm) |>
    execute(frame, seed = 1)
  expected <- setNames(as.integer(ceiling(nm$domains$.n)), nm$domains$domain)
  expect_equal(as.integer(table(res$domain)[names(expected)]), unname(expected))
})

test_that("cluster domain plans feed both stages", {
  skip_if_slow()
  tg <- data.frame(
    name = "stunting",
    domain = c("urban", "rural"),
    p = c(0.25, 0.35),
    cv = 0.08,
    icc_1 = 0.05
  )
  nm <- svyplan::n_cluster(
    tg,
    domains = "domain",
    stage_cost = c(500, 50)
  )
  frame <- data.frame(
    domain = rep(c("urban", "rural"), each = 3000),
    ea = rep(sprintf("EA%03d", 1:300), each = 20),
    hh = 1:6000
  )
  drawn <- function(plan) {
    res <- sampling_design() |>
      stratify_by(domain) |>
      cluster_by(ea) |>
      draw(n = plan) |>
      add_stage() |>
      stratify_by(domain) |>
      draw(n = plan) |>
      execute(frame, seed = 2)
    eas <- unique(as.data.frame(res)[c("ea", "domain")])
    list(
      psu = c(table(eas$domain)[c("urban", "rural")]),
      take = c(table(res$domain)[c("urban", "rural")]) /
        c(table(eas$domain)[c("urban", "rural")])
    )
  }

  # The whole design svyplan rounds within each domain's budget, matched
  # on the domain rather than the row.
  whole <- nm$domains[2:1, c("domain", "stage_1", "stage_2")]
  whole$stage_1 <- floor(whole$stage_1)
  whole$stage_2 <- floor(whole$stage_2)
  nm$operational$domains <- whole
  continuous <- nm$domains[match(c("urban", "rural"), nm$domains$domain), ]
  expect_true(all(floor(continuous$stage_1) < continuous$stage_1))
  expect_equal(
    drawn(nm),
    list(
      psu = c(
        urban = floor(continuous$stage_1[1]),
        rural = floor(continuous$stage_1[2])
      ),
      take = c(
        urban = floor(continuous$stage_2[1]),
        rural = floor(continuous$stage_2[2])
      )
    )
  )

  # A plan without the whole design rounds the continuous sizes up.
  nm$operational$domains <- NULL
  expect_equal(
    drawn(nm),
    list(
      psu = c(
        urban = ceiling(continuous$stage_1[1]),
        rural = ceiling(continuous$stage_1[2])
      ),
      take = c(
        urban = ceiling(continuous$stage_2[1]),
        rural = ceiling(continuous$stage_2[2])
      )
    )
  )
})

test_that("named n without stage strata gets a targeted error", {
  expect_error(
    sampling_design() |>
      cluster_by(ea) |>
      draw(n = 10) |>
      add_stage() |>
      draw(n = c(North = 6, South = 7)),
    "requires stratification at this stage",
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("named n with crossed strata errors at draw time", {
  expect_error(
    sampling_design() |>
      stratify_by(region, phc) |>
      draw(n = c(yes = 1, no = 2)),
    "single stratification variable",
    class = "samplyr_error_alloc_invalid_input_type"
  )
})

test_that("cluster-mode alloc plan requires cluster_by at stage 1", {
  fr <- data.frame(
    stratum = c("A", "B"),
    N = c(2000, 2000),
    sd = c(14, 16),
    mean = c(58, 62),
    icc_1 = c(0.04, 0.06),
    cost_1 = c(400, 550),
    cost_2 = c(45, 60)
  )
  plan <- svyplan::n_alloc(fr, cv = 0.02)
  expect_error(
    sampling_design() |> stratify_by(region) |> draw(n = plan),
    class = "samplyr_error_svyplan_clustered_plan"
  )
})

test_that("cluster-mode alloc plan draws PSUs from an EA-level frame", {
  fr <- data.frame(
    stratum = c("North", "South"),
    N = c(2000, 2000),
    sd = c(14, 16),
    mean = c(58, 62),
    icc_1 = c(0.04, 0.06),
    cost_1 = c(400, 550),
    cost_2 = c(45, 60)
  )
  plan <- svyplan::n_alloc(fr, cv = 0.02)
  d <- as.data.frame(plan)

  ea_frame <- data.frame(
    region = rep(c("North", "South"), each = 100),
    ea_id = 1:200,
    households = 20
  )
  res <- sampling_design() |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = plan) |>
    execute(ea_frame, seed = 3)
  expect_equal(
    as.integer(table(res$region)[d$stratum]),
    d$n_1_int
  )
})

## Certainty-aware alloc plans

# A plan solved with a psu register takes its certainty PSUs whole. Only a
# clustered, stratified stage 1 fields it (test-certainty-bridge.R), and every
# other context refuses. The fixtures live in helper-certainty.R.

test_that("a certainty-aware alloc plan is refused as an unclustered stage size", {
  plan <- certainty_plan_fixture()
  expect_false(is.null(plan$params$psu))
  expect_true(any(plan$psu$certainty))
  expect_error(
    sampling_design() |> stratify_by(stratum) |> draw(n = plan),
    class = "samplyr_error_svyplan_certainty_plan"
  )
})

test_that("a certainty-aware alloc plan is bridged at a clustered stage 1", {
  plan <- certainty_plan_fixture()
  d <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N)
  expect_false(is.null(d$stages[[1]]$draw_spec$certainty_plan))
  expect_equal(
    unname(d$stages[[1]]$draw_spec$n),
    unname(plan$detail$n_psu_certain + plan$detail$n_psu_draw)
  )
})

test_that("a certainty-aware alloc plan is refused at stage 2", {
  plan <- certainty_plan_fixture()
  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      cluster_by(psu_id) |>
      draw(n = 5, method = "pps_systematic", mos = N) |>
      add_stage() |>
      draw(n = plan),
    class = "samplyr_error_svyplan_certainty_plan"
  )
})

test_that("a certainty plan stripped of its register is still refused", {
  plan <- certainty_plan_fixture()
  plan$params$psu <- NULL
  # A register fit also reports n_1_int, so only the certainty split tells
  # it from an ordinary two-stage allocation.
  expect_true("n_1_int" %in% names(as.data.frame(plan)))
  expect_error(
    coerce_svyplan_n(plan, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_certainty_plan"
  )
  expect_error(
    sampling_design() |> stratify_by(stratum) |> draw(n = plan),
    class = "samplyr_error_svyplan_certainty_plan"
  )
})

test_that("an n_twophase() plan drives a two-phase design by subsampling fraction", {
  skip_if_slow()
  skip_if_not_installed("survey")
  frame <- data.frame(
    stratum = c("A", "B", "C"),
    N = c(4000, 3000, 3000),
    sd = c(12, 25, 8),
    mean = c(40, 70, 35),
    unit_cost = c(2, 5, 1)
  )
  plan <- svyplan::n_twophase(
    transform(frame, share = N / sum(N), N = NULL),
    phase1_cost = 1,
    budget = 20000,
    N = sum(frame$N)
  )
  pop <- data.frame(
    unit_id = seq_len(sum(frame$N)),
    stratum = rep(frame$stratum, frame$N)
  )

  phase1 <- sampling_design() |>
    cluster_by(unit_id) |>
    draw(n = plan$operational$n[["n_phase1"]]) |>
    execute(pop, seed = 11)
  expect_equal(nrow(phase1), plan$operational$n[["n_phase1"]])

  # nu is a share of what phase 1 found, so phase 2 draws by fraction
  nu <- setNames(plan$detail$nu, plan$detail$stratum)
  phase2 <- sampling_design() |>
    stratify_by(stratum) |>
    cluster_by(unit_id) |>
    draw(frac = nu) |>
    execute(phase1, seed = 12)

  screened <- table(phase1$stratum)[names(nu)]
  taken <- table(phase2$stratum)[names(nu)]
  expect_equal(as.integer(taken), as.integer(ceiling(nu * screened)))

  # weights compound across the phases back to the frame
  expect_equal(sum(phase2$.weight), nrow(pop))

  # and the pair exports as a two-phase design, not a single-phase one
  des <- as_svydesign(phase2)
  expect_s3_class(des, "twophase2")
})

test_that("a two-phase design with no declared identifier exports", {
  skip_if_not_installed("survey")
  pop <- data.frame(
    unit_id = 1:2000,
    stratum = rep(c("A", "B"), each = 1000),
    y = rep(c(3, 8), each = 1000) + (1:2000) %% 7
  )
  phase1 <- sampling_design() |>
    draw(n = 400) |>
    execute(pop, seed = 3)
  phase2 <- sampling_design() |>
    stratify_by(stratum) |>
    draw(frac = c(A = 0.5, B = 0.25)) |>
    execute(phase1, seed = 4)
  # Neither phase declares a unit, so the phases link by row position.
  got <- survey::svytotal(~y, as_svydesign(phase2))

  # The same double sampling for stratification, built with survey.
  df1 <- as.data.frame(phase1)
  df1$in2 <- df1$unit_id %in% phase2$unit_id
  df1$n_pop <- 2000
  df1$n_stratum <- ave(df1$y, df1$stratum, FUN = length)
  want <- survey::svytotal(
    ~y,
    survey::twophase(
      id = list(~1, ~1),
      strata = list(NULL, ~stratum),
      data = df1,
      subset = ~in2,
      fpc = list(~n_pop, ~n_stratum)
    )
  )
  expect_equal(as.numeric(coef(got)), as.numeric(coef(want)), tolerance = 1e-10)
  expect_equal(
    as.numeric(survey::SE(got)),
    as.numeric(survey::SE(want)),
    tolerance = 1e-10
  )
})

## A plan's single size at a stratified stage

# Without `alloc`, a scalar `n` is taken in every stratum, but a plan's size is
# a total for the stage (or per PSU, one level down).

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

test_that("a plan's size at a stratified stage without alloc is refused", {
  plans <- total_plans()
  expect_identical(
    names(plans),
    c("n_prop", "n_mean", "power_prop", "n_multi", "n_cluster")
  )
  for (name in names(plans)) {
    expect_error(
      sampling_design() |> stratify_by(region) |> draw(n = plans[[name]]),
      class = "samplyr_error_svyplan_total_per_stratum",
      label = name
    )
    expect_error(
      sampling_design() |>
        stratify_by(region) |>
        cluster_by(ea) |>
        draw(n = plans[[name]]),
      class = "samplyr_error_svyplan_total_per_stratum",
      label = paste(name, "clustered")
    )
  }

  # One level down, a per-PSU take split by strata inside each PSU.
  expect_error(
    sampling_design() |>
      cluster_by(ea) |>
      draw(n = 10) |>
      add_stage() |>
      stratify_by(grp) |>
      draw(n = plans$n_cluster),
    class = "samplyr_error_svyplan_total_per_stratum"
  )
})

test_that("strata cannot be added after a plan's size was drawn", {
  # draw() reads the stage's strata when it is called.
  expect_error(
    sampling_design() |>
      draw(n = svyplan::n_prop(p = 0.3, moe = 0.05)) |>
      stratify_by(region),
    class = "samplyr_error_stage_closed"
  )
})

test_that("with alloc a plan's size is the stage total", {
  skip_if_slow()
  plans <- total_plans()
  frame <- plan_strata_frame()
  for (name in setdiff(names(plans), "n_cluster")) {
    s <- sampling_design() |>
      stratify_by(region, alloc = "proportional") |>
      draw(n = plans[[name]]) |>
      execute(frame, seed = 1)
    expect_identical(nrow(s), as.integer(plans[[name]]), label = name)
  }

  cl <- plans$n_cluster
  stages <- as.integer(cl)
  s <- sampling_design() |>
    stratify_by(region, alloc = "proportional") |>
    cluster_by(ea) |>
    draw(n = cl) |>
    add_stage() |>
    stratify_by(grp, alloc = "proportional") |>
    draw(n = cl) |>
    execute(frame, seed = 1)
  expect_identical(length(unique(s$ea)), stages[[1]])
  expect_identical(nrow(s), as.integer(prod(stages)))
})

test_that("the plain size a refusal suggests is taken in every stratum", {
  plan <- svyplan::n_prop(p = 0.3, moe = 0.05)
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(n = as.integer(plan)) |>
    execute(plan_strata_frame(), seed = 1)
  expect_identical(nrow(s), 4L * as.integer(plan))
})

test_that("a joint-target cluster plan fields its fixed take at stage 2", {
  frame <- data.frame(
    stratum = c("a", "b"),
    N = c(20000, 8000),
    N_1 = c(400, 160),
    take_2 = c(12, 8),
    cost_1 = 400,
    cost_2 = 40
  )
  measures <- data.frame(
    stratum = c("a", "b"),
    name = "y",
    p = 0.3,
    icc_1 = 0.05
  )
  plan <- svyplan::n_alloc_joint(
    frame,
    measures,
    targets = data.frame(name = "y", cv = 0.08)
  )
  expect_identical(plan$detail$take_2_int, plan$detail$take_2)
  expect_identical(
    coerce_svyplan_n(plan, stage_index = 2L),
    c(a = 12L, b = 8L)
  )
  expect_identical(
    coerce_svyplan_n(plan, stage_index = 1L, clustered = TRUE),
    stats::setNames(as.integer(as.data.frame(plan)$n_1_int), c("a", "b"))
  )
})

## Plans on several stratification variables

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

test_that("a plan carrying the strata columns fields a two-variable stage", {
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
  expect_match(
    paste(capture.output(print(design)), collapse = "\n"),
    "region, residence",
    fixed = TRUE
  )

  s <- execute(design, frame, seed = 3)
  pasted <- sampling_design() |>
    stratify_by(cell) |>
    draw(n = stats::setNames(d$n_int, d$stratum)) |>
    execute(frame, seed = 3)
  got <- table(paste(s$region, s$residence, sep = "."))
  expect_identical(as.integer(got[d$stratum]), as.integer(d$n_int))
  expect_identical(
    as.integer(table(pasted$cell)[d$stratum]),
    as.integer(got[d$stratum])
  )
})

test_that("a two-stage plan keys both stages on the strata columns", {
  skip_if_slow()
  fr <- data.frame(
    stratum = c("North.Urban", "North.Rural", "South.Urban", "South.Rural"),
    region = c("North", "North", "South", "South"),
    residence = c("Urban", "Rural", "Urban", "Rural"),
    N = 2000,
    sd = c(14, 16, 15, 13),
    mean = c(58, 62, 60, 59),
    icc_1 = c(0.04, 0.06, 0.05, 0.03),
    cost_1 = c(400, 550, 450, 500),
    cost_2 = c(45, 60, 50, 55)
  )
  plan <- svyplan::n_alloc(fr, cv = 0.02)
  d <- as.data.frame(plan)
  expect_identical(
    coerce_svyplan_n(
      plan,
      stage_index = 1L,
      clustered = TRUE,
      strata_vars = c("region", "residence")
    ),
    data.frame(region = d$region, residence = d$residence, n = d$n_1_int)
  )
  expect_identical(
    coerce_svyplan_n(
      plan,
      stage_index = 2L,
      strata_vars = c("residence", "region")
    ),
    data.frame(
      residence = d$residence,
      region = d$region,
      n = as.integer(d$take_2_int)
    )
  )

  frame <- data.frame(
    region = rep(c("North", "South"), each = 4000),
    residence = rep(rep(c("Urban", "Rural"), each = 2000), 2),
    ea = rep(sprintf("EA%03d", 1:400), each = 20),
    hh = 1:8000
  )
  # Each EA lies in one cell, which stage 1 stratified by, so stage 2 looks
  # up that cell's take and no stratum is absent.
  expect_no_message(
    res <- sampling_design() |>
      stratify_by(region, residence) |>
      cluster_by(ea) |>
      draw(n = plan) |>
      add_stage() |>
      stratify_by(region, residence) |>
      draw(n = plan) |>
      execute(frame, seed = 2),
    class = "samplyr_message_absent_strata"
  )
  key <- paste(res$region, res$residence, sep = ".")
  eas <- unique(data.frame(ea = res$ea, key = key))
  expect_identical(as.integer(table(eas$key)[d$stratum]), d$n_1_int)
  expect_identical(
    as.integer(table(key)[d$stratum]),
    d$n_1_int * as.integer(d$take_2_int)
  )
})

test_that("a plan without a strata column is refused and names it", {
  fr <- two_key_plan_frame()
  fr$region <- match(fr$region, c("North", "South"))
  plan <- svyplan::n_alloc(fr, n = 200)
  expect_false("region" %in% names(as.data.frame(plan)))
  err <- tryCatch(
    sampling_design() |> stratify_by(region, residence) |> draw(n = plan),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_svyplan_multivariable_strata")
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "has no column \"region\".", fixed = TRUE)
  expect_match(msg, "factor()", fixed = TRUE)
})

test_that("strata columns that do not tell the plan's rows apart are refused", {
  fr <- two_key_plan_frame()
  fr$residence <- "All"
  plan <- svyplan::n_alloc(fr, n = 200)
  err <- tryCatch(
    sampling_design() |> stratify_by(region, residence) |> draw(n = plan),
    error = identity
  )
  expect_s3_class(err, "samplyr_error_svyplan_multivariable_strata")
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "do not tell its strata apart",
    fixed = TRUE
  )
})

## svyplan 0.26.0 allocations at any number of stages

# Strata A and B hold 60 and 120 EAs of 4 segments of 20 households.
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

# The whole sizes a stage fields, named by stratum, read without samplyr.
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

test_that("allocations of both entry points reach the allocation branch", {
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
  multi <- svyplan::n_multi(
    data.frame(name = c("a", "b"), p = c(0.3, 0.5), moe = 0.05)
  )
  expect_true(inherits(multi, "svyplan_n"))
  expect_identical(coerce_svyplan_n(multi), as.integer(multi))
})

test_that("a three-stage n_alloc() fields every stage it plans", {
  skip_if_slow()
  frame <- three_stage_frame()
  free <- svyplan::n_alloc(three_stage_plan_frame(), cv = 0.015)
  fixed <- svyplan::n_alloc(
    transform(three_stage_plan_frame(), take_2 = 3, take_3 = 6),
    cv = 0.015
  )
  for (plan in list(free, fixed)) {
    expect_identical(plan$stages, 3L)
    s <- execute(three_stage_design(plan, plan, plan), frame, seed = 7)
    sizes <- realized_sizes(s)
    expect_identical(sizes$n_1, plan_field(plan, "n_1_int"))
    take_2 <- plan_field(plan, "take_2_int")
    take_3 <- plan_field(plan, "take_3_int")
    expect_identical(
      unname(sizes$take_2),
      unname(take_2[sub("[0-9]+$", "", names(sizes$take_2))])
    )
    expect_identical(
      unname(sizes$take_3),
      unname(take_3[sub("[0-9]+-[0-9]+$", "", names(sizes$take_3))])
    )
    explicit <- execute(
      three_stage_design(plan_field(plan, "n_1_int"), take_2, take_3),
      frame,
      seed = 7
    )
    expect_identical(sample_rows(s), sample_rows(explicit))
  }
  # A fourth stage is beyond the plan.
  err <- expect_error(
    three_stage_design(free, free, free) |>
      add_stage() |>
      stratify_by(stratum) |>
      draw(n = free),
    class = "samplyr_error_svyplan_stage"
  )
  expect_match(conditionMessage(err), "covers 3 stages", fixed = TRUE)
  expect_error(
    sampling_design() |> stratify_by(stratum) |> draw(n = free),
    class = "samplyr_error_svyplan_clustered_plan"
  )
})

test_that("a joint fixed take fields its whole take at every stage", {
  skip_if_slow()
  frame <- three_stage_frame()
  plan_frame <- transform(
    three_stage_plan_frame()[c(
      "stratum",
      "N",
      "N_1",
      "N_2",
      "cost_1",
      "cost_2",
      "cost_3"
    )],
    take_2 = 3,
    take_3 = c(6, 5)
  )
  measures <- data.frame(
    stratum = c("A", "B"),
    name = "y",
    mean = c(50, 55),
    sd = c(10, 12),
    icc_1 = 0.05,
    icc_2 = 0.03
  )
  plan <- svyplan::n_alloc_joint(
    plan_frame,
    measures,
    targets = data.frame(name = "y", cv = 0.02)
  )
  expect_identical(plan$stages, 3L)
  expect_identical(plan$detail$take_2_int, plan$detail$take_2)
  expect_identical(plan$detail$take_3_int, plan$detail$take_3)
  s <- execute(three_stage_design(plan, plan, plan), frame, seed = 11)
  sizes <- realized_sizes(s)
  expect_identical(sizes$n_1, plan_field(plan, "n_1_int"))
  expect_true(all(sizes$take_2 == 3L))
  expect_identical(
    unname(sizes$take_3),
    c(A = 6L, B = 5L)[sub("[0-9]+-[0-9]+$", "", names(sizes$take_3))] |>
      unname()
  )
  explicit <- execute(
    three_stage_design(
      plan_field(plan, "n_1_int"),
      c(A = 3L, B = 3L),
      c(A = 6L, B = 5L)
    ),
    frame,
    seed = 11
  )
  expect_identical(sample_rows(s), sample_rows(explicit))
})

test_that("a joint free take fields its rounded take", {
  frame <- three_stage_frame()
  plan <- svyplan::n_alloc_joint(
    three_stage_plan_frame()[c("stratum", "N", "N_1", "cost_1", "cost_2")],
    data.frame(
      stratum = c("A", "B"),
      name = "y",
      mean = c(50, 55),
      sd = c(10, 12),
      icc_1 = 0.05
    ),
    targets = data.frame(name = "y", cv = 0.02),
    take_2_min = 2,
    take_2_max = 30
  )
  expect_identical(plan$stages, 2L)
  take <- plan_field(plan, "take_2_int")
  expect_false(isTRUE(all.equal(unname(take), plan$detail$take_2)))
  design <- function(n1, n2) {
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(ea) |>
      draw(n = n1) |>
      add_stage() |>
      stratify_by(stratum) |>
      draw(n = n2)
  }
  s <- execute(design(plan, plan), frame, seed = 5)
  d <- as.data.frame(s)
  expect_identical(
    c(table(unique(d[c("stratum", "ea")])$stratum)[c("A", "B")]),
    plan_field(plan, "n_1_int")
  )
  per_ea <- tapply(d$hh, d$ea, length)
  expect_identical(
    unname(c(per_ea)),
    unname(take[sub("[0-9]+$", "", names(per_ea))])
  )
  explicit <- execute(
    design(plan_field(plan, "n_1_int"), take),
    frame,
    seed = 5
  )
  expect_identical(sample_rows(s), sample_rows(explicit))
})

test_that("an element allocation still sizes a single later stage", {
  plan <- svyplan::n_alloc(
    data.frame(stratum = c("A", "B"), N = c(4800, 9600), sd = c(10, 12)),
    n = 60
  )
  expect_identical(plan$stages, 1L)
  design <- function(n2) {
    sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(ea) |>
      draw(n = c(A = 2, B = 3)) |>
      add_stage() |>
      stratify_by(stratum) |>
      draw(n = n2)
  }
  frame <- three_stage_frame()
  s <- execute(design(plan), frame, seed = 3)
  per_ea <- tapply(as.data.frame(s)$hh, as.data.frame(s)$ea, length)
  n_int <- plan_field(plan, "n_int")
  expect_identical(
    unname(c(per_ea)),
    unname(n_int[sub("[0-9]+$", "", names(per_ea))])
  )
  expect_identical(
    sample_rows(s),
    sample_rows(execute(design(n_int), frame, seed = 3))
  )
})

test_that("assessments and pre-0.26.0 allocations are refused as sizes", {
  frame <- data.frame(stratum = c("A", "B"), N = c(4000, 3000), sd = c(10, 15))
  assessment <- svyplan::prec_alloc(frame, n = c(150, 150))
  expect_error(
    sampling_design() |> stratify_by(stratum) |> draw(n = assessment),
    class = "samplyr_error_svyplan_assessment"
  )
  joint <- svyplan::n_alloc_joint(
    data.frame(stratum = c("A", "B"), N = c(1000, 1800)),
    data.frame(stratum = c("A", "B"), name = "y", p = c(0.5, 0.4)),
    targets = data.frame(name = "y", cv = 0.1)
  )
  err <- expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = svyplan::prec_alloc_joint(joint, n = joint$detail$n_int)),
    class = "samplyr_error_svyplan_assessment"
  )
  expect_match(conditionMessage(err), "n_alloc_joint(assessment)", fixed = TRUE)
  expect_error(
    sampling_design() |> draw(n = svyplan::prec_prop(p = 0.3, n = 300)),
    class = "samplyr_error_svyplan_assessment"
  )

  # The shape svyplan 0.25.0 saved: a svyplan_n of type "alloc".
  legacy <- structure(
    list(
      type = "alloc",
      n = 300,
      detail = data.frame(stratum = c("A", "B"), n_psu_int = c(10, 12))
    ),
    class = c("svyplan_n", "list")
  )
  expect_error(
    sampling_design() |> stratify_by(stratum) |> draw(n = legacy),
    class = "samplyr_error_svyplan_legacy_plan"
  )
})

test_that("a missing or unusable stage field is refused by name", {
  plan <- svyplan::n_alloc(three_stage_plan_frame(), cv = 0.015)
  # The model take is not a whole field size, so it never stands in.
  stripped <- plan
  stripped$detail$take_2_int <- NULL
  expect_false(is.null(stripped$detail$take_2))
  err <- expect_error(
    coerce_svyplan_n(stripped, stage_index = 2L, clustered = TRUE),
    class = "samplyr_error_svyplan_field"
  )
  expect_match(conditionMessage(err), "take_2_int", fixed = TRUE)

  fractional <- plan
  fractional$detail$n_1_int <- fractional$detail$n_1_int + 0.5
  expect_error(
    coerce_svyplan_n(fractional, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_field"
  )

  # Beyond R's integer range a narrowing conversion would give NA.
  huge <- plan
  huge$detail$n_1_int[1] <- 2^31
  err <- expect_error(
    coerce_svyplan_n(huge, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_field"
  )
  expect_match(conditionMessage(err), "2,147,483,648", fixed = TRUE)

  unstaged <- plan
  unstaged$stages <- NULL
  err <- expect_error(
    coerce_svyplan_n(unstaged, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_field"
  )
  # The hint names the function to rebuild with, never a svyplan version
  # older than the one samplyr requires.
  expect_match(conditionMessage(err), "svyplan::n_alloc_joint", fixed = TRUE)
  expect_no_match(conditionMessage(err), "svyplan >=", fixed = TRUE)
})

test_that("n_cluster() domain plans follow custom stage names and domain keys", {
  tg <- data.frame(
    name = "stunting",
    domain = c("urban", "rural"),
    p = c(0.25, 0.35),
    cv = 0.08,
    icc_1 = 0.05
  )
  plan <- svyplan::n_cluster(
    tg,
    domains = "domain",
    stage_cost = c(ea = 500, hh = 50)
  )
  expect_identical(names(plan$n), c("ea", "hh"))
  whole <- plan$operational$domains
  at <- match(c("urban", "rural"), whole$domain)
  for (k in 1:2) {
    out <- coerce_svyplan_n(plan, stage_index = k, clustered = k == 1L)
    expect_identical(
      out$n[match(c("urban", "rural"), out$domain)],
      as.integer(whole[[c("ea", "hh")[k]]][at])
    )
  }

  # Reordered whole rows are matched on the domain, not the position.
  reordered <- plan
  reordered$operational$domains <- whole[2:1, ]
  expect_identical(
    coerce_svyplan_n(reordered, stage_index = 1L, clustered = TRUE),
    coerce_svyplan_n(plan, stage_index = 1L, clustered = TRUE)
  )

  # A whole table that names other domains is inconsistent.
  unmatched <- plan
  unmatched$operational$domains$domain <- c("north", "south")
  expect_error(
    coerce_svyplan_n(unmatched, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_domains"
  )
  missing_col <- plan
  missing_col$operational$domains$ea <- NULL
  expect_error(
    coerce_svyplan_n(missing_col, stage_index = 1L, clustered = TRUE),
    class = "samplyr_error_svyplan_domains"
  )
})

test_that("a take_all stratum of an svyplan allocation is enumerated", {
  plan_frame <- data.frame(
    stratum = c("S", "M", "L"),
    N = c(600, 300, 40),
    mean = c(5, 10, 50),
    sd = c(1, 2, 10),
    take_all = c(FALSE, FALSE, TRUE)
  )
  plan <- svyplan::n_alloc(plan_frame, cv = 0.02)
  design <- sampling_design() |> stratify_by(stratum) |> draw(n = plan)
  sizes <- design$stages[[1]]$draw_spec$n
  expect_identical(unname(sizes[["L"]]), Inf)
  expect_equal(unname(sizes[c("S", "M")]), plan$detail$n_int[1:2])
  # A later register where the take-all stratum grew.
  register <- data.frame(
    id = 1:960,
    stratum = rep(c("S", "M", "L"), c(600, 300, 60))
  )
  s <- execute(design, register, seed = 1)
  expect_identical(sum(s$stratum == "L"), 60L)
  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = plan, method = "srswr"),
    class = "samplyr_error_alloc_n_non_finite"
  )
})
