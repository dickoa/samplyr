# End-to-end scenarios on the shipped data. Each one runs a realistic design
# through the public functions and checks the result against a value built
# by hand: a closed form, a design written directly with survey, or the
# definition of the estimator.

scenario_areas <- function() {
  keep <- bfa_eas$province %in% c("Banwa", "Comoe")
  droplevels(bfa_eas[keep, c("ea_id", "province", "households")])
}

# One row per household of each area, with a made-up outcome.
scenario_listing <- function(areas) {
  listing <- data.frame(
    ea_id = rep(areas$ea_id, areas$households),
    hh = sequence(areas$households)
  )
  listing$size <- (listing$hh * 7L + listing$ea_id) %% 9L + 1L
  listing
}

scenario_two_stage <- function() {
  sampling_design() |>
    add_stage("EAs") |>
    stratify_by(province) |>
    cluster_by(ea_id) |>
    draw(n = 12, method = "pps_brewer", mos = households) |>
    add_stage("Households") |>
    draw(n = 5)
}

scenario_schedule <- function() {
  data.frame(
    panel = rep(1:4, 3),
    period = rep(1:3, each = 4),
    active = c(
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      TRUE
    )
  )
}

scenario_master <- function() {
  sampling_design() |>
    stratify_by(region) |>
    draw(n = 8) |>
    execute(bfa_eas, seed = 81, panels = scenario_schedule())
}

# n_h / (n_h - 1) sum_i (1 - pi_i) (t_i - mean_h(t))^2 summed over strata,
# t_i the weighted total of unit i.
scenario_brewer_variance <- function(t, pi, stratum) {
  sum(vapply(
    split(seq_along(t), stratum),
    function(i) {
      n <- length(i)
      if (n < 2) {
        return(0)
      }
      n / (n - 1) * sum((1 - pi[i]) * (t[i] - mean(t[i]))^2)
    },
    numeric(1)
  ))
}

## 1 Stratified SRS with proportional allocation

test_that("a proportional stratified SRS matches a design written by hand", {
  skip_if_not_installed("survey")
  frame <- droplevels(bfa_eas[bfa_eas$province %in% c("Banwa", "Comoe"), ])
  s <- sampling_design() |>
    stratify_by(province, alloc = "proportional") |>
    draw(n = 40) |>
    execute(frame, seed = 71)

  N_h <- table(frame$province)
  n_h <- table(s$province)
  expect_true(all(abs(n_h - 40 * N_h / sum(N_h)) < 1))
  expect_identical(sum(n_h), 40L)

  df <- as.data.frame(s)
  df$N_h <- as.numeric(N_h[as.character(df$province)])
  expect_equal(df$.weight, df$N_h / as.numeric(n_h[as.character(df$province)]))
  by_hand <- survey::svydesign(
    ids = ~1,
    strata = ~province,
    fpc = ~N_h,
    data = df
  )
  ours <- survey::svytotal(~households, as_svydesign(s))
  theirs <- survey::svytotal(~households, by_hand)
  expect_equal(coef(ours), coef(theirs))
  expect_equal(vcov(ours), vcov(theirs))

  jkn <- survey::svytotal(~households, as_svrepdesign(s, type = "JKn"))
  jkn_hand <- survey::svytotal(
    ~households,
    survey::as.svrepdesign(by_hand, type = "JKn")
  )
  expect_equal(unname(vcov(jkn)), unname(vcov(jkn_hand)))
})

## 2 Neyman and cost-optimal allocation

test_that("Neyman and optimal allocations round their closed forms", {
  N_h <- table(bfa_eas$region)
  S_h <- sqrt(bfa_eas_variance$var[
    match(names(N_h), bfa_eas_variance$region)
  ])
  C_h <- bfa_eas_cost$cost[match(names(N_h), bfa_eas_cost$region)]

  neyman <- sampling_design() |>
    stratify_by(region, alloc = "neyman", variance = bfa_eas_variance) |>
    draw(n = 300) |>
    execute(bfa_eas, seed = 3)
  optimal <- sampling_design() |>
    stratify_by(
      region,
      alloc = "optimal",
      variance = bfa_eas_variance,
      cost = bfa_eas_cost
    ) |>
    draw(n = 300) |>
    execute(bfa_eas, seed = 3)

  share <- list(
    neyman = N_h * S_h,
    optimal = N_h * S_h / sqrt(C_h)
  )
  for (alloc in names(share)) {
    s <- if (alloc == "neyman") neyman else optimal
    n_h <- as.vector(table(factor(s$region, levels = names(N_h))))
    exact <- as.vector(300 * share[[alloc]] / sum(share[[alloc]]))
    expect_true(all(abs(n_h - exact) < 1))
    expect_identical(sum(n_h), 300L)
  }
})

## 3 Brewer PPS within regions, with certainty units

test_that("Brewer PPS with certainty matches capped probabilities and Brewer's form", {
  skip_if_not_installed("survey")
  frame <- droplevels(
    bfa_eas[bfa_eas$region %in% levels(bfa_eas$region)[1:3], ]
  )
  s <- sampling_design() |>
    stratify_by(region) |>
    draw(
      n = 10,
      method = "pps_brewer",
      mos = households,
      certainty_size = 450
    ) |>
    execute(frame, seed = 9)

  # Units at or above 450 are certain and the others share the rest of the
  # take in proportion to size. No share reaches one in these regions.
  pi <- stats::ave(frame$households, frame$region, FUN = function(x) {
    certain <- x >= 450
    ifelse(certain, 1, (10 - sum(certain)) * x / sum(x[!certain]))
  })
  expect_true(all(pi < 1 | frame$households >= 450))
  df <- as.data.frame(s)
  pi_drawn <- pi[match(df$ea_id, frame$ea_id)]
  expect_equal(df$.weight, 1 / pi_drawn)
  expect_identical(df$.certainty_1, pi_drawn == 1)

  t <- df$.weight * df$population
  expected <- scenario_brewer_variance(
    t,
    pi_drawn,
    paste(df$region, df$.certainty_1)
  )
  total <- survey::svytotal(~population, as_svydesign(s))
  expect_equal(unname(coef(total)), sum(t))
  expect_equal(unname(vcov(total)[1, 1]), expected)
})

## 4 PPS areas, then households from a listing, at once and staged

test_that("two stages drawn at once or staged give the hand weights", {
  skip_if_not_installed("survey")
  areas <- scenario_areas()
  listing <- scenario_listing(areas)
  frame <- merge(areas, listing, by = "ea_id", sort = FALSE)
  design <- scenario_two_stage()

  at_once <- execute(design, frame, seed = 41)
  staged <- execute(
    execute(design, areas, stages = 1, seed = 41),
    listing,
    seed = 42
  )
  expect_setequal(unique(at_once$ea_id), unique(staged$ea_id))

  M_h <- c(tapply(areas$households, areas$province, sum))
  for (s in list(at_once, staged)) {
    df <- as.data.frame(s)
    pi1 <- 12 * df$households / M_h[as.character(df$province)]
    pi2 <- 5 / df$households
    expect_equal(unname(df$.weight_1), unname(1 / pi1))
    expect_equal(df$.weight_2, 1 / pi2)
    expect_equal(unname(df$.weight), unname(1 / (pi1 * pi2)))

    # Brewer's form for the areas plus the SRS term within each area.
    units <- df[!duplicated(df$ea_id), ]
    unit_pi <- 1 / units$.weight_1
    key <- as.character(units$ea_id)
    t <- tapply(df$.weight * df$size, df$ea_id, sum)[key]
    within <- tapply(df$size, df$ea_id, stats::var)[key]
    expected <- scenario_brewer_variance(t, unit_pi, units$province) +
      sum(
        units$households^2 * (1 - 5 / units$households) * within / 5 / unit_pi
      )
    total <- survey::svytotal(~size, as_svydesign(s))
    expect_equal(unname(vcov(total)[1, 1]), expected)
  }
})

## 5 A second phase stratified on the first

test_that("a two-phase sample matches survey's twophase written by hand", {
  skip_if_not_installed("survey")
  phase1 <- sampling_design() |>
    draw(n = 600) |>
    execute(ken_enterprises, seed = 51)
  phase2 <- sampling_design() |>
    stratify_by(size_class) |>
    draw(n = 30) |>
    execute(phase1, seed = 52)

  df <- as.data.frame(phase1)
  df$N <- nrow(ken_enterprises)
  df$n1_h <- as.numeric(table(df$size_class)[as.character(df$size_class)])
  df$second <- df$enterprise_id %in% phase2$enterprise_id
  expect_equal(
    sort(phase2$.weight),
    sort((df$N / 600 * df$n1_h / 30)[df$second])
  )
  by_hand <- survey::twophase(
    id = list(~1, ~1),
    strata = list(NULL, ~size_class),
    fpc = list(~N, ~n1_h),
    subset = ~second,
    data = df
  )
  ours <- survey::svytotal(~revenue_millions, as_svydesign(phase2))
  theirs <- survey::svytotal(~revenue_millions, by_hand)
  expect_equal(coef(ours), coef(theirs))
  expect_equal(vcov(ours), vcov(theirs))
})

## 6 PPS Poisson on permanent random numbers with a take-all stratum

test_that("Poisson sampling on PRNs selects u < pi with the closed-form variance", {
  skip_if_not_installed("survey")
  frame <- ken_enterprises
  set.seed(60)
  frame$u <- stats::runif(nrow(frame))
  n_h <- c(Small = 60, Medium = 40, Large = 1294)
  s <- sampling_design() |>
    stratify_by(size_class) |>
    draw(
      n = n_h,
      method = "pps_poisson",
      mos = employees,
      prn = u,
      certainty_size = 100
    ) |>
    execute(frame, seed = 61)

  capped <- function(x, n) {
    certain <- rep(FALSE, length(x))
    repeat {
      pi <- (n - sum(certain)) * x / sum(x[!certain])
      pi[certain] <- 1
      if (!any(pi[!certain] >= 1)) {
        return(pi)
      }
      certain <- certain | pi >= 1
    }
  }
  pi <- numeric(nrow(frame))
  for (h in names(n_h)) {
    in_h <- frame$size_class == h
    # Every Large enterprise has at least 100 employees, a take-all stratum.
    pi[in_h] <- if (h == "Large") 1 else capped(frame$employees[in_h], n_h[[h]])
  }
  expect_setequal(s$enterprise_id, frame$enterprise_id[frame$u < pi])
  expect_true(all(s$.certainty_1[s$size_class == "Large"]))

  p <- pi[match(s$enterprise_id, frame$enterprise_id)]
  expect_equal(s$.weight, 1 / p)
  y <- s$revenue_millions
  total <- survey::svytotal(~revenue_millions, as_svydesign(s))
  expect_equal(unname(coef(total)), sum(y / p))
  expect_equal(unname(vcov(total)[1, 1]), sum((1 - p) / p^2 * y^2))
})

## 7 Random groups

test_that("random groups give the mean and spread of the replicate totals", {
  skip_if_not_installed("survey")
  design <- sampling_design() |>
    stratify_by(region) |>
    draw(n = 4)
  s <- execute(design, bfa_eas, seed = 71, reps = 4)

  totals <- tapply(s$.weight * s$population, s$.replicate, sum)
  total <- survey::svytotal(
    ~population,
    as_svrepdesign(s, type = "random_groups")
  )
  expect_equal(unname(coef(total)), mean(totals))
  expect_equal(unname(vcov(total)[1, 1]), stats::var(totals) / 4)

  seeds <- attr(s, "metadata")$replicate_seeds
  alone <- execute(design, bfa_eas, seed = seeds[2])
  expect_identical(alone$ea_id, s$ea_id[s$.replicate == 2])
})

## 8 A panel master, one occasion and a window

test_that("an occasion doubles the master weight and a window averages", {
  skip_if_not_installed("survey")
  master <- scenario_master()
  schedule <- scenario_schedule()
  # Eight units per region over four panels: two panels active of four.
  expect_true(all(table(master$region, master$.panel) == 2))

  active <- function(p) schedule$panel[schedule$period == p & schedule$active]
  occasion <- execute(master, period = 2)
  live <- master[master$.panel %in% active(2), ]
  expect_setequal(occasion$ea_id, live$ea_id)
  expect_equal(
    occasion$.weight,
    2 * master$.weight[match(occasion$ea_id, master$ea_id)]
  )

  occasion_total <- function(p) {
    rows <- master$.panel %in% active(p)
    sum(2 * master$.weight[rows] * master$population[rows])
  }
  window <- execute(master, period = 2:3)
  expect_identical(as.vector(table(window$.period)), c(52L, 52L))
  total <- survey::svytotal(~population, as_svydesign(window))
  expect_equal(
    unname(coef(total)),
    mean(c(occasion_total(2), occasion_total(3)))
  )
})

## 9 Design files of scenarios 4 and 8

test_that("design files replay scenarios 4 and 8 and stop with an error on a changed frame", {
  areas <- scenario_areas()
  listing <- scenario_listing(areas)
  staged <- execute(
    execute(scenario_two_stage(), areas, stages = 1, seed = 41),
    listing,
    seed = 42
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_design(staged, path, frame = list(areas, listing))
  replayed <- replay_design(read_design(path), list(areas, listing))
  cols <- c("ea_id", "hh", ".weight", ".weight_1", ".weight_2")
  expect_identical(
    as.data.frame(replayed)[cols],
    as.data.frame(staged)[cols]
  )
  changed <- areas
  changed$households[1] <- changed$households[1] + 1L
  expect_error(
    replay_design(read_design(path), list(changed, listing)),
    class = "samplyr_error_replay_frame_mismatch"
  )

  # A window has no receipt, so the master and one occasion are written.
  master <- scenario_master()
  occasion <- execute(master, period = 2)
  cols <- c("ea_id", ".panel", ".weight")
  for (s in list(master, occasion)) {
    path <- withr::local_tempfile(fileext = ".json")
    write_design(s, path, frame = bfa_eas)
    replayed <- replay_design(read_design(path), bfa_eas)
    expect_identical(as.data.frame(replayed)[cols], as.data.frame(s)[cols])
    if (identical(s, master)) {
      expect_identical(
        as.data.frame(execute(replayed, period = 2:3))[c(cols, ".period")],
        as.data.frame(execute(master, period = 2:3))[c(cols, ".period")]
      )
    }
  }
  changed <- bfa_eas
  changed$population[5] <- changed$population[5] + 1
  expect_error(
    replay_design(read_design(path), changed),
    class = "samplyr_error_replay_frame_mismatch"
  )
})

## 10 Two independent frames stacked

test_that("a stack of two frames gives the composite total and variance", {
  skip_if_not_installed("survey")
  population <- ken_enterprises
  population$in_a <- population$size_class != "Small"
  population$in_b <- population$exporter | population$size_class == "Small"
  sample_a <- sampling_design() |>
    draw(n = 150) |>
    execute(population[population$in_a, ], seed = 101)
  sample_b <- sampling_design() |>
    draw(n = 200) |>
    execute(population[population$in_b, ], seed = 102)
  stack <- stack_frames(
    a = sample_a,
    b = sample_b,
    membership = c(a = "in_a", b = "in_b"),
    key = enterprise_id
  )

  N_a <- sum(population$in_a)
  N_b <- sum(population$in_b)
  # An enterprise in both frames counts theta through A and 1 - theta
  # through B. Each frame is an SRS, so its variance is the SRS form.
  for (theta in c(0.5, 0.7)) {
    share <- function(s, own) {
      both <- s$in_a & s$in_b
      s$revenue_millions * ifelse(both, own, 1)
    }
    z_a <- share(sample_a, theta)
    z_b <- share(sample_b, 1 - theta)
    expected_total <- sum(sample_a$.weight * z_a) + sum(sample_b$.weight * z_b)
    expected_variance <- N_a^2 *
      (1 - 150 / N_a) *
      stats::var(z_a) /
      150 +
      N_b^2 * (1 - 200 / N_b) * stats::var(z_b) / 200

    svy <- if (theta == 0.5) {
      as_svydesign(stack)
    } else {
      as_svydesign(stack, theta = theta)
    }
    total <- survey::svytotal(~revenue_millions, svy)
    expect_equal(unname(coef(total)), expected_total)
    expect_equal(unname(vcov(total)[1, 1]), expected_variance)
  }
})
