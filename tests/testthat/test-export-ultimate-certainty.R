## Ultimate clusters below a primary unit selected with certainty
#
# EA 1 is selected with certainty, so its households are the clusters of a
# separate stratum. They are stratified by size class with very different
# means, and the standard error must not include the difference between the
# classes.

uc_eas <- function(n = 10) {
  data.frame(ea = seq_len(n), size = c(1000, rep(10, n - 1)))
}

uc_households <- function(n = 10) {
  out <- expand.grid(hh = 1:12, ea = seq_len(n))
  out$class <- c("large", "middle", "small")[1 + (out$hh - 1) %/% 4]
  out$y <- c(large = 1000, middle = 100, small = 0)[out$class] +
    (out$hh * 7 + out$ea * 3) %% 20
  out
}

uc_design <- function(n_eas, n, reserve = NULL, clustered = FALSE) {
  out <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = n_eas, method = "pps_brewer", mos = size) |>
    add_stage() |>
    stratify_by(class)
  if (clustered) {
    out <- cluster_by(out, hh)
  }
  if (is.null(reserve)) {
    draw(out, n = n)
  } else {
    draw(out, n = n, reserve = reserve)
  }
}

uc_take <- c(large = 4, middle = 2, small = 2)

# The variance between the totals of the sampled EAs, plus the variance
# between households within each class of EA 1. A class with its 4 households
# selected adds none.
uc_by_hand <- function(rows) {
  rows$z <- ifelse(is.na(rows$y), 0, rows$y * rows$.weight)
  others <- rows[rows$ea != 1, ]
  between <- function(z) length(z) * stats::var(as.vector(z))
  classes <- split(rows$z[rows$ea == 1], rows$class[rows$ea == 1])
  sqrt(
    between(tapply(others$z, others$ea, sum)) +
      sum(vapply(classes, function(z) if (length(z) < 4) between(z) else 0, 1))
  )
}

uc_se <- function(svy) {
  as.numeric(survey::SE(survey::svytotal(~y, svy, na.rm = TRUE)))
}

uc_quiet <- function(expr) suppressWarnings(suppressMessages(expr))

test_that("a finalized reserve keeps the strata below a certainty unit", {
  skip_if_not_installed("survey")
  s <- uc_quiet(execute(
    uc_design(4, c(large = 3, middle = 2, small = 2), reserve = 1),
    uc_eas(),
    uc_households(),
    seed = 1
  ))
  s$code <- ifelse(s$.reserve_2 == 0, 1, NA)
  s <- execute(s, response_status = code)
  by_hand <- uc_by_hand(as.data.frame(s))
  expect_equal(uc_se(as_svydesign(s)), by_hand)
  expect_equal(uc_se(uc_quiet(as_svrepdesign(s, type = "JKn"))), by_hand)
})

test_that("a class worked in full below a certainty unit is a census", {
  skip_if_not_installed("survey")
  s <- uc_quiet(execute(
    uc_design(4, c(large = 3, middle = 2, small = 2), reserve = 1),
    uc_eas(),
    uc_households(),
    seed = 1
  ))
  # One ineligible household in class "large" of EA 1 releases its reserve.
  s$code <- ifelse(s$.reserve_2 == 0, 1, NA)
  large <- s$ea == 1 & s$class == "large"
  s$code[which(large & s$.reserve_2 == 0)[1]] <- 4
  s$code[large & s$.reserve_2 > 0] <- 1
  s <- execute(s, response_status = code)
  svy <- as_svydesign(s)
  expect_equal(uc_se(svy), uc_by_hand(svy$variables))
  jackknife <- uc_quiet(as_svrepdesign(s, type = "JKn"))
  expect_equal(uc_se(jackknife), uc_se(svy))
})

test_that("an occasion keeps the strata below a permanent certainty unit", {
  skip_if_not_installed("survey")
  rotating <- data.frame(period = 1:2, panel = 1:2, active = TRUE)
  master <- uc_quiet(execute(
    uc_design(7, uc_take),
    uc_eas(20),
    uc_households(20),
    seed = 2,
    panels = rotating
  ))
  for (period in 1:2) {
    o <- execute(master, period = period)
    expect_true(1 %in% o$ea)
    by_hand <- uc_by_hand(as.data.frame(o))
    expect_equal(uc_se(as_svydesign(o)), by_hand)
    expect_equal(uc_se(uc_quiet(as_svrepdesign(o, type = "JKn"))), by_hand)
  }
})

test_that("units not fielded keep the strata below a certainty unit", {
  skip_if_not_installed("survey")
  design <- uc_design(4, uc_take, clustered = TRUE) |>
    add_stage() |>
    draw(n = 1)
  households <- uc_households()
  s2 <- uc_quiet(execute(design, uc_eas(), households, stages = 1:2, seed = 1))
  # One household of class "middle" in EA 1, and one of another EA.
  lost <- c(
    which(s2$ea == 1 & s2$class == "middle")[1],
    which(s2$ea != 1 & s2$class == "small")[2]
  )
  s2$code <- ifelse(seq_len(nrow(s2)) %in% lost, 2, 1)
  s2$persons <- 1
  persons <- cbind(households[c("ea", "hh")], person = 1)
  s <- execute(s2, response_status = code, unit_size = persons)
  s <- uc_quiet(execute(s, persons, seed = 9))
  # `y` describes the household, so a unit not fielded has its value.
  selected <- as.data.frame(s2)
  by_hand <- uc_by_hand(selected)
  expect_equal(uc_se(uc_quiet(as_svydesign(s, stages = 1))), by_hand)
  expect_equal(uc_se(uc_quiet(as_svrepdesign(s, type = "JKn"))), by_hand)
})

test_that("a certainty unit whose later stages take every unit adds no variance", {
  skip_if_not_installed("survey")
  # EA 1 is one block of two households, both selected, and the block is not
  # fielded in one of two samples.
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4, method = "pps_brewer", mos = size) |>
    add_stage() |>
    cluster_by(hh) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2)
  households <- uc_households()
  households <- households[households$ea != 1 | households$hh <= 4, ]
  persons <- households[rep(seq_len(nrow(households)), each = 5), ]
  persons$person <- rep(1:5, nrow(households))
  persons <- persons[persons$ea != 1 | persons$person <= 2, ]
  s2 <- uc_quiet(execute(
    design,
    uc_eas(),
    households[c("ea", "hh")],
    stages = 1:2,
    seed = 1
  ))
  s2$persons <- ifelse(s2$ea == 1, 2, 5)
  s2$code <- ifelse(s2$ea == 1 & s2$hh == 2, 2, 1)
  s <- uc_quiet(
    execute(s2, response_status = code, unit_size = persons) |>
      execute(persons, seed = 3)
  )
  in_ea_1 <- function(svy) {
    as.numeric(survey::SE(survey::svytotal(
      ~ I(ifelse(ea == 1, ifelse(is.na(y), 0, y), 0)),
      svy
    )))
  }
  expect_equal(in_ea_1(uc_quiet(as_svydesign(s, stages = 1))), 0)
  expect_equal(in_ea_1(uc_quiet(as_svrepdesign(s, type = "JKn"))), 0)
})
