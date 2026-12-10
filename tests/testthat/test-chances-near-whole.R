## Chances that are whole numbers in exact arithmetic

## A unit whose share of the size makes its chance a whole number can get
## a value slightly away from it. The balanced draws refused such a value,
## and the variance export read whole parts with a rule of its own, so a
## draw and its export could book different hits. A chance within about
## 1e-10 of a whole number of at least one is now taken as that number, and
## the pool keeps its take. Where it cannot, a balanced draw is refused and
## the other methods take sondage's chances as they are.

## The methods that set near-whole chances whole. Poisson's size is random,
## so its chances are taken as they are.
rounding_methods <- setdiff(
  c(pps_methods, balanced_methods, balanced_wr_methods),
  "pps_poisson"
)

## A frame of 12 units where unit 1's chance at a take of `n` is 5e-11
## below `target`. That is farther than the rounding sondage itself reads
## as whole and within the distance its balanced draws refuse, so the
## value does not depend on how sondage rounds its chances.
near_whole_frame <- function(target, n = 5L) {
  frame <- withr::with_seed(
    1,
    data.frame(
      id = 1:12,
      size = stats::runif(12, 0.5, 2),
      x1 = stats::runif(12),
      x2 = stats::runif(12),
      y = stats::runif(12)
    )
  )
  near <- target - 5e-11
  frame$size[1] <- near * sum(frame$size[-1]) / (n - near)
  frame
}

test_that("setting chances to whole numbers keeps the pool's total", {
  # Four chances 5e-11 below one each would add 2e-10 to a take of five.
  x <- c(rep(1 - 5e-11, 4), 0.5 + 1e-10, 0.5 + 1e-10)
  got <- samplyr:::snap_whole_chances(x)
  expect_identical(got[1:4], rep(1, 4))
  expect_equal(sum(got), 5, tolerance = 1e-15)
  expect_equal(got[5:6], c(0.5, 0.5), tolerance = 1e-15)
  # Scaling the others can bring one within reach, which is set in turn.
  x <- c(2 + 9e-11, 1 - 1.05e-10, 0.5, 0.5 + 1.5e-11)
  expect_false(abs(x[2] - 1) <= samplyr:::whole_chance_tol(x[2]))
  got <- samplyr:::snap_whole_chances(x)
  expect_identical(got[1:2], c(2, 1))
  expect_equal(sum(got), 4, tolerance = 1e-15)
  expect_equal(got[3] / got[4], x[3] / x[4], tolerance = 1e-15)
  # Nothing near a whole number, nothing moves.
  x <- c(0.3, 0.7, 1, 2)
  expect_identical(samplyr:::snap_whole_chances(x), x)
  # The units left take the take left, however far that moves them.
  x <- c(rep(1 - 5e-11, 5), 1e-9)
  got <- samplyr:::snap_whole_chances(x)
  expect_identical(got[1:5], rep(1, 5))
  # About 7.5e-10, the pool's total less the five. x[1] - 1 is exact.
  expect_equal(got[6], x[6] + 5 * (x[1] - 1), tolerance = 1e-12)
  # No take is left for the last unit, or it would come within rounding of
  # zero.
  expect_null(samplyr:::snap_whole_chances(c(rep(1 - 5e-11, 5), 2.5e-10)))
  expect_null(samplyr:::snap_whole_chances(c(rep(1 - 5e-11, 5), 3e-10)))
})

test_that("a large pool spreads the rounding of many near-one chances", {
  skip_if_not_installed("survey")
  # 30,000 chances 5e-11 below one move 1.5e-6, which the last two units
  # give up: 30,001 of 30,002.
  frame <- data.frame(
    id = seq_len(30002),
    size = c(rep(1, 30000), 0.3, 0.7),
    x1 = c(rep(c(0.2, 0.6), 15000), 0.4, 0.9)
  )
  frame$size[1:30000] <- 1 - 5e-11
  frame$size[30001:30002] <- c(0.3, 0.7) * (1 + 1.5e-6)
  pik <- sondage::inclusion_prob(frame$size, 30001)
  expect_lt(max(abs(pik[1:30000] - 1)), 1e-10)
  expect_false(any(pik[1:30000] == 1))
  got <- samplyr:::snap_whole_chances(pik)
  expect_identical(got[1:30000], rep(1, 30000))
  expect_equal(sum(got), 30001, tolerance = 1e-15)
  expect_equal(
    got[30001:30002] / sum(got[30001:30002]),
    c(0.3, 0.7),
    tolerance = 1e-12
  )
  # The same result where sum() accumulates in 64 bits, as on ARM64, which
  # puts sum(pik) 5.6e-9 below the take.
  sum64 <- function(v) Reduce(`+`, v)
  expect_gt(abs(sum64(pik) - 30001), 1e-9)
  snap64 <- samplyr:::snap_whole_chances
  environment(snap64) <- list2env(
    list(sum = sum64),
    parent = asNamespace("samplyr")
  )
  expect_equal(snap64(pik), got, tolerance = 1e-15)
  expect_lt(abs(sum64(got) - 30001), 1e-10)
  checked <- character(0)
  for (method in c("cube", "cube_wr")) {
    s <- suppressMessages(
      execute(
        sampling_design() |>
          draw(n = 30001, method = method, mos = size, aux = x1),
        frame,
        seed = 1
      ),
      classes = "samplyr_message_certainty_selected"
    )
    expect_identical(nrow(s), 30001L, info = method)
    expect_identical(sum(s$id <= 30000), 30000L, info = method)
    checked <- c(checked, method)
  }
  expect_setequal(checked, c("cube", "cube_wr"))
})

test_that("a pool of chances near one keeps its take for every method", {
  skip_if_slow()
  skip_if_not_installed("survey")
  # Six units and a take of five, four units 5e-11 below a chance of one.
  e <- 5e-11
  frame <- data.frame(
    id = 1:6,
    size = c(
      rep(1, 4),
      rep(
        (1 + 4 * e) /
          (2 * (1 - e)),
        2
      )
    ),
    x1 = c(0.2, 0.5, 0.9, 0.1, 0.7, 0.4),
    x2 = c(0.3, 0.8, 0.1, 0.6, 0.2, 0.9),
    y = 1:6
  )
  checked <- character(0)
  for (method in c(pps_methods, balanced_methods, balanced_wr_methods)) {
    design <- switch(
      method,
      cube = ,
      cube_wr = sampling_design() |>
        draw(n = 5, method = method, mos = size, aux = x1),
      lpm2 = ,
      scps = sampling_design() |>
        draw(n = 5, method = method, mos = size, spread = c(x1, x2)),
      sampling_design() |> draw(n = 5, method = method, mos = size)
    )
    expect_no_error(validate_frame(design, frame))
    s <- suppressMessages(
      execute(design, frame, seed = 1, frame_digest = "full"),
      classes = "samplyr_message_certainty_selected"
    )
    chance <- 1 / s$.weight
    # The four are set whole and the other two rescaled, except under
    # Poisson, which draws with sondage's chances.
    want <- if (method %in% rounding_methods) {
      c(rep(1, 4), 0.5, 0.5)
    } else {
      sondage::inclusion_prob(frame$size, 5)
    }
    expect_equal(chance, want[s$id], tolerance = 1e-14, info = method)
    if (!identical(method, "pps_poisson")) {
      expect_identical(nrow(s), 5L, info = method)
      expect_identical(sum(s$id <= 4), 4L, info = method)
    }
    if (!method %in% c(balanced_methods, balanced_wr_methods)) {
      # The joint probabilities take the chances the draw took.
      joint <- joint_expectation(s)[[1]]
      expect_equal(
        joint_expectation(s, frame)[[1]],
        joint,
        tolerance = 1e-12,
        info = method
      )
    }
    checked <- c(checked, method)
  }
  expect_setequal(
    checked,
    c(pps_methods, balanced_methods, balanced_wr_methods)
  )
})

test_that("a pool that cannot keep its take is refused only where rounding is needed", {
  skip_if_not_installed("survey")
  # Five units 5e-11 below one leave 2.5e-10 to the sixth, so setting them
  # whole would leave it nothing.
  e <- 5e-11
  frame <- data.frame(
    id = 1:6,
    size = c(rep(1, 5), 5 * e / (1 - 5 * e)),
    x1 = c(0.2, 0.5, 0.9, 0.1, 0.7, 0.4),
    x2 = c(0.3, 0.8, 0.1, 0.6, 0.2, 0.9)
  )
  pik <- sondage::inclusion_prob(frame$size, 5)
  checked <- character(0)
  for (method in c(pps_methods, balanced_methods, balanced_wr_methods)) {
    design <- switch(
      method,
      cube = ,
      cube_wr = sampling_design() |>
        draw(n = 5, method = method, mos = size, aux = x1),
      lpm2 = ,
      scps = sampling_design() |>
        draw(n = 5, method = method, mos = size, spread = c(x1, x2)),
      sampling_design() |> draw(n = 5, method = method, mos = size)
    )
    if (method %in% c(balanced_methods, balanced_wr_methods)) {
      expect_error(
        execute(design, frame, seed = 1),
        class = "samplyr_error_chance_rounding",
        info = method
      )
    } else {
      # The other methods take sondage's chances, minimum replacement
      # included, whose whole parts are then read by sondage's rule.
      s <- execute(design, frame, seed = 1, frame_digest = "full")
      expect_equal(1 / s$.weight, pik[s$id], tolerance = 1e-14, info = method)
      if (method %in% pmr_methods) {
        pmr <- samplyr:::build_variance_input(s)$stages[[1]]$pmr
        expect_identical(pmr$whole, rep(0, nrow(s)), info = method)
      }
    }
    checked <- c(checked, method)
  }
  expect_setequal(
    checked,
    c(pps_methods, balanced_methods, balanced_wr_methods)
  )
})

test_that("a minimum-replacement pool that keeps sondage's chances reads its whole parts by sondage's rule", {
  # Unit 1 holds 2 - 1e-12 expected hits, beyond the 64 ulp sondage reads
  # as whole: one booked hit and one extra hit. The five units 5e-11 below
  # one leave too little to the last for the pool to be set whole.
  hits <- c(2 - 1e-12, rep(1 - 5e-11, 5), 2.51e-10)
  expect_null(samplyr:::snap_whole_chances(hits))
  frame <- data.frame(id = 1:7, size = hits, y = 1:7)
  checked <- character(0)
  for (method in pmr_methods) {
    s <- execute(
      sampling_design() |> draw(n = 7, method = method, mos = size),
      frame,
      seed = 2,
      frame_digest = "full"
    )
    pmr <- samplyr:::build_variance_input(s)$stages[[1]]$pmr
    at <- s$id == 1L
    expect_identical(unique(pmr$whole[at]), 1, info = method)
    expect_equal(
      unique(pmr$frac[at]),
      1 - 1e-12,
      tolerance = 1e-12,
      info = method
    )
    checked <- c(checked, method)
  }
  expect_setequal(checked, pmr_methods)
})

test_that("sondage refuses the chance the frame gives unit 1", {
  frame <- near_whole_frame(1)
  pik <- sondage::inclusion_prob(frame$size, 5L)
  expect_lt(abs(pik[1] - (1 - 5e-11)), 1e-13)
  expect_error(
    sondage::balanced_wor(pik, aux = cbind(frame$x1)),
    class = "sondage_error_invalid_pik"
  )
  frame <- near_whole_frame(2)
  hits <- sondage::expected_hits(frame$size, 5L)
  expect_lt(abs(hits[1] - (2 - 5e-11)), 1e-13)
  expect_error(
    sondage::balanced_wr(hits, aux = cbind(frame$x1)),
    class = "sondage_error_invalid_hits"
  )
})

test_that("a chance a few ulp from a whole number is that number", {
  x <- c(1 - 2^-52, 2 + 4 * 2^-52, 0.5, 3 - 1e-11, 1 - 5e-10, 1e-12, 0)
  # Each value alone, as a pool of one.
  expect_identical(
    vapply(x, samplyr:::snap_whole_chances, numeric(1)),
    c(1, 2, 0.5, 3, 1 - 5e-10, 1e-12, 0)
  )
  # The inverse of the weight is within one ulp, and reads the same parts.
  parts <- samplyr:::whole_hit_parts(1 / (1 / c(2, 49, 1 - 5e-10, 2.5)))
  expect_identical(parts$whole, c(2, 49, 0, 2))
  expect_identical(parts$frac[c(1, 2, 4)], c(0, 0, 0.5))
  expect_equal(parts$frac[3], 1 - 5e-10, tolerance = 1e-14)
})

test_that("every method draws a unit whose chance is near a whole number", {
  skip_if_slow()
  skip_if_not_installed("survey")
  checked <- character(0)
  for (method in c(pps_methods, balanced_methods, balanced_wr_methods)) {
    if (method %in% c("pps_poisson", "pps_multinomial")) {
      next
    }
    hits <- method %in% c(pmr_methods, balanced_wr_methods)
    target <- if (hits) 2 else 1
    n <- 5L
    frame <- near_whole_frame(target, n)
    design <- switch(
      method,
      cube = ,
      cube_wr = sampling_design() |>
        draw(n = n, method = method, mos = size, aux = x1),
      lpm2 = ,
      scps = sampling_design() |>
        draw(n = n, method = method, mos = size, spread = c(x1, x2)),
      sampling_design() |> draw(n = n, method = method, mos = size)
    )
    for (seed in 1:3) {
      s <- suppressMessages(
        execute(design, frame, seed = seed, frame_digest = "full"),
        classes = "samplyr_message_certainty_selected"
      )
      # A whole chance is booked: taken once, or both of its two hits.
      expect_identical(
        sum(s$id == 1L),
        as.integer(target),
        info = paste(method, seed)
      )
      expect_identical(
        1 / s$.weight[s$id == 1L][1],
        target,
        info = paste(method, seed)
      )
      expect_no_error(suppressWarnings(
        as_svrepdesign(s, type = "fay_gen_rep"),
        classes = "samplyr_warning_systematic_variance"
      ))
    }
    checked <- c(checked, method)
  }
  expect_setequal(
    checked,
    c(
      setdiff(pps_methods, c("pps_poisson", "pps_multinomial")),
      balanced_methods,
      balanced_wr_methods
    )
  )
})

test_that("a minimum-replacement stage reads the whole parts its draw booked", {
  # Unit 1 holds 2 - 5e-10 expected hits: one booked hit and one extra hit
  # of chance near one. Unit 5 holds 1 + 5e-10: one booked hit.
  frame <- data.frame(
    id = 1:5,
    size = c(2 - 5e-10, 0.75, 0.75, 0.5, 1 + 5e-10),
    y = c(2, 7, 1, 4, 3)
  )
  checked <- character(0)
  for (method in pmr_methods) {
    design <- sampling_design() |> draw(n = 5, method = method, mos = size)
    for (seed in 1:4) {
      s <- execute(design, frame, seed = seed, frame_digest = "full")
      pmr <- samplyr:::build_variance_input(s)$stages[[1]]$pmr
      expect_identical(
        pmr$whole,
        c(1, 0, 0, 0, 1)[s$id],
        info = paste(method, seed)
      )
      expect_equal(
        pmr$frac,
        (frame$size - c(1, 0, 0, 0, 1))[s$id],
        tolerance = 1e-12,
        info = paste(method, seed)
      )
      # Unit 1's second hit is its extra hit.
      expect_identical(
        any(pmr$extra[s$id == 1L]),
        sum(s$id == 1L) == 2L,
        info = paste(method, seed)
      )
    }
    checked <- c(checked, method)
  }
  expect_setequal(checked, pmr_methods)
})

test_that("the joint expected hits from the frame take the chances the draw took", {
  # Unit 1 holds 2 - 5e-11 expected hits, beyond the 64 ulp that sondage
  # reads as whole and within the distance the draw does: it is booked 2.
  frame <- data.frame(id = 1:5, size = c(2 - 5e-11, 0.75, 0.75, 0.5, 1 + 5e-11))
  checked <- character(0)
  for (method in pmr_methods) {
    s <- execute(
      sampling_design() |> draw(n = 5, method = method, mos = size),
      frame,
      seed = 1,
      frame_digest = "full"
    )
    expect_identical(sum(s$id == 1L), 2L)
    from_frame <- joint_expectation(s, frame)[[1]]
    expect_equal(
      from_frame,
      joint_expectation(s)[[1]],
      tolerance = 1e-12,
      info = method
    )
    # E(K^2) of a unit booked twice is 4.
    expect_equal(from_frame[1, 1], 4, tolerance = 1e-12, info = method)
    checked <- c(checked, method)
  }
  expect_setequal(checked, pmr_methods)
})

test_that("a stage with a certainty rule takes the same chances in its joint", {
  # Unit 1 is taken with certainty, and unit 2 then holds 2 - 5e-11 expected
  # hits of the remaining five, booked as 2.
  frame <- data.frame(
    id = 1:6,
    size = c(1000, 2 - 5e-11, 0.75, 0.75, 0.5, 1 + 5e-11)
  )
  s <- execute(
    sampling_design() |>
      draw(n = 6, method = "pps_chromy", mos = size, certainty_size = 100),
    frame,
    seed = 1,
    frame_digest = "full"
  )
  expect_identical(sum(s$id == 2L), 2L)
  from_frame <- joint_expectation(s, frame)[[1]]
  expect_equal(from_frame, joint_expectation(s)[[1]], tolerance = 1e-12)
  # The rows are the sampled units in order: 1, 2, 3, 4 and 6.
  expect_equal(diag(from_frame), c(1, 4, 0.75, 0.75, 1), tolerance = 1e-12)
})
