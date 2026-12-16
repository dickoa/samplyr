test_that("certainty_size selects large units with prob=1", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_size = 800) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), 5)
  expect_true(all(c(8, 9, 10) %in% result$id))

  certainty_rows <- result[result$id %in% c(8, 9, 10), ]
  expect_true(all(certainty_rows$.weight == 1))
  expect_true(all(certainty_rows$.certainty_1 == TRUE))

  prob_rows <- result[!result$id %in% c(8, 9, 10), ]
  expect_true(all(prob_rows$.certainty_1 == FALSE))
  expect_true(all(prob_rows$.weight > 1))
})

test_that("certainty_prop selects units above proportional threshold", {
  frame <- data.frame(
    id = 1:5,
    mos = c(10, 20, 30, 40, 900)
  )

  result <- sampling_design() |>
    draw(n = 3, method = "pps_systematic", mos = mos, certainty_prop = 0.50) |>
    execute(frame, seed = 2)

  expect_true(5 %in% result$id)

  unit5 <- result[result$id == 5, ]
  expect_equal(unit5$.weight, 1)
  expect_equal(unit5$.certainty_1, TRUE)
})

test_that("certainty_prop performs iterative selection", {
  frame <- data.frame(
    id = 1:5,
    mos = c(10, 20, 30, 40, 900)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_prop = 0.30) |>
    execute(frame, seed = 3)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.certainty_1 == TRUE))
  expect_true(all(result$.weight == 1))
})

test_that("certainty selection works with stratification", {
  frame <- data.frame(
    id = 1:8,
    stratum = rep(c("A", "B"), each = 4),
    mos = c(100, 200, 300, 1000, 50, 100, 150, 800)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 4, method = "pps_systematic", mos = mos, certainty_size = 500) |>
    execute(frame, seed = 123)

  expect_true(all(c(4, 8) %in% result$id))

  certainty_rows <- result[result$id %in% c(4, 8), ]
  expect_true(all(certainty_rows$.certainty_1 == TRUE))
})

test_that("certainty selection works with different PPS WOR methods", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  methods <- c(
    "pps_systematic",
    "pps_brewer",
    "pps_cps",
    "pps_sps",
    "pps_pareto"
  )

  for (m in methods) {
    result <- sampling_design() |>
      draw(n = 5, method = m, mos = mos, certainty_size = 900) |>
      execute(frame, seed = 2)

    expect_true(all(c(9, 10) %in% result$id), label = m)
    certainty_rows <- result[result$id %in% c(9, 10), ]
    expect_true(all(certainty_rows$.certainty_1 == TRUE), label = m)
  }
})

test_that("no certainty selection when threshold not met", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_size = 99999) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.certainty_1 == FALSE))
})

test_that("draw errors when both certainty_size and certainty_prop specified", {
  expect_error(
    sampling_design() |>
      draw(
        n = 10,
        method = "pps_brewer",
        mos = size,
        certainty_size = 1000,
        certainty_prop = 0.1
      ),
    "Specify only one of",
    class = "samplyr_error_draw_argument"
  )
})

test_that("draw errors when certainty specified without mos", {
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", certainty_size = 1000),
    "is required for PPS methods",
    class = "samplyr_error_draw_method_argument"
  )
})

test_that("draw errors when certainty specified with non-PPS method", {
  expect_warning(
    expect_error(
      sampling_design() |>
        draw(n = 10, method = "srswor", mos = size, certainty_size = 1000),
      "only available for PPS",
      class = "samplyr_error_draw_method_argument"
    ),
    "ignored for non-PPS",
    class = "samplyr_warning_draw_argument_ignored"
  )

  expect_warning(
    expect_error(
      sampling_design() |>
        draw(n = 10, method = "systematic", mos = size, certainty_prop = 0.1),
      "only available for PPS",
      class = "samplyr_error_draw_method_argument"
    ),
    "ignored for non-PPS",
    class = "samplyr_warning_draw_argument_ignored"
  )
})

test_that("draw errors for invalid certainty_size values", {
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_size = -100),
    "positive number",
    class = "samplyr_error_draw_argument"
  )

  expect_error(
    sampling_design() |>
      draw(
        n = 10,
        method = "pps_brewer",
        mos = size,
        certainty_size = c(100, 200)
      ),
    "single positive number",
    class = "samplyr_error_draw_argument"
  )
})

test_that("draw errors for invalid certainty_prop values", {
  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_prop = 0),
    "between 0 and 1",
    class = "samplyr_error_draw_argument"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_prop = 1),
    "between 0 and 1",
    class = "samplyr_error_draw_argument"
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_prop = 1.5),
    "between 0 and 1",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty selection is reproducible with same seed", {
  frame <- data.frame(
    id = 1:20,
    mos = seq(100, 2000, by = 100)
  )

  result1 <- sampling_design() |>
    draw(n = 8, method = "pps_systematic", mos = mos, certainty_size = 1500) |>
    execute(frame, seed = 12345)

  result2 <- sampling_design() |>
    draw(n = 8, method = "pps_systematic", mos = mos, certainty_size = 1500) |>
    execute(frame, seed = 12345)

  expect_equal(result1$id, result2$id)
  expect_equal(result1$.certainty_1, result2$.certainty_1)
})

test_that("certainty units have weight = 1/prob = 1", {
  frame <- data.frame(
    id = 1:10,
    mos = c(rep(100, 7), 2000, 3000, 4000)
  )

  result <- sampling_design() |>
    draw(n = 6, method = "pps_brewer", mos = mos, certainty_size = 1500) |>
    execute(frame, seed = 123)

  certainty_rows <- result[result$.certainty_1 == TRUE, ]
  expect_true(all(certainty_rows$.weight == 1))
  expect_true(all(certainty_rows$.weight == 1))

  prob_rows <- result[result$.certainty_1 == FALSE, ]
  expect_true(all(prob_rows$.weight > 0))
})

test_that("all units selected with certainty when threshold is low", {
  frame <- data.frame(
    id = 1:5,
    mos = c(100, 200, 300, 400, 500)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_size = 50) |>
    execute(frame, seed = 24)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.certainty_1 == TRUE))
  expect_true(all(result$.weight == 1))
})

test_that("certainty_prop with uniform MOS selects no units", {
  frame <- data.frame(
    id = 1:10,
    mos = rep(100, 10)
  )

  result <- sampling_design() |>
    draw(n = 5, method = "pps_systematic", mos = mos, certainty_prop = 0.20) |>
    execute(frame, seed = 40)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.certainty_1 == FALSE))
})

test_that("certainty selection preserves sample size", {
  frame <- data.frame(
    id = 1:20,
    mos = seq(100, 2000, by = 100)
  )

  for (threshold in c(500, 1000, 1500)) {
    n_certain <- sum(frame$mos >= threshold)
    if (n_certain <= 10) {
      result <- sampling_design() |>
        draw(
          n = 10,
          method = "pps_systematic",
          mos = mos,
          certainty_size = threshold
        ) |>
        execute(frame, seed = 2026)

      expect_equal(nrow(result), 10, label = paste("threshold =", threshold))
    }
  }
})

test_that("certainty_size as data frame applies stratum-specific thresholds", {
  frame <- data.frame(
    id = 1:12,
    stratum = rep(c("A", "B", "C"), each = 4),
    mos = c(
      100,
      200,
      500,
      600, # A: 500, 600 >= 400
      100,
      200,
      300,
      400, # B: none >= 800
      100,
      800,
      900,
      1000
    ) # C: 800, 900, 1000 >= 600
  )

  cert_df <- data.frame(
    stratum = c("A", "B", "C"),
    certainty_size = c(400, 800, 600)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      n = c(A = 3, B = 3, C = 4),
      method = "pps_brewer",
      mos = mos,
      certainty_size = cert_df
    ) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), 10)

  result_A <- result[result$stratum == "A", ]
  expect_true(all(c(3, 4) %in% result_A$id))
  expect_true(all(result_A[result_A$id %in% c(3, 4), ]$.certainty_1 == TRUE))

  # No unit in B reaches 800, but inclusion_prob() caps the two largest at one.
  result_B <- result[result$stratum == "B", ]
  expect_setequal(result_B$id[result_B$.certainty_1], c(7, 8))

  result_C <- result[result$stratum == "C", ]
  expect_true(all(c(10, 11, 12) %in% result_C$id))
  expect_true(all(
    result_C[result_C$id %in% c(10, 11, 12), ]$.certainty_1 == TRUE
  ))
})

test_that("certainty_prop as data frame applies stratum-specific thresholds", {
  frame <- data.frame(
    id = 1:8,
    stratum = rep(c("A", "B"), each = 4),
    mos = c(
      10,
      20,
      30,
      940, # A: total=1000, unit 4 = 94%
      100,
      100,
      100,
      100
    ) # B: all equal at 25%
  )

  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_prop = c(0.50, 0.30)
  )

  expect_warning(
    result <- sampling_design() |>
      stratify_by(stratum) |>
      draw(
        n = 5,
        method = "pps_systematic",
        mos = mos,
        certainty_prop = cert_df
      ) |>
      execute(frame, seed = 202602),
    class = "samplyr_warning_census"
  )

  result_A <- result[result$stratum == "A", ]
  expect_true(4 %in% result_A$id)
  expect_true(result_A[result_A$id == 4, ]$.certainty_1 == TRUE)

  # B is a take-all stratum, so certainty comes from the census, not 30%.
  result_B <- result[result$stratum == "B", ]
  expect_true(all(result_B$.certainty_1))
})

test_that("certainty_size data frame errors without stratification", {
  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_size = c(500, 800)
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_size = cert_df),
    "requires stratification",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_prop data frame errors without stratification", {
  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_prop = c(0.1, 0.2)
  )

  expect_error(
    sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_prop = cert_df),
    "requires stratification",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_size data frame errors with missing strata column", {
  cert_df <- data.frame(
    wrong_col = c("A", "B"),
    certainty_size = c(500, 800)
  )

  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_size = cert_df),
    "must contain every stratification variable",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_size data frame errors with missing certainty_size column", {
  cert_df <- data.frame(
    stratum = c("A", "B"),
    wrong_col = c(500, 800)
  )

  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_size = cert_df),
    "must contain",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_size data frame errors with invalid values", {
  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_size = c(-100, 800)
  )

  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_size = cert_df),
    "positive numbers",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_prop data frame errors with invalid values", {
  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_prop = c(0.1, 1.5)
  )

  expect_error(
    sampling_design() |>
      stratify_by(stratum) |>
      draw(n = 10, method = "pps_brewer", mos = size, certainty_prop = cert_df),
    "between 0 and 1",
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty data frame with multi-variable stratification works", {
  # fmt: skip
  frame <- data.frame(
    id = 1:16,
    region = rep(c("North", "South"), each = 8),
    urban = rep(c("Urban", "Rural"), times = 8),
    mos = c(
      100,
      200,
      800,
      900,
      100,
      200,
      300,
      400,
      100,
      200,
      700,
      750,
      100,
      200,
      300,
      400
    )
  )

  cert_df <- data.frame(
    region = c("North", "North", "South", "South"),
    urban = c("Urban", "Rural", "Urban", "Rural"),
    certainty_size = c(700, 350, 600, 350)
  )

  result <- sampling_design() |>
    stratify_by(region, urban) |>
    draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = cert_df) |>
    execute(frame, seed = 20260205)

  expect_equal(nrow(result), 12)

  north <- result[result$region == "North", ]
  expect_true(all(c(3, 4) %in% north$id))
  expect_true(all(
    north[north$id %in% c(3, 4), ]$.certainty_1 == TRUE
  ))
})

test_that("certainty_overflow cannot exclude the remaining population", {
  frame <- data.frame(id = 1:10, mos = seq(100, 1000, 100))
  design <- sampling_design() |>
    draw(
      n = 2,
      method = "pps_systematic",
      mos = mos,
      certainty_size = 700,
      certainty_overflow = "allow"
    )
  expect_error(
    execute(design, frame, seed = 42),
    class = "samplyr_error_certainty_zero_probability"
  )
})

test_that("certainty_overflow = 'allow' works with certainty_prop cascade", {
  frame <- data.frame(
    id = 1:5,
    mos = c(10, 20, 30, 40, 900)
  )

  result <- sampling_design() |>
    draw(
      n = 1,
      method = "pps_systematic",
      mos = mos,
      certainty_prop = 0.30,
      certainty_overflow = "allow"
    ) |>
    execute(frame, seed = 1)

  expect_true(nrow(result) >= 1)
  expect_true(all(result$.weight == 1))
  expect_true(all(result$.certainty_1 == TRUE))
})

test_that("certainty_overflow = 'allow' with stratification", {
  frame <- data.frame(
    id = 1:8,
    stratum = rep(c("A", "B"), each = 4),
    mos = c(100, 200, 300, 1000, 50, 100, 150, 800)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      n = 1,
      method = "pps_systematic",
      mos = mos,
      certainty_size = 50,
      certainty_overflow = "allow"
    ) |>
    execute(frame, seed = 1)

  expect_true(nrow(result) >= 2)
  expect_true(all(result$.weight == 1))
  expect_true(all(result$.certainty_1 == TRUE))
})

test_that("certainty_overflow defaults to an error on an above-target census", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  expect_error(
    sampling_design() |>
      draw(n = 2, method = "pps_systematic", mos = mos, certainty_size = 50) |>
      execute(frame, seed = 42),
    "exceeds target sample size",
    class = "samplyr_error_certainty_overflow"
  )
})

test_that("certainty_overflow validates input", {
  expect_error(
    sampling_design() |>
      draw(
        n = 10,
        method = "pps_brewer",
        mos = size,
        certainty_size = 500,
        certainty_overflow = "invalid"
      ),
    class = "samplyr_error_draw_argument"
  )
})

test_that("certainty_overflow = 'allow' returns exact certainty count when all are certain", {
  frame <- data.frame(
    id = 1:5,
    mos = c(100, 200, 300, 400, 500)
  )

  result <- sampling_design() |>
    draw(
      n = 2,
      method = "pps_systematic",
      mos = mos,
      certainty_size = 50,
      certainty_overflow = "allow"
    ) |>
    execute(frame, seed = 1)

  expect_equal(nrow(result), 5)
  expect_true(all(result$.certainty_1 == TRUE))
  expect_true(all(result$.weight == 1))
})

test_that("certainty_overflow error message mentions allow option", {
  frame <- data.frame(
    id = 1:10,
    mos = c(100, 200, 300, 400, 500, 600, 700, 800, 900, 1000)
  )

  expect_error(
    sampling_design() |>
      draw(n = 2, method = "pps_systematic", mos = mos, certainty_size = 50) |>
      execute(frame, seed = 42),
    "certainty_overflow",
    class = "samplyr_error_certainty_overflow"
  )
})

test_that("a stratum missing from the certainty data frame has no threshold", {
  frame <- data.frame(
    id = 1:12,
    stratum = rep(c("A", "B", "C"), each = 4),
    mos = c(100, 200, 500, 600, 100, 200, 500, 600, 100, 200, 500, 600)
  )

  cert_df <- data.frame(
    stratum = c("A", "B"),
    certainty_size = c(400, 400)
  )

  result <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 3, method = "pps_brewer", mos = mos, certainty_size = cert_df) |>
    execute(frame, seed = 1)

  result_A <- result[result$stratum == "A", ]
  expect_true(any(result_A$.certainty_1 == TRUE))

  # C has no threshold, but its two largest units still cap at one.
  result_C <- result[result$stratum == "C", ]
  expect_setequal(result_C$id[result_C$.certainty_1], c(11, 12))
})

# Resolved certainty: .certainty_k records an inclusion probability of one
# however it arose, not membership of an explicit certainty rule. Frames
# below are fully deterministic so the resolved probabilities are exact.

# Three dominant units cap at one under n = 10, and the remaining 57 share the
# residual take at 0.1228 each.
dominant_frame <- function() {
  data.frame(id = seq_len(60), mos = c(500, 400, 300, rep(10, 57)))
}

test_that("automatic capping sets certainty for every fixed-size PPS-WOR method", {
  frame <- dominant_frame()

  for (method in c(
    "pps_brewer",
    "pps_systematic",
    "pps_cps",
    "pps_sampford",
    "pps_sps",
    "pps_pareto"
  )) {
    result <- sampling_design() |>
      draw(n = 10, method = method, mos = mos) |>
      execute(frame, seed = 2)

    expect_setequal(result$id[result$.certainty_1], c(1, 2, 3))
    expect_equal(
      result$.certainty_1,
      is_certainty_probability(1 / result$.weight),
      info = method
    )
  }
})

test_that("a certainty rule's remainder can create further certainty units", {
  # Removing unit 1 shrinks the total, so units 2 and 3 cap in the remainder.
  frame <- data.frame(id = seq_len(53), mos = c(1000, 500, 400, rep(10, 50)))

  result <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos, certainty_size = 900) |>
    execute(frame, seed = 1)

  expect_setequal(result$id[result$.certainty_1], c(1, 2, 3))
  expect_true(all(result$.weight[result$.certainty_1] == 1))
})

test_that("cube certainty is resolved from the inclusion probabilities", {
  frame <- dominant_frame()
  frame$x <- rep(c(1, 2), length.out = 60)

  result <- sampling_design() |>
    draw(n = 10, method = "cube", mos = mos, aux = c(x)) |>
    execute(frame, seed = 3)

  expect_true(".certainty_1" %in% names(result))
  expect_setequal(result$id[result$.certainty_1], c(1, 2, 3))
})

test_that("custom balanced and custom WOR methods resolve certainty", {
  on.exit(
    {
      sondage::unregister_method("cert_wor")
      sondage::unregister_method("cert_bal")
    },
    add = TRUE
  )
  top_n_fn <- function(pik, n = NULL, prn = NULL, ...) {
    order(pik, decreasing = TRUE)[seq_len(n)]
  }
  sondage::register_method(
    "cert_wor",
    "wor",
    sample_fn = top_n_fn,
    probabilities = "exact"
  )
  sondage::register_method(
    "cert_bal",
    "balanced",
    sample_fn = top_n_fn,
    probabilities = "exact"
  )

  frame <- dominant_frame()

  for (method in c("pps_cert_wor", "balanced_cert_bal")) {
    result <- sampling_design() |>
      draw(n = 10, method = method, mos = mos) |>
      execute(frame, seed = 4)

    expect_setequal(result$id[result$.certainty_1], c(1, 2, 3))
  }
})

test_that("expected hits of one or more are never certainty", {
  frame <- dominant_frame()

  for (method in c("pps_multinomial", "pps_chromy", "pps_systematic_mr")) {
    result <- sampling_design() |>
      draw(n = 10, method = method, mos = mos) |>
      execute(frame, seed = 5)

    expect_gt(max(1 / result$.weight), 1)
    expect_false(any(result$.certainty_1))
  }
})

test_that("certainty propagates per stage in stratified and clustered designs", {
  frame <- data.frame(
    id = seq_len(80),
    stratum = rep(c("A", "B"), each = 40),
    mos = rep(c(500, 400, 300, rep(10, 37)), times = 2)
  )

  strat <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 8, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 6)

  # Each stratum caps its own three dominant units.
  expect_equal(sum(strat$.certainty_1), 6L)
  expect_equal(
    as.vector(tapply(strat$.certainty_1, strat$stratum, sum)),
    c(3L, 3L)
  )

  clustered <- data.frame(
    psu = rep(seq_len(20), each = 5),
    id = seq_len(100),
    mos = rep(c(500, 400, 300, rep(10, 17)), each = 5)
  )

  multi <- sampling_design() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_brewer", mos = mos) |>
    add_stage() |>
    draw(n = 2) |>
    execute(clustered, seed = 7)

  expect_setequal(unique(multi$psu[multi$.certainty_1]), c(1, 2, 3))
  # Stage 2 is equal-probability, so it has no certainty column.
  expect_false(".certainty_2" %in% names(multi))
})

test_that("equal-probability stages have no certainty column", {
  frame <- dominant_frame()

  for (design in list(
    sampling_design() |> draw(n = 10),
    sampling_design() |> draw(n = 10, method = "systematic"),
    sampling_design() |> draw(frac = 0.2, method = "bernoulli"),
    sampling_design() |> draw(n = 60)
  )) {
    result <- execute(design, frame, seed = 8)
    expect_false(".certainty_1" %in% names(result))
  }
})

test_that("sample certainty flags agree with the frame digest", {
  frame <- dominant_frame()

  result <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = mos) |>
    execute(frame, seed = 9, frame_digest = "full")

  units <- frame_summary(result, detail = "unit")
  selected <- units[units$is_selected, ]

  expect_identical(
    as.logical(selected$is_certainty),
    as.logical(result$.certainty_1)
  )
  expect_identical(
    as.logical(units$is_certainty),
    is_certainty_probability(units$chance)
  )
})

test_that("stratified cube resolves certainty and exports a take-all stratum", {
  skip_if_not_installed("survey")

  # draw_balanced_stratified() bypasses draw_sample() and sets certainty itself.
  frame <- data.frame(
    id = seq_len(80),
    h = rep(c("A", "B"), each = 40),
    mos = rep(c(500, 400, 300, rep(10, 37)), times = 2),
    x = rep(c(1, 2), length.out = 80)
  )
  frame$y <- frame$mos * 2 + (frame$id %% 5)

  result <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 10, method = "cube", mos = mos, aux = c(x)) |>
    execute(frame, seed = 1, frame_digest = "full")

  expect_true(".certainty_1" %in% names(result))
  # Each stratum caps its own three dominant units.
  expect_equal(sum(result$.certainty_1), 6L)
  expect_setequal(result$mos[result$.certainty_1], c(500, 400, 300))

  units <- frame_summary(result, detail = "unit")
  selected <- units[units$is_selected, ]
  expect_identical(
    as.logical(selected$is_certainty),
    as.logical(result$.certainty_1)
  )

  expect_true(grepl(
    "cert_stratum|strata_1",
    deparse(as_svydesign(result)$call$strata)
  ))
})

test_that("every unequal-probability stage has a consistent certainty column", {
  # A selection path that builds its own result must not omit the column.
  frame <- dominant_frame()
  frame$x <- rep(c(1, 2), length.out = nrow(frame))

  designs <- list(
    pps_brewer = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = mos),
    pps_poisson = sampling_design() |>
      draw(n = 10, method = "pps_poisson", mos = mos),
    cube = sampling_design() |>
      draw(n = 10, method = "cube", mos = mos, aux = c(x)),
    cube_stratified = sampling_design() |>
      stratify_by(x) |>
      draw(n = 5, method = "cube", mos = mos, aux = c(id)),
    pps_certainty = sampling_design() |>
      draw(n = 10, method = "pps_brewer", mos = mos, certainty_size = 250)
  )

  for (name in names(designs)) {
    # dominant_frame() saturates, so the Poisson design warns of a shortfall.
    result <- suppressWarnings(
      execute(designs[[name]], frame, seed = 3),
      classes = "samplyr_warning_poisson_shortfall"
    )
    expect_true(".certainty_1" %in% names(result), info = name)
    expect_identical(
      result$.certainty_1,
      is_certainty_probability(1 / result$.weight_1),
      info = name
    )
  }
})

test_that("the certainty tolerance is an exactness test", {
  # Probability one is assigned exactly, so the tolerance absorbs a few eps.
  expect_true(is_certainty_probability(1))
  expect_true(is_certainty_probability(1 - 10 * .Machine$double.eps))
  expect_false(is_certainty_probability(1 - sqrt(.Machine$double.eps)))
  expect_false(is_certainty_probability(1 - 1e-8))
  expect_false(is_certainty_probability(0.999))
  expect_false(is_certainty_probability(NA_real_))
  expect_false(is_certainty_probability(NaN))
  expect_false(is_certainty_probability(Inf))
})

test_that("an error inside a stratum keeps its class and names the stratum", {
  frame <- data.frame(
    s = rep(c("a", "b"), each = 5),
    id = 1:10,
    mos = c(10, 10, 10, 10, 10, 100, 100, 1, 1, 1)
  )
  design <- sampling_design() |>
    stratify_by(s) |>
    draw(n = 2, method = "pps_brewer", mos = mos, certainty_size = 50)
  err <- tryCatch(execute(design, frame, seed = 1), error = identity)
  expect_s3_class(err, "samplyr_error_certainty_zero_probability")
  expect_identical(names(err$body), c("x", "i", "i"))
  expect_identical(
    cli::ansi_strip(unname(err$body[[3]])),
    "In stratum \"b\""
  )
})

test_that("a certainty error names the stratum or pool by its values at every entry point", {
  frame <- data.frame(
    id = 1:12,
    sector = rep(c("Food", "Textile"), 6),
    size = rep(c("Large", "Small"), each = 6),
    emp = c(900, 800, 700, 600, 10, 12, 5, 6, 7, 8, 9, 11)
  )
  one <- sampling_design() |>
    stratify_by(sector, size) |>
    draw(n = 1, method = "pps_brewer", mos = emp, certainty_size = 500)
  nested_frame <- data.frame(ea = rep(1:2, each = 12), frame[rep(1:12, 2), ])
  nested_frame$uid <- seq_len(nrow(nested_frame))
  nested <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 2) |>
    add_stage() |>
    stratify_by(sector, size) |>
    draw(n = 1, method = "pps_brewer", mos = emp, certainty_size = 500)
  context <- function(expr) {
    err <- tryCatch(expr, error = identity)
    expect_s3_class(err, "samplyr_error_certainty_zero_probability")
    cli::ansi_strip(unname(err$body[names(err$body) == "i"]))
  }
  stage_1 <- "In stratum \"Food/Large\""
  expect_contains(context(execute(one, frame, seed = 1)), stage_1)
  expect_contains(context(validate_frame(one, frame)), stage_1)
  expect_contains(context(frame_summary(one, frame)), stage_1)
  expect_contains(context(variance_estimators(one, frame)), stage_1)
  stage_2 <- "In pool \"1 > Food/Large\""
  expect_contains(context(execute(nested, nested_frame, seed = 1)), stage_2)
  expect_contains(context(validate_frame(nested, nested_frame)), stage_2)
  expect_contains(
    context(exante_expectation(nested, nested_frame, key = uid)),
    stage_2
  )
  err <- tryCatch(execute(one, frame, seed = 1), error = identity)
  expect_match(
    cli::ansi_strip(conditionMessage(err)),
    "Found 2 certainty units for `n` = 1, leaving 1 unit unselectable",
    fixed = TRUE
  )
})

## Units selected with certainty by their size, without a declared rule

capture_certainty_selected <- function(expr) {
  found <- list()
  withCallingHandlers(
    force(expr),
    samplyr_message_certainty_selected = function(m) {
      found[[length(found) + 1L]] <<- m
      invokeRestart("muffleMessage")
    }
  )
  found
}

calibrated_frame <- function() {
  # In "a" the first unit's share is 100/108, above 1/3, so it is certain.
  # In "b" every share is 1/8, below 1/3.
  data.frame(
    st = rep(c("a", "b"), each = 9),
    id = 1:18,
    size = c(100, rep(1, 8), rep(1, 9))
  )
}

test_that("units certain by their size are reported once, by pool", {
  sample <- NULL
  found <- capture_certainty_selected(
    sample <- sampling_design() |>
      stratify_by(st) |>
      draw(n = 3, method = "pps_systematic", mos = size) |>
      execute(calibrated_frame(), seed = 1)
  )
  expect_length(found, 1L)
  expect_identical(found[[1]]$stage, 1L)
  expect_identical(found[[1]]$payload$pool_keys, "a")
  expect_identical(found[[1]]$payload$n_certain, 1L)
  expect_identical(found[[1]]$payload$n_pools, 2L)
  expect_identical(sample$id[sample$.certainty_1], 1L)
  expect_match(conditionMessage(found[[1]]), "1 unit in 1 of 2 pools")

  # Replicates report the shared finding once.
  found <- capture_certainty_selected(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = 3, method = "pps_systematic", mos = size) |>
      execute(calibrated_frame(), seed = 1, reps = 3)
  )
  expect_length(found, 1L)
})

test_that("an unstratified draw reports its certain units without pools", {
  frame <- calibrated_frame()[1:9, ]
  found <- capture_certainty_selected(
    sampling_design() |>
      draw(n = 3, method = "pps_brewer", mos = size) |>
      execute(frame, seed = 1)
  )
  expect_length(found, 1L)
  expect_identical(found[[1]]$payload$pool_keys, character(0))
  expect_identical(found[[1]]$payload$n_certain, 1L)
  expect_match(conditionMessage(found[[1]]), "1 unit is selected")
})

test_that("a declared rule, a take-all pool and other routes are silent", {
  frame <- calibrated_frame()
  run <- function(...) {
    capture_certainty_selected(suppressWarnings(
      sampling_design() |>
        stratify_by(st) |>
        draw(...) |>
        execute(frame, seed = 1),
      classes = "samplyr_warning_poisson_shortfall"
    ))
  }
  expect_length(
    run(n = 3, method = "pps_systematic", mos = size, certainty_size = 50),
    0L
  )
  expect_length(
    run(n = 3, method = "pps_systematic", mos = size, certainty_prop = 0.5),
    0L
  )
  expect_length(run(n = 9, method = "pps_systematic", mos = size), 0L)
  expect_length(run(n = 3, method = "pps_poisson", mos = size), 0L)
  expect_length(run(n = 3, method = "pps_multinomial", mos = size), 0L)
  expect_length(run(n = 3), 0L)
})

test_that("a later stage reports its pools under their parent", {
  frame <- calibrated_frame()
  found <- capture_certainty_selected(
    sampling_design() |>
      add_stage() |>
      cluster_by(st) |>
      draw(n = 2) |>
      add_stage() |>
      draw(n = 3, method = "pps_systematic", mos = size) |>
      execute(frame, seed = 1)
  )
  expect_length(found, 1L)
  expect_identical(found[[1]]$stage, 2L)
  expect_identical(found[[1]]$payload$n_certain, 1L)
})

test_that("a take-all pool adds nothing to the count of another", {
  frame <- rbind(
    calibrated_frame(),
    data.frame(st = "c", id = 19:21, size = c(5, 6, 7))
  )
  found <- capture_certainty_selected(
    sampling_design() |>
      stratify_by(st) |>
      draw(n = c(a = 3, b = 3, c = 3), method = "pps_systematic", mos = size) |>
      execute(frame, seed = 1)
  )
  expect_length(found, 1L)
  expect_identical(found[[1]]$payload$pool_keys, "a")
  expect_identical(found[[1]]$payload$n_certain, 1L)
  expect_identical(found[[1]]$payload$n_pools, 3L)
})

## The units selected with certainty in each pool, in frame_summary()

late_certain_frame <- function() {
  # The dominant unit is the last of the second pool, so it is the last
  # row of the sample and the first once rows are sorted by size.
  data.frame(
    st = rep(c("a", "b"), each = 9),
    id = 1:18,
    size = c(rep(1, 9), rep(1, 8), 100)
  )
}

test_that("a preview counts the units each pool will take with certainty", {
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_systematic", mos = size)
  pools <- frame_summary(design, late_certain_frame(), detail = "pool")
  expect_identical(pools$st, c("a", "b"))
  expect_identical(pools$n_certainty, c(0L, 1L))
  expect_identical(frame_summary(design, late_certain_frame())$n_certainty, 1)
})

test_that("after the draw the count follows the sample's rows by id", {
  design <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_systematic", mos = size)
  sample <- suppressMessages(
    execute(design, late_certain_frame(), seed = 1),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(sample$id[sample$.certainty_1], 18L)
  expect_identical(
    frame_summary(sample, detail = "pool")$n_certainty,
    c(0L, 1L)
  )
  sorted <- dplyr::arrange(sample, dplyr::desc(size))
  expect_identical(
    frame_summary(sorted, detail = "pool")$n_certainty,
    c(0L, 1L)
  )

  replicated <- suppressMessages(
    execute(design, late_certain_frame(), seed = 1, reps = 2),
    classes = "samplyr_message_certainty_selected"
  )
  pools <- frame_summary(replicated, detail = "pool")
  expect_identical(pools$n_certainty[pools$st == "b"], c(1L, 1L))
  expect_identical(pools$n_certainty[pools$st == "a"], c(0L, 0L))

  # Replicates can record the certain unit under different unit ids.
  poura <- bfa_eas[
    bfa_eas$commune == "Poura" &
      bfa_eas$urban_rural == "Urban",
  ]
  replicated <- suppressMessages(
    sampling_design() |>
      draw(n = 12, method = "pps_systematic", mos = households) |>
      execute(poura, seed = 1, reps = 3),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(
    frame_summary(replicated, detail = "pool")$n_certainty,
    c(1L, 1L, 1L)
  )
})

test_that("a take-all pool counts every unit as certain and a multinomial pool reports NA", {
  frame <- late_certain_frame()
  whole <- sampling_design() |>
    stratify_by(st) |>
    draw(n = c(a = 9, b = 3), method = "pps_systematic", mos = size)
  expect_identical(
    frame_summary(whole, frame, detail = "pool")$n_certainty,
    c(9L, 1L)
  )
  hits <- sampling_design() |>
    stratify_by(st) |>
    draw(n = 3, method = "pps_multinomial", mos = size)
  expect_identical(
    frame_summary(hits, frame, detail = "pool")$n_certainty,
    c(NA_integer_, NA_integer_)
  )
  drawn <- execute(hits, frame, seed = 1)
  expect_identical(
    frame_summary(drawn, detail = "pool")$n_certainty,
    c(NA_integer_, NA_integer_)
  )
})

test_that("a clustered stage counts its certain clusters", {
  frame <- late_certain_frame()
  frame$cl <- frame$id
  design <- sampling_design() |>
    stratify_by(st) |>
    cluster_by(cl) |>
    draw(n = 3, method = "pps_systematic", mos = size)
  expect_identical(
    frame_summary(design, frame, detail = "pool")$n_certainty,
    c(0L, 1L)
  )
  sample <- suppressMessages(
    execute(design, frame, seed = 1),
    classes = "samplyr_message_certainty_selected"
  )
  expect_identical(
    frame_summary(sample, detail = "pool")$n_certainty,
    c(0L, 1L)
  )
})

test_that("pps_poisson certainty counts toward the fraction's total target", {
  # One unit dominates, so certainty selection triggers.
  frame <- data.frame(
    id = 1:10,
    size = c(500, rep(10, 9))
  )
  # The expected total is 3, including the certainty unit.
  result <- sampling_design() |>
    draw(
      method = "pps_poisson",
      mos = size,
      frac = 0.3,
      certainty_prop = 0.5
    ) |>
    execute(frame, seed = 42)

  cert_rows <- result[result$.certainty_1 == TRUE, ]
  expect_equal(unique(cert_rows$.weight_1), 1)

  # The two remaining expected selections are spread over nine equal units.
  non_cert <- result[result$.certainty_1 == FALSE, ]
  expect_gt(nrow(non_cert), 0)
  expect_equal(non_cert$.weight_1, rep(9 / 2, nrow(non_cert)))
})
