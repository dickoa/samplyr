# Coverage for print formatting helpers: stage labels, the scope qualifier
# on scalar/named n, control variables, and the incomplete-stage notice.

test_that("print shows stage labels, allocation scope, and control variables", {
  design <- sampling_design(title = "Demo") |>
    add_stage(label = "Districts") |>
    stratify_by(stratum, alloc = "proportional") |>
    draw(n = 20, method = "systematic", control = c(cluster, y))

  out <- capture.output(print(design))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "Districts")
  expect_match(txt, "total") # alloc set -> n is the total
  expect_match(txt, "control = ")
})

test_that("print qualifies a scalar n as per-stratum when no alloc is given", {
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = 10)

  txt <- paste(capture.output(print(design)), collapse = "\n")
  expect_match(txt, "per stratum")
})

test_that("print describes a named per-stratum n vector", {
  design <- sampling_design() |>
    stratify_by(stratum) |>
    draw(n = c(A = 5, B = 5, C = 5, D = 5))

  txt <- paste(capture.output(print(design)), collapse = "\n")
  expect_match(txt, "per stratum")
})

design_lines <- function(design, width = 80L) {
  withr::with_options(list(width = width), format(design))
}

## The draw line of a stage, with its continuation lines joined
draw_text <- function(design) {
  out <- design_lines(design, width = 200L)
  out[startsWith(out, "  draw  ")]
}

test_that("print shows certainty and empty-sample settings unless default", {
  plain <- sampling_design() |>
    draw(n = 10, method = "pps_brewer", mos = households)
  # Nothing follows the measure of size when every setting is the default.
  expect_identical(
    draw_text(plain),
    "  draw      pps_brewer, n = 10, mos = households"
  )

  set <- sampling_design() |>
    draw(
      frac = 0.1,
      method = "pps_brewer",
      mos = households,
      certainty_size = 800,
      certainty_overflow = "allow",
      on_empty = "warn",
      round = "nearest"
    )
  expect_identical(
    draw_text(set),
    paste(
      "  draw      pps_brewer, frac = 0.1, mos = households,",
      "certainty_size = 800, certainty_overflow = allow, on_empty = warn,",
      "round = nearest"
    )
  )

  thresholds <- data.frame(stratum = c("A", "B"), certainty_prop = 0.2)
  by_stratum <- sampling_design() |>
    stratify_by(stratum) |>
    draw(
      n = 5,
      method = "pps_brewer",
      mos = households,
      certainty_prop = thresholds
    )
  expect_identical(
    draw_text(by_stratum),
    paste(
      "  draw      pps_brewer, n = 5 (per stratum), mos = households,",
      "certainty_prop = <data frame, per stratum>"
    )
  )
})

test_that("print says when a stage has no draw", {
  design <- sampling_design() |>
    add_stage(label = "Incomplete")
  expect_identical(
    design_lines(design),
    c(
      "Sampling design (1 stage)",
      "",
      "Stage 1: Incomplete",
      "  draw      (not set)"
    )
  )
})

test_that("print writes the agreed design layout", {
  design <- sampling_design(title = "Burkina household survey") |>
    add_stage(label = "EAs") |>
    stratify_by(region, urban_rural, alloc = "proportional") |>
    cluster_by(ea_id) |>
    draw(
      n = 300,
      method = "pps_brewer",
      mos = households,
      certainty_size = 800
    ) |>
    add_stage(label = "Households") |>
    draw(n = 12, reserve = 3)
  expect_identical(
    design_lines(design, width = 60L),
    c(
      "Burkina household survey (2 stages)",
      "",
      "Stage 1: EAs",
      "  stratify  region, urban_rural (proportional)",
      "  cluster   ea_id",
      "  draw      pps_brewer, n = 300 (total), mos = households,",
      "            certainty_size = 800",
      "",
      "Stage 2: Households",
      "  draw      srswor, n = 12 (per ea_id), reserve = 3"
    )
  )
  expect_identical(
    design_lines(design, width = 80L)[6],
    "  draw      pps_brewer, n = 300 (total), mos = households, certainty_size = 800"
  )
  expect_identical(design_lines(sampling_design()), "Sampling design (empty)")
  expect_identical(
    design_lines(sampling_design(title = "2024 DHS")),
    "2024 DHS (empty)"
  )
  expect_output(out <- withVisible(print(design)))
  expect_identical(out$value, design)
  expect_false(out$visible)
  expect_identical(capture.output(print(design)), format(design))
})

test_that("print writes user labels literally on one line", {
  design <- sampling_design(title = "Survey {2024}\nwave 2") |>
    add_stage(label = "Zone {A}\tB") |>
    draw(n = 2)
  expect_identical(
    design_lines(design)[c(1, 3)],
    c("Survey {2024}\\nwave 2 (1 stage)", "Stage 1: Zone {A}\\tB")
  )
})

test_that("print wraps a long title and stage labels under the label", {
  design <- sampling_design(
    title = "Burkina Faso household budget and living conditions survey 2026"
  ) |>
    add_stage(
      "Enumeration areas drawn with probability proportional to size"
    ) |>
    cluster_by(ea_id) |>
    draw(n = 2, method = "pps_brewer", mos = households) |>
    add_stage("Households drawn by simple random sampling in each area") |>
    draw(n = 3)
  out <- design_lines(design, width = 60L)
  expect_identical(
    out[c(1:2, 4:5, 9:10)],
    c(
      "Burkina Faso household budget and living conditions survey",
      "2026 (2 stages)",
      "Stage 1: Enumeration areas drawn with probability",
      "         proportional to size",
      "Stage 2: Households drawn by simple random sampling in each",
      "         area"
    )
  )
  expect_true(all(fmt_display_width(out) <= 60L))
  withr::local_options(width = 60L)
  expect_identical(capture.output(print(design)), format(design))
  sample <- execute(design, bfa_eas, seed = 1, stages = 1)
  out <- format(summary(sample))
  expect_true(all(fmt_display_width(out) <= 60L))
  expect_identical(capture.output(print(summary(sample))), out)
  at <- match(
    "Stage 2: Households drawn by simple random sampling in each",
    out
  )
  expect_identical(
    out[at + 0:1],
    c(
      "Stage 2: Households drawn by simple random sampling in each",
      "         area (not drawn)"
    )
  )
})

test_that("print keeps the key of a named n", {
  one <- sampling_design() |>
    stratify_by(region) |>
    draw(n = c(north = 2))
  expect_identical(draw_text(one), "  draw      srswor, n = 2 (north)")
})

test_that("print shows a single control variable without c() wrapping", {
  design <- sampling_design() |>
    draw(n = 5, method = "systematic", control = cluster)

  txt <- paste(capture.output(print(design)), collapse = "\n")
  expect_match(txt, "control = cluster")
})

test_that("compact coverage omits the universe after a WR ancestor", {
  frame <- data.frame(
    psu = rep(1:2, each = 5),
    unit = rep(1:5, 2)
  )
  sample <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 3, method = "srswr") |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 3)

  header <- tbl_sum(sample)
  expect_identical(unname(header["Sampling"]), "2 stages | 6 units")
  expect_false(grepl("/10 units", unname(header["Sampling"]), fixed = TRUE))

  printed <- format(summary(sample))
  expect_identical(printed[2], "6 rows, seed 3")
  expect_false(any(grepl("/10", printed, fixed = TRUE)))
})

test_that("print shows balanced and spatial declarations compactly", {
  cube <- sampling_design() |>
    draw(
      n = 10,
      method = "cube",
      mos = size,
      aux = c(x, bound(group))
    )
  expect_identical(
    draw_text(cube),
    "  draw      cube, n = 10, mos = size, aux = x, bound(group)"
  )

  spatial <- sampling_design() |>
    draw(n = 10, method = "lpm2", spread = c(longitude, latitude))
  expect_identical(
    draw_text(spatial),
    "  draw      lpm2, n = 10, spread = longitude, latitude"
  )
})

## The coverage line counts units of one frame

coverage_fixture <- function() {
  frame <- data.frame(psu = rep(1:20, each = 6), id = 1:120)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 5) |>
    add_stage() |>
    draw(n = 2)
  list(frame = frame, design = design)
}

sampling_line <- function(s) {
  grep(
    "Sampling:",
    cli::ansi_strip(utils::capture.output(print(s, n = 0))),
    value = TRUE
  )
}

test_that("one shared frame gives units selected out of its rows", {
  fx <- coverage_fixture()
  s <- execute(fx$design, fx$frame, seed = 1)
  expect_identical(
    sampling_line(s),
    paste0("# Sampling:     2 stages | 10/", nrow(fx$frame), " units")
  )
  expect_identical(
    format(summary(s))[2],
    paste0("10/", nrow(fx$frame), " rows, seed 1")
  )
})

test_that("separate registers and a continuation give the count alone", {
  fx <- coverage_fixture()
  psus <- fx$frame[!duplicated(fx$frame$psu), "psu", drop = FALSE]
  registers <- execute(fx$design, list(psus, fx$frame), seed = 1)
  expect_identical(
    sampling_line(registers),
    "# Sampling:     2 stages | 10 units"
  )
  expect_identical(format(summary(registers))[2], "10 rows, seed 1")

  first <- execute(fx$design, fx$frame, stages = 1, seed = 1)
  listing <- fx$frame[fx$frame$psu %in% first$psu, ]
  listing <- listing[rep(seq_len(nrow(listing)), 2), ]
  listing$id <- seq_len(nrow(listing))
  continued <- execute(first, listing, seed = 2)
  expect_identical(
    sampling_line(continued),
    "# Sampling:     2 stages | 10 units"
  )
})

## summary() returns what it prints

test_that("the summary object's figures are the package's own", {
  cut <- stats::quantile(ken_enterprises$revenue_millions, 0.99)
  design <- sampling_design() |>
    stratify_by(sector) |>
    draw(
      n = 80,
      method = "pps_brewer",
      mos = revenue_millions,
      certainty_size = cut
    )
  for (digest in c("summary", "full", "none")) {
    s <- execute(design, ken_enterprises, seed = 1, frame_digest = digest)
    x <- summary(s)
    expect_s3_class(x, "summary_tbl_sample")
    expect_identical(x$n, nrow(s))
    expect_equal(x$design_effect, design_effect(s))
    expect_equal(x$effective_n, effective_n(s))
    expect_identical(x$certainty, c(stage_1 = sum(s$.certainty_1)))
    # The certainty count reaches the print under every digest mode.
    printed <- utils::capture.output(print(x))
    expect_true(
      paste0("  certainty  ", sum(s$.certainty_1), " units") %in% printed,
      label = digest
    )
  }
})

test_that("a clustered stage counts certainty units, not their rows", {
  frame <- data.frame(psu = rep(1:30, each = 4), id = 1:120)
  frame$size <- rep(c(80, 60, rep(5, 28)), each = 4)
  s <- sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(n = 6, method = "pps_brewer", mos = size, certainty_size = 50) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, seed = 1)
  expect_identical(
    summary(s)$certainty[["stage_1"]],
    length(unique(s$psu[s$.certainty_1]))
  )
  expect_identical(summary(s)$certainty[["stage_1"]], 2L)
})

## Long key lists keep their count outside the quotes

test_that("a truncated key list never quotes its remainder", {
  frame <- data.frame(st = paste0("s", 1:100), id = 1:100)
  messages <- c(
    conditionMessage(tryCatch(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = c(s1 = 1, s2 = 1)) |>
        execute(frame, seed = 1),
      error = identity
    )),
    conditionMessage(tryCatch(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = data.frame(st = c("s1", "s2"), n = 1)) |>
        execute(frame, seed = 1),
      error = identity
    )),
    conditionMessage(tryCatch(
      sampling_design() |>
        stratify_by(st) |>
        draw(n = stats::setNames(rep(1, 60), paste0("z", 1:60))) |>
        execute(frame, seed = 1),
      error = identity
    ))
  )
  plain <- cli::ansi_strip(messages)
  expect_false(any(grepl("\"... and", plain, fixed = TRUE)))
  expect_true(all(grepl("and [0-9]+ more", plain)))

  # The formatters return every key and leave the bound to the message.
  keys <- data.frame(st = paste0("s", 1:100), g = "x")
  expect_identical(format_key_labels(keys, "st"), keys$st)
  expect_identical(format_key_preview(keys), paste0(keys$st, "/x"))
  expect_identical(
    format_key_preview(data.frame(a = c(1, 10, 100), b = "x")),
    c("1/x", "10/x", "100/x")
  )
})
