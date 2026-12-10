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

design_lines <- function(design, width = 80L) {
  withr::with_options(list(width = width), format(design))
}

## The draw line of a stage, with its continuation lines joined
draw_text <- function(design) {
  out <- design_lines(design, width = 200L)
  out[startsWith(out, "  draw  ")]
}

test_that("the draw line qualifies a size by its scope", {
  strata <- sampling_design() |> stratify_by(region)
  allocated <- sampling_design() |> stratify_by(region, alloc = "proportional")
  cases <- list(
    list(sampling_design() |> draw(n = 100), "n = 100"),
    list(strata |> draw(n = 100), "n = 100 (per stratum)"),
    list(allocated |> draw(n = 100), "n = 100 (total)"),
    list(strata |> draw(frac = 0.1), "frac = 0.1 (per stratum)"),
    list(
      strata |> draw(n = data.frame(region = c("N", "S"), n = c(10, 20))),
      "n = <data frame, per stratum>"
    ),
    list(
      strata |>
        draw(frac = data.frame(region = c("N", "S"), frac = c(0.1, 0.2))),
      "frac = <data frame, per stratum>"
    ),
    list(
      strata |> draw(n = c(a = 10, b = 20, c = 30)),
      "n = <3 named values, per stratum>"
    )
  )
  for (case in cases) {
    expect_identical(
      draw_text(case[[1]]),
      paste0("  draw      srswor, ", case[[2]])
    )
  }
})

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

## The sample header

test_that("the sample header gives the size, title, coverage, weights and stages", {
  frame <- data.frame(id = 1:1000, school_id = rep(1:100, each = 10))
  titled <- sampling_design(title = "My Survey") |>
    draw(n = 100) |>
    execute(frame, seed = 42)
  expect_identical(
    pillar::tbl_sum(titled),
    c(
      "A tbl_sample" = "100 \u00d7 7 | My Survey",
      "Sampling" = "1 stage | 100/1,000 units",
      "Weights" = "10"
    )
  )
  partial <- sampling_design() |>
    add_stage() |>
    cluster_by(school_id) |>
    draw(n = 20) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, stages = 1, seed = 42)
  expect_identical(pillar::tbl_sum(partial)[["Stages"]], "1/2")
})

test_that("the sample header counts a reserve list apart from the units", {
  frame <- data.frame(id = 1:40, h = rep(c("a", "b"), each = 20))
  listed <- sampling_design() |>
    stratify_by(h) |>
    draw(n = 3, reserve = 2) |>
    execute(frame, seed = 1)
  # 3 units and 2 reserves in each of the 2 strata.
  expect_identical(nrow(listed), 10L)
  expect_identical(
    pillar::tbl_sum(listed)[["Sampling"]],
    "1 stage | 6/40 units and 4 reserves"
  )
  listed$status <- ifelse(listed$.reserve_1 == 0, "interview", NA)
  settled <- execute(listed, response_status = status)
  expect_identical(nrow(settled), 6L)
  # The line describes the draw, as summary() does, once settled too.
  expect_identical(
    pillar::tbl_sum(settled)[["Sampling"]],
    "1 stage | 6/40 units and 4 reserves"
  )
  one <- sampling_design() |>
    draw(n = 3, reserve = 1) |>
    execute(frame, seed = 1)
  expect_identical(
    pillar::tbl_sum(one)[["Sampling"]],
    "1 stage | 3/40 units and 1 reserve"
  )
})

test_that("the sample header prints once, whatever verb came before", {
  verbs <- list(
    none = identity,
    select = function(s) dplyr::select(s, id, stratum, .weight),
    select_head = function(s) head(dplyr::select(s, id, stratum, .weight)),
    filter = function(s) dplyr::filter(s, stratum == "A"),
    mutate = function(s) dplyr::mutate(s, double_w = .weight * 2)
  )
  for (verb in names(verbs)) {
    output <- capture.output(print(verbs[[verb]](fix_strat_prop)))
    expect_length(grep("A tbl_sample", output, fixed = TRUE), 1L)
  }
})

test_that("weights print to three significant digits", {
  # 1000 draws from two units weigh 0.002 each, which two decimals print as 0.
  wr <- sampling_design() |>
    draw(n = 1000, method = "srswr") |>
    execute(data.frame(id = 1:2), seed = 1)
  expect_identical(pillar::tbl_sum(wr)[["Weights"]], "0.002")
  # Mean 1967.81, minimum 3.746, maximum 2622.5.
  frame <- data.frame(
    id = 1:5000,
    size = c(rep(1, 4990), seq(100, 1000, length.out = 10))
  )
  pps <- sampling_design() |>
    draw(n = 4, method = "pps_brewer", mos = size) |>
    execute(frame, seed = 3)
  expect_identical(pillar::tbl_sum(pps)[["Weights"]], "1970 [3.75, 2620]")
  printed <- capture.output(print(summary(wr)))
  expect_identical(printed[which(printed == "Weights") + 1L], "  0.002")
  # One draw from 200,000 units weighs 200,000, printed in fixed notation.
  one <- sampling_design() |>
    draw(n = 1) |>
    execute(data.frame(id = 1:2e5), seed = 1)
  expect_identical(pillar::tbl_sum(one)[["Weights"]], "200000")
  # Fixed notation from 1e-4 to below 1e7, scientific outside.
  expect_identical(
    format_weight_summary(9999999, 1e-4, 0),
    "1e+07 [0.0001, 0]"
  )
  expect_identical(
    format_weight_summary(9994999, 0.0001234, 3.21e-5),
    "9990000 [0.000123, 3.21e-05]"
  )
})
