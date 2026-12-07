## Width

test_that("fmt_width reads the width option and guards bad values", {
  withr::local_options(width = 63)
  expect_identical(fmt_width(), 63L)
  expect_identical(fmt_width(45), 45L)
  expect_identical(fmt_width(5), 20L)
  expect_identical(fmt_width(NA_real_), 80L)
  expect_identical(fmt_width(Inf), 80L)
  expect_identical(fmt_width("60"), 80L)
})

test_that("fmt_display_width counts terminal columns, not bytes", {
  expect_identical(
    fmt_display_width(c("abc", "\u00e9t\u00e9", "\u4e2d\u6587", "e\u0301", "")),
    c(3L, 3L, 4L, 1L, 0L)
  )
  expect_identical(fmt_display_width(character(0)), integer(0))
})

## Escaping

test_that("fmt_escape_text keeps every label on one line", {
  x <- c(
    "a\tb",
    "line one\nline two",
    "crlf\r\nend",
    "cr\rend",
    paste0("bell", intToUtf8(7L), "del", intToUtf8(127L)),
    NA
  )
  expect_identical(
    fmt_escape_text(x),
    c(
      "a\\tb",
      "line one\\nline two",
      "crlf\\nend",
      "cr\\rend",
      "bell\\x07del\\x7f",
      "NA"
    )
  )
})

test_that("fmt_escape_text leaves braces, quotes and letters as written", {
  x <- c("{land}line", "it's \"cell\"", "J\u00e9r\u00e9my", "\u4e2d\u6587")
  out <- fmt_escape_text(x)
  expect_identical(out, x)
  expect_identical(Encoding(out[3:4]), c("UTF-8", "UTF-8"))
})

test_that("fmt_escape_text is idempotent", {
  x <- c("a\tb\nc", "{x}", paste0("z", intToUtf8(1L)), "\u00e9\t")
  once <- fmt_escape_text(x)
  expect_identical(fmt_escape_text(once), once)
  expect_false(any(grepl("[\x01-\x1f\x7f]", once, perl = TRUE)))
})

## Numbers

test_that("fmt_count separates thousands without shared decimals", {
  expect_identical(
    fmt_count(c(44570, 5, 1e6, NA, 1612.5)),
    c("44,570", "5", "1,000,000", "NA", "1,612.5")
  )
})

test_that("fmt_rate never prints a tiny positive rate as zero", {
  expect_identical(
    fmt_rate(c(0.00271, 0.6667, 0, 4e-5, -4e-5, NA)),
    c("0.0027", "0.6667", "0.0000", "<0.0001", "-<0.0001", "NA")
  )
  expect_identical(fmt_rate(0.0004, digits = 3L), "<0.001")
})

test_that("fmt_sig3 keeps 3 significant digits", {
  expect_identical(
    fmt_sig3(c(384.2, 49.53, 5300.4, 1.594, 0, 2e-6, NA, Inf)),
    c("384", "49.5", "5300", "1.59", "0", "2e-06", "NA", "Inf")
  )
})

## Lines and blocks

test_that("fmt_anchor puts the state beside the title when it fits", {
  expect_identical(
    fmt_anchor("Burkina survey", "2 stages", width = 60L),
    "Burkina survey (2 stages)"
  )
  expect_identical(
    fmt_anchor("Frame stack", c("2 frames", "key person_id"), width = 60L),
    "Frame stack (2 frames, key person_id)"
  )
  expect_identical(
    fmt_anchor("A rather long survey title", "2 stages", width = 30L),
    c("A rather long survey title", "(2 stages)")
  )
  expect_identical(fmt_anchor("Survey\nwave 2", NULL), "Survey\\nwave 2")
})

## A long title or stage label printed on one line past the console width.
test_that("fmt_anchor wraps a long title between words, keeping every word", {
  title <- "Burkina Faso household budget and living conditions survey 2026"
  out <- fmt_anchor(title, "2 stages", width = 40L)
  expect_identical(
    out,
    c(
      "Burkina Faso household budget and living",
      "conditions survey 2026 (2 stages)"
    )
  )
  out <- fmt_anchor(paste("Stage 1:", title), "not drawn", 30L, exdent = 9L)
  expect_true(all(fmt_display_width(out) <= 30L))
  expect_true(all(startsWith(out[-1L], strrep(" ", 9L))))
  expect_identical(
    paste(trimws(out), collapse = " "),
    paste("Stage 1:", title, "(not drawn)")
  )
  # Wide characters take two columns each.
  wide <- paste(rep("\u8abf\u67fb\u8a08\u753b", 6L), collapse = " ")
  out <- fmt_anchor(wide, width = 25L)
  expect_true(all(fmt_display_width(out) <= 25L))
  expect_identical(paste(out, collapse = " "), wide)
  # A state too long for a line of its own continues inside its parenthesis.
  state <- c("2 frames", "key region_code, province_code and household_number")
  out <- fmt_anchor("Frame stack", state, width = 40L)
  expect_identical(
    out,
    c(
      "Frame stack",
      "(2 frames, key region_code,",
      " province_code and household_number)"
    )
  )
  # A word wider than the line keeps a line of its own, whole.
  long <- strrep("x", 30L)
  expect_identical(fmt_anchor(paste(long, "end"), width = 20L), c(long, "end"))
})

test_that("fmt_wrap_items never splits an item", {
  items <- c("pps_brewer", "n = 300 (total)", "mos = households")
  expect_identical(
    fmt_wrap_items(items, indent = 2L, width = 30L),
    c("  pps_brewer, n = 300 (total),", "  mos = households")
  )
  long <- strrep("x", 40L)
  expect_identical(
    fmt_wrap_items(c("a", long, "b"), indent = 2L, width = 20L),
    c("  a,", paste0("  ", long, ","), "  b")
  )
})

test_that("fmt_kv_block aligns values and wraps under the value column", {
  entries <- list(
    list(label = "stratify", items = "region (proportional)"),
    list(label = "cluster", items = "ea_id"),
    list(
      label = "draw",
      items = c(
        "pps_brewer",
        "n = 300 (total)",
        "mos = households",
        "certainty_size = 800"
      )
    )
  )
  expect_identical(
    fmt_kv_block(entries, width = 60L),
    c(
      "  stratify  region (proportional)",
      "  cluster   ea_id",
      "  draw      pps_brewer, n = 300 (total), mos = households,",
      "            certainty_size = 800"
    )
  )
})

test_that("fmt_kv_entry moves values under the label when squeezed", {
  expect_identical(
    fmt_kv_entry(
      "fingerprint",
      c("none", "frame not verified on replay"),
      label_width = 13L,
      width = 30L
    ),
    c("  fingerprint", "    none,", "    frame not verified on replay")
  )
  expect_identical(fmt_kv_entry("draw", character(0)), "  draw")
})

test_that("fmt_table aligns columns and escapes cells", {
  df <- data.frame(
    frame = c("landline", "cell\tphone"),
    rows = c(10L, 12L),
    membership = c("in_landline", "in_cell")
  )
  expect_identical(
    fmt_table(df, indent = 0L, align = c("left", "right", "left")),
    c(
      "frame        rows  membership",
      "landline       10  in_landline",
      "cell\\tphone    12  in_cell"
    )
  )
})

test_that("fmt_table switches to records when too wide", {
  df <- data.frame(
    selection = c("startup", "period_2"),
    rows = c(40L, 12L),
    active = c("1 to 3", "2 and 3")
  )
  expect_identical(
    fmt_table(df, indent = 0L, width = 20L),
    c(
      "startup",
      "  rows    40",
      "  active  1 to 3",
      "",
      "period_2",
      "  rows    12",
      "  active  2 and 3"
    )
  )
  expect_identical(fmt_table(df[0, ]), character(0))
})

test_that("a table of figures keeps every label when too wide", {
  df <- data.frame(
    mean = "343",
    min = "161",
    `Kish DEFF` = "1.12",
    check.names = FALSE
  )
  # The first figure printed alone, its label lost.
  expect_identical(
    fmt_table(df, width = 20L, record_header = FALSE),
    c("  mean       343", "  min        161", "  Kish DEFF  1.12")
  )
  expect_identical(
    fmt_table(df, width = 80L, record_header = FALSE),
    fmt_table(df, width = 80L)
  )
})

test_that("print_formatted writes the lines of format() and returns invisibly", {
  x <- as.Date("2026-12-06")
  expect_output(out <- withVisible(print_formatted(x)), "^2026-12-06$")
  expect_identical(out$value, x)
  expect_false(out$visible)
  expect_identical(capture.output(print_formatted(x)), format(x))
})
