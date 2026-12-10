## The sample class through dplyr verbs and base subsetting

test_that("dplyr verbs keep the sample class once and summarise() drops it", {
  extra <- data.frame(
    stratum = c("A", "B", "C", "D"),
    pop = c(1000, 2000, 3000, 4000)
  )
  verbs <- list(
    filter = function(s) dplyr::filter(s, stratum == "A"),
    mutate = function(s) dplyr::mutate(s, double_w = .weight * 2),
    arrange = function(s) dplyr::arrange(s, dplyr::desc(.weight)),
    slice = function(s) dplyr::slice(s, 1:5),
    select = function(s) dplyr::select(s, id, stratum, .weight),
    select_head = function(s) head(dplyr::select(s, id, stratum, .weight)),
    left_join = function(s) dplyr::left_join(s, extra, by = "stratum"),
    inner_join = function(s) dplyr::inner_join(s, extra, by = "stratum"),
    semi_join = function(s) dplyr::semi_join(s, extra, by = "stratum"),
    anti_join = function(s) dplyr::anti_join(s, extra, by = "stratum")
  )
  for (verb in names(verbs)) {
    result <- verbs[[verb]](fix_strat_prop)
    expect_s3_class(result, "tbl_sample")
    expect_identical(sum(class(result) == "tbl_sample"), 1L, label = verb)
    expect_equal(get_design(result), get_design(fix_strat_prop), label = verb)
  }
  summarised <- fix_strat_prop |>
    dplyr::group_by(stratum) |>
    dplyr::summarise(w = sum(.weight), .groups = "drop")
  expect_false(inherits(summarised, "tbl_sample"))
})

test_that("[ keeps the class while the essential columns stay", {
  rows <- fix_srs[1:10, ]
  expect_s3_class(rows, "tbl_sample")
  expect_identical(get_design(rows), get_design(fix_srs))
  expect_s3_class(fix_srs[, c("id", ".weight")], "tbl_sample")
  expect_false(is_tbl_sample(fix_srs[, "id", drop = FALSE]))
})

## Restoring the class

test_that("as_tbl_sample is a no-op on a tbl_sample", {
  expect_identical(as_tbl_sample(fix_srs), fix_srs)
  expect_identical(as_tbl_sample(fix_multistage), fix_multistage)
})

test_that("as_tbl_sample restores class from as_tibble()", {
  stripped <- tibble::as_tibble(fix_srs)
  expect_false(is_tbl_sample(stripped))
  expect_true(!is.null(attr(stripped, "design")))

  restored <- as_tbl_sample(stripped)
  expect_s3_class(restored, "tbl_sample")
  expect_equal(get_design(restored), get_design(fix_srs))
  expect_equal(get_stages_executed(restored), get_stages_executed(fix_srs))
  expect_equal(restored$.weight, fix_srs$.weight)
})

test_that("as_tbl_sample restores class from as.data.frame()", {
  stripped <- as.data.frame(fix_strat_prop)
  expect_false(is_tbl_sample(stripped))

  restored <- as_tbl_sample(stripped)
  expect_s3_class(restored, "tbl_sample")
  expect_equal(
    get_stages_executed(restored),
    get_stages_executed(fix_strat_prop)
  )
})

test_that("as_tbl_sample preserves all metadata through roundtrip", {
  stripped <- tibble::as_tibble(fix_multistage)
  restored <- as_tbl_sample(stripped)

  expect_equal(attr(restored, "seed"), attr(fix_multistage, "seed"))
  expect_equal(attr(restored, "metadata"), attr(fix_multistage, "metadata"))
  expect_equal(ncol(restored), ncol(fix_multistage))
  expect_equal(nrow(restored), nrow(fix_multistage))
})

test_that("base merge strips class and attributes, which cannot be restored", {
  extra <- data.frame(
    stratum = c("A", "B", "C", "D"),
    pop = c(1000, 2000, 3000, 4000)
  )
  result <- merge(fix_strat_prop, extra, by = "stratum")
  expect_false(is_tbl_sample(result))
  expect_null(attr(result, "design"))
  expect_error(
    as_tbl_sample(result),
    class = "samplyr_error_tbl_sample_missing_attributes"
  )
})
