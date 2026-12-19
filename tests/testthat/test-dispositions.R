## Units a stage could not field, recorded with response_status

# Two regions of 12 EAs. The listing contains exactly the households the frame
# counts, so a PPS draw on `households` gives every household of a region
# the same weight.
disp_frame <- function() {
  data.frame(
    ea_id = 1:24,
    region = rep(c("A", "B"), each = 12),
    households = rep(c(20, 30, 40, 50), 6)
  )
}

disp_listing <- function(frame = disp_frame()) {
  out <- data.frame(ea_id = rep(frame$ea_id, frame$households))
  out$hh_id <- seq_len(nrow(out))
  out$income <- (out$hh_id %% 7) + 1
  out
}

disp_design <- function(m = 5) {
  sampling_design() |>
    add_stage(label = "EAs") |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 4, method = "pps_brewer", mos = households) |>
    add_stage(label = "Households") |>
    draw(n = m)
}

# Codes by the rank of the EA id within its region, so they do not depend
# on which EAs the seed draws.
disp_codes <- function(sample, a = c(1, 2, 1, 3), b = c(1, 1, 1, 4)) {
  words <- c("interview", "noninterview", "unknown", "ineligible")
  rank <- stats::ave(sample$ea_id, sample$region, FUN = rank)
  code <- ifelse(sample$region == "A", a[rank], b[rank])
  words[code]
}

disp_stage1 <- function(...) {
  s1 <- execute(disp_design(), disp_frame(), stages = 1, seed = 11)
  s1$ea_result <- disp_codes(s1, ...)
  s1
}

test_that("a recorded sample contains the fielded units with their weights unchanged", {
  s1 <- disp_stage1()
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  worked <- s1$ea_result == "interview"
  expect_identical(sort(recorded$ea_id), sort(s1$ea_id[worked]))
  expect_identical(
    recorded$.weight[order(recorded$ea_id)],
    s1$.weight[worked][order(s1$ea_id[worked])]
  )
  held <- sample_dispositions(recorded)[["1"]]
  expect_identical(held$stage, 1L)
  expect_identical(held$unit_size, "households")
  expect_identical(sort(held$units$rows$ea_id), sort(s1$ea_id[!worked]))
  expect_identical(
    held$units$code[order(held$units$rows$ea_id)],
    match(
      s1$ea_result[!worked][order(s1$ea_id[!worked])],
      c(
        "interview",
        "noninterview",
        "unknown",
        "ineligible"
      )
    )
  )
})

test_that("each unit not fielded is exported at its weight times its size", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  s1 <- disp_stage1()
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  # The listing contains the fielded EAs only.
  listing <- disp_listing(frame)
  listing <- listing[listing$ea_id %in% recorded$ea_id, ]
  s2 <- execute(recorded, listing, seed = 12)
  svy <- as_svydesign(s2)
  v <- svy$variables
  added <- is.na(v$hh_id)
  expect_identical(
    sort(v$ea_id[added]),
    sort(s1$ea_id[s1$ea_result != "interview"])
  )
  # A PPS EA times its households is its region's households over 4.
  region_total <- c(tapply(frame$households, frame$region, sum))
  expect_equal(v$.weight[added], unname(region_total[v$region[added]] / 4))
  expect_identical(
    v$ea_result[added][order(v$ea_id[added])],
    s1$ea_result[s1$ea_result != "interview"][order(
      s1$ea_id[s1$ea_result != "interview"]
    )]
  )
  # Every household of a region weighs its region's households over 20.
  expect_equal(v$.weight[!added], unname(region_total[v$region[!added]] / 20))
  expect_equal(sum(weights(svy)), sum(frame$households))
  # Each placeholder is a separate primary unit, in its stratum.
  psu <- svy$cluster[[1]]
  expect_false(any(psu[added] %in% psu[!added]))
  expect_identical(anyDuplicated(psu[added]), 0L)
})

test_that("redistribution by stratum gives the DHS cluster response rate", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- disp_frame()
  recorded <- execute(
    disp_stage1(),
    response_status = ea_result,
    unit_size = households
  )
  s2 <- execute(recorded, disp_listing(frame), seed = 12)
  rep <- as_svrepdesign(s2, type = "bootstrap", replicates = 20)
  rep <- svrep::redistribute_weights(
    rep,
    reduce_if = ea_result %in% c("noninterview", "unknown"),
    increase_if = ea_result %in% "interview",
    by = "region"
  )
  v <- rep$variables
  w <- weights(rep, type = "sampling")
  household <- !is.na(v$hh_id)
  # Region A: 4 eligible EAs over 2 worked. Region B: 3 over 3, its
  # ineligible EA keeps its weight.
  factor <- c(A = 4 / 2, B = 3 / 3)
  region_total <- c(tapply(frame$households, frame$region, sum))
  expect_equal(
    unname(w[household]),
    unname(region_total[v$region[household]] / 20 * factor[v$region[household]])
  )
  expect_equal(
    unname(w[v$ea_result %in% "ineligible"]),
    unname(region_total["B"] / 4)
  )
  expect_equal(sum(w[v$ea_result %in% c("noninterview", "unknown")]), 0)
})

test_that("AAPOR codes and factors are read as for a reserve", {
  s1 <- disp_stage1()
  numeric_codes <- c(
    interview = 1,
    noninterview = 2.1,
    unknown = 3.2,
    ineligible = 4.7
  )
  s1$code <- unname(numeric_codes[s1$ea_result])
  s1$code_factor <- factor(s1$ea_result)
  a <- execute(s1, response_status = ea_result, unit_size = households)
  b <- execute(s1, response_status = code, unit_size = households)
  f <- execute(s1, response_status = code_factor, unit_size = households)
  expect_identical(b$ea_id, a$ea_id)
  expect_identical(f$ea_id, a$ea_id)
  expect_identical(
    sample_dispositions(b)[["1"]]$units$code,
    sample_dispositions(a)[["1"]]$units$code
  )
})

## Three stages

disp_three <- function() {
  eas <- expand.grid(ea = 1:4, commune = 1:12)
  eas$ea_id <- seq_len(nrow(eas))
  eas$region <- ifelse(eas$commune <= 6, "A", "B")
  eas$households <- 20 + (eas$ea_id %% 3) * 10
  communes <- stats::aggregate(households ~ commune + region, eas, sum)
  listing <- data.frame(ea_id = rep(eas$ea_id, eas$households))
  listing$commune <- eas$commune[listing$ea_id]
  listing$hh_id <- seq_len(nrow(listing))
  listing$income <- (listing$hh_id %% 5) + 1
  design <- sampling_design() |>
    add_stage(label = "Communes") |>
    stratify_by(region) |>
    cluster_by(commune) |>
    draw(n = 3) |>
    add_stage(label = "EAs") |>
    cluster_by(ea_id) |>
    draw(n = 2) |>
    add_stage(label = "Households") |>
    draw(n = 4)
  s1 <- execute(design, communes, stages = 1, seed = 3)
  # The second commune of region A refuses.
  lost_commune <- sort(s1$commune[s1$region == "A"])[2]
  s1$commune_result <- ifelse(
    s1$commune == lost_commune,
    "noninterview",
    "interview"
  )
  r1 <- execute(s1, response_status = commune_result, unit_size = households)
  s2 <- execute(r1, eas, stages = 2, seed = 4)
  # The lower EA of the first commune of each region is not reached.
  first <- tapply(s2$commune, s2$region, min)
  lost_ea <- vapply(
    names(first),
    function(r) min(s2$ea_id[s2$commune == first[[r]]]),
    numeric(1)
  )
  s2$ea_result <- ifelse(s2$ea_id %in% lost_ea, "noninterview", "interview")
  r2 <- execute(s2, response_status = ea_result, unit_size = households)
  list(
    sample = execute(r2, listing, seed = 5),
    eas = eas,
    lost_commune = lost_commune,
    lost_ea = unname(lost_ea)
  )
}

test_that("units not fielded at two stages are exported at their stage", {
  skip_if_not_installed("survey")
  three <- disp_three()
  svy <- as_svydesign(three$sample)
  v <- svy$variables
  psu <- svy$cluster[[1]]
  added <- is.na(v$hh_id)
  commune_row <- added & v$commune == three$lost_commune
  ea_rows <- added & v$ea_id %in% three$lost_ea
  expect_identical(sum(commune_row), 1L)
  expect_identical(sum(ea_rows), 2L)
  expect_identical(sum(added), 3L)
  # Stage 1: 6 communes in a region, 3 drawn, weight 2.
  commune_size <- sum(three$eas$households[
    three$eas$commune == three$lost_commune
  ])
  expect_equal(v$.weight[commune_row], 2 * commune_size)
  expect_true(is.na(v$ea_result[commune_row]))
  expect_false(psu[commune_row] %in% psu[!added])
  # Stage 2: 4 EAs in a commune, 2 drawn, weight 2 * 2.
  expect_equal(
    v$.weight[ea_rows],
    4 * three$eas$households[match(v$ea_id[ea_rows], three$eas$ea_id)]
  )
  for (i in which(ea_rows)) {
    same <- !added & v$commune == v$commune[i]
    expect_true(all(psu[same] == psu[i]))
  }
})

test_that("sequential redistribution multiplies the factors of each level", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  three <- disp_three()
  rep <- as_svrepdesign(three$sample, type = "bootstrap", replicates = 20)
  base <- weights(rep, type = "sampling")
  v <- rep$variables
  rep <- svrep::redistribute_weights(
    rep,
    reduce_if = commune_result %in% "noninterview",
    increase_if = commune_result %in% "interview",
    by = "region"
  )
  rep <- svrep::redistribute_weights(
    rep,
    reduce_if = ea_result %in% "noninterview",
    increase_if = ea_result %in% "interview",
    by = "commune"
  )
  w <- weights(rep, type = "sampling")
  # By hand: a region factor on every row of its worked communes, then a
  # commune factor on the households of its worked EAs.
  worked <- v$commune_result %in% "interview"
  region_factor <- tapply(base, v$region, sum) /
    tapply(base[worked], v$region[worked], sum)
  step1 <- ifelse(worked, base * region_factor[v$region], 0)
  household <- !is.na(v$hh_id)
  in_commune <- worked & !is.na(v$commune)
  commune_factor <- tapply(step1[in_commune], v$commune[in_commune], sum) /
    tapply(step1[household], v$commune[household], sum)
  expected <- ifelse(
    household,
    step1 * commune_factor[as.character(v$commune)],
    0
  )
  expect_equal(unname(w), unname(expected))
  expect_equal(sum(w), sum(base))
})

## Routes

test_that("recording is rejected where the rows of the units not fielded cannot be placed", {
  s1 <- disp_stage1()
  # The design's last stage.
  plain <- sampling_design() |>
    draw(n = 3) |>
    execute(disp_frame(), seed = 1)
  plain$code <- 1
  expect_error(
    execute(plain, response_status = code, unit_size = households),
    "last stage",
    class = "samplyr_error_disposition_stage"
  )
  # Recorded once.
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  expect_error(
    execute(recorded, response_status = ea_result, unit_size = households),
    "already recorded",
    class = "samplyr_error_disposition_stage"
  )
  # A second phase is not recorded.
  s2 <- execute(s1, disp_listing(), seed = 12)
  phase2 <- sampling_design() |>
    draw(n = 10) |>
    execute(s2, seed = 13)
  phase2$code <- 1
  expect_error(
    execute(phase2, response_status = code, unit_size = households),
    "second phase",
    class = "samplyr_error_disposition_stage"
  )
  # Without a size, or with a size that is not a column.
  expect_error(
    execute(s1, response_status = ea_result),
    "`unit_size` is required to record stage",
    class = "samplyr_error_execute_argument"
  )
  expect_error(
    execute(s1, response_status = ea_result, unit_size = nothing_here),
    "not a column",
    class = "samplyr_error_execute_argument"
  )
  expect_error(
    execute(s1, unit_size = households),
    "requires `response_status`",
    class = "samplyr_error_execute_argument"
  )
  expect_error(
    execute(s1, response_status = ea_result, unit_size = households, seed = 1),
    class = "samplyr_error_execute_argument"
  )
})

test_that("a sample drawn in panels is not recorded", {
  frame <- disp_frame()
  master <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, stages = 1, panels = 2, seed = 1)
  master$code <- 1
  expect_error(
    execute(master, response_status = code, unit_size = households),
    "panels",
    class = "samplyr_error_disposition_stage"
  )
})

test_that("unit_size is rejected at a stage with a reserve, which is finalized", {
  frame <- disp_frame()
  listed <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 3, reserve = 1) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, stages = 1, seed = 1)
  listed$code <- ifelse(listed$.reserve_1 == 0L, 1, NA)
  expect_error(
    execute(listed, response_status = code, unit_size = households),
    "not used when a reserve is finalized",
    class = "samplyr_error_execute_argument"
  )
})

test_that("invalid codes and sizes are rejected, with the units named", {
  s1 <- disp_stage1()
  bad <- s1
  bad$ea_result[1] <- "refused"
  expect_error(
    execute(bad, response_status = ea_result, unit_size = households),
    paste0("ea_id = ", bad$ea_id[1]),
    class = "samplyr_error_disposition_codes"
  )
  missing <- s1
  missing$ea_result[2] <- NA
  expect_error(
    execute(missing, response_status = ea_result, unit_size = households),
    "no code",
    class = "samplyr_error_disposition_codes"
  )
  sized <- s1
  lost <- which(sized$ea_result == "noninterview")[1]
  sized$households[lost] <- NA
  expect_error(
    execute(sized, response_status = ea_result, unit_size = households),
    paste0("ea_id = ", sized$ea_id[lost]),
    class = "samplyr_error_disposition_codes"
  )
  # A missing size on a fielded unit is not read.
  fielded <- s1
  fielded$households[which(fielded$ea_result == "interview")[1]] <- NA
  expect_no_error(
    execute(fielded, response_status = ea_result, unit_size = households)
  )
})

test_that("exports that build the stages one by one are rejected", {
  skip_if_not_installed("survey")
  recorded <- execute(
    disp_stage1(),
    response_status = ea_result,
    unit_size = households
  )
  s2 <- execute(recorded, disp_listing(), seed = 12)
  for (type in c("rwyb", "mrbbootstrap")) {
    expect_error(
      as_svrepdesign(s2, type = type),
      "recorded as not fielded",
      class = "samplyr_error_disposition_export"
    )
  }
  # A second phase saved before a recorded sample was an error as phase 1.
  phase2 <- sampling_design() |>
    draw(n = 10) |>
    execute(execute(disp_stage1(), disp_listing(), seed = 12), seed = 13)
  meta <- attr(phase2, "metadata")
  meta$prev_phase$sample <- s2
  attr(phase2, "metadata") <- meta
  expect_error(
    as_svydesign(phase2),
    "earlier phase",
    class = "samplyr_error_disposition_export"
  )
  expect_error(
    share_weights(
      s2,
      targets = data.frame(person = 1),
      links = data.frame(hh_id = 1, person = 1),
      by = "hh_id",
      to = "person"
    ),
    class = "samplyr_error_disposition_export"
  )
  expect_error(
    varcomp(s2, ~income),
    class = "samplyr_error_disposition_export"
  )
})

test_that("a recorded sample is replayed from its receipt", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  recorded <- execute(
    disp_stage1(),
    response_status = ea_result,
    unit_size = households
  )
  s2 <- execute(recorded, listing, seed = 12)
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(write_design(s2, path))
  replayed <- replay_design(read_design(path), list(frame, listing))
  expect_identical(replayed$hh_id, s2$hh_id)
  expect_identical(replayed$.weight, s2$.weight)
  expect_equal(
    weights(as_svydesign(replayed)),
    weights(as_svydesign(s2))
  )

  # Without its record, the first call no longer excludes the EAs, and
  # the listing has no rows for them.
  doc <- jsonlite::read_json(path)
  doc$execution$earlier_calls[[1]]$disposition <- NULL
  stripped <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    doc,
    stripped,
    auto_unbox = TRUE,
    digits = NA,
    null = "null"
  )
  only_fielded <- listing[listing$ea_id %in% recorded$ea_id, ]
  expect_error(
    suppressWarnings(
      replay_design(read_design(stripped), list(frame, only_fielded))
    ),
    class = "samplyr_error_frame_missing_parent"
  )
  # The full listing has rows for them, so the replay draws households in
  # EAs that were not fielded and reports that the row count changed.
  warned <- character(0)
  hints <- character(0)
  drifted <- withCallingHandlers(
    replay_design(read_design(stripped), list(frame, listing)),
    warning = function(w) {
      warned <<- c(warned, class(w)[1L])
      if (inherits(w, "samplyr_warning_replay_rows")) {
        hints <<- c(hints, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  expect_gt(nrow(drifted), nrow(s2))
  expect_true(any(!drifted$ea_id %in% recorded$ea_id))
  expect_true(length(hints) > 0L)
  expect_true(all(grepl("receipt was edited", hints, fixed = TRUE)))
  expect_setequal(
    unique(warned),
    c("samplyr_warning_replay_rows", "samplyr_warning_replay_digest")
  )
})

test_that("the error for a single-call receipt without its record names the receipt", {
  frame <- data.frame(ea = 1:9, size = 5L)
  areas <- sampling_design() |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 12)
  areas$status <- c("noninterview", rep("interview", 3L))
  recorded <- execute(areas, response_status = status, unit_size = size)
  receipt <- jsonlite::fromJSON(
    design_json(recorded, frame = frame),
    simplifyVector = FALSE
  )
  expect_false(isTRUE(receipt$execution$chained))
  receipt$execution$disposition <- NULL
  edited <- jsonlite::toJSON(
    receipt,
    auto_unbox = TRUE,
    null = "null",
    digits = I(17)
  )
  hints <- character(0)
  replayed <- withCallingHandlers(
    replay_design(read_design(edited), frame),
    samplyr_warning_replay_rows = function(w) {
      hints <<- c(hints, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(nrow(replayed), 4L)
  expect_length(hints, 1L)
  expect_match(hints, "receipt was edited", fixed = TRUE)
})

test_that("summary() gives the realized rate and the pools with fewer than two fielded units", {
  recorded <- execute(
    disp_stage1(a = c(1, 2, 2, 3)),
    response_status = ea_result,
    unit_size = households
  )
  st <- summary(recorded)$stages_summary[[1]]$dispositions
  expect_identical(
    st$totals,
    c(fielded = 4L, "not fielded" = 2L, unknown = 1L, ineligible = 1L)
  )
  expect_equal(st$rate, 4 / 7)
  expect_identical(st$short, "region = A")
  expect_output(print(summary(recorded)), "resp_rate_1  0.571", fixed = TRUE)
})

test_that("summary() gives no rate when every unit is ineligible", {
  s1 <- disp_stage1()
  s1$ea_result <- "ineligible"
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  st <- summary(recorded)$stages_summary[[1]]$dispositions
  expect_identical(st$rate, NA_real_)
  expect_identical(st$pools$rate, c(NA_real_, NA_real_))
  printed <- capture.output(print(summary(recorded)))
  expect_true(any(grepl(
    "resp_rate_1  no eligible unit",
    printed,
    fixed = TRUE
  )))
  expect_false(any(grepl("NaN", printed, fixed = TRUE)))
})

test_that("the error for a listing missing a fielded EA points to recording", {
  s1 <- disp_stage1()
  listing <- disp_listing()
  listing <- listing[listing$ea_id != s1$ea_id[1], ]
  expect_error(
    execute(s1, listing, seed = 2),
    "response_status",
    class = "samplyr_error_frame_missing_parent"
  )
})

test_that("each hit of a unit drawn with replacement is recorded separately", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea_id = 1:6, households = c(10, 20, 30, 40, 50, 60))
  listing <- disp_listing(frame)
  s1 <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 5, method = "pps_multinomial", mos = households) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 7)
  twice <- s1$ea_id[duplicated(s1$ea_id)][1]
  s1$code <- 1
  s1$code[which(s1$ea_id == twice)[1]] <- 2
  recorded <- execute(s1, response_status = code, unit_size = households)
  expect_identical(nrow(recorded), nrow(s1) - 1L)
  s2 <- execute(recorded, listing, seed = 8)
  svy <- as_svydesign(s2)
  added <- is.na(svy$variables$hh_id)
  expect_identical(svy$variables$ea_id[added], twice)
  # One draw out of 5 of a PPS unit has the weight of the frame total over 5.
  expect_equal(svy$variables$.weight[added], sum(frame$households) / 5)
  expect_equal(sum(weights(svy)), sum(frame$households))
})

test_that("recorded EAs and a finalized household reserve are exported together", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    ea_id = 1:20,
    region = rep(c("A", "B"), each = 10),
    households = 30
  )
  listing <- disp_listing(frame)
  s1 <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 4, reserve = 2) |>
    execute(frame, stages = 1, seed = 1)
  lost <- sort(s1$ea_id[s1$region == "A"])[1]
  s1$ea_result <- ifelse(s1$ea_id == lost, 2, 1)
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  listed <- execute(recorded, listing, seed = 2)
  listed$hh_result <- ifelse(listed$.reserve_2 == 0L, 1, NA)
  settled <- execute(listed, response_status = hh_result)
  svy <- as_svydesign(settled)
  added <- is.na(svy$variables$hh_id)
  expect_identical(svy$variables$ea_id[added], lost)
  expect_equal(svy$variables$.weight[added], 10 / 3 * 30)
  expect_equal(sum(weights(svy)), sum(frame$households))
})

## What a recorded sample can do next

disp_recorded <- function(...) {
  execute(disp_stage1(...), response_status = ea_result, unit_size = households)
}

# A sample saved before its record was kept: the continuation names the
# record in `continued_from` but contains none.
strip_records <- function(x) {
  meta <- attr(x, "metadata")
  meta$dispositions <- NULL
  attr(x, "metadata") <- meta
  x
}

test_that("replicates of a recorded sample keep its record", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  total_se <- function(svy) {
    as.numeric(survey::SE(survey::svytotal(~income, svy, na.rm = TRUE)))
  }
  fielded <- c(1, 1, 1, 1)
  for (recorded in list(disp_recorded(), disp_recorded(fielded, fielded))) {
    stack <- execute(recorded, listing, seed = 12, reps = 3)
    expect_identical(
      sample_dispositions(stack)[["1"]]$units,
      sample_dispositions(recorded)[["1"]]$units
    )
    seeds <- attr(stack, "metadata")$replicate_seeds
    for (r in 1:3) {
      one <- dplyr::filter(stack, .replicate == r)
      alone <- execute(recorded, listing, seed = seeds[r])
      expect_identical(sort(one$hh_id), sort(alone$hh_id))
      # Drawn by size, the EAs weigh their households in every sample.
      expect_equal(
        sum(weights(as_svydesign(one))),
        sum(frame$households)
      )
      expect_equal(total_se(as_svydesign(one)), total_se(as_svydesign(alone)))
    }
    # The replicates share the realized first stage.
    expect_error(
      as_svrepdesign(stack, type = "random_groups"),
      class = "samplyr_error_random_groups_shared"
    )
    path <- withr::local_tempfile(fileext = ".json")
    suppressWarnings(write_design(stack, path))
    replayed <- replay_design(read_design(path), list(frame, listing))
    expect_identical(replayed$hh_id, stack$hh_id)
    expect_identical(sample_dispositions(replayed), sample_dispositions(stack))
  }
})

test_that("the record is kept through a replicated stage to the next stage", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  persons <- data.frame(
    ea_id = rep(listing$ea_id, each = 2),
    hh_id = rep(listing$hh_id, each = 2)
  )
  persons$person_id <- seq_len(nrow(persons))
  persons$income <- persons$person_id %% 5
  design <- sampling_design() |>
    add_stage(label = "EAs") |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 4, method = "pps_brewer", mos = households) |>
    add_stage(label = "Households") |>
    cluster_by(hh_id) |>
    draw(n = 5) |>
    add_stage(label = "Persons") |>
    draw(n = 1)
  s1 <- execute(design, disp_frame(), stages = 1, seed = 11)
  s1$ea_result <- disp_codes(s1)
  # The final units are persons, two per household.
  s1$persons <- 2 * s1$households
  recorded <- execute(s1, response_status = ea_result, unit_size = persons)
  stack <- execute(recorded, listing, stages = 2, seed = 12, reps = 2)
  persons_stack <- execute(stack, persons, seed = 13)
  expect_identical(
    sample_dispositions(persons_stack)[["1"]]$units,
    sample_dispositions(recorded)[["1"]]$units
  )
  one <- dplyr::filter(persons_stack, .replicate == 2)
  svy <- as_svydesign(one, stages = 1:2)
  expect_equal(sum(weights(svy)), 2 * sum(frame$households))
})

test_that("replicates of a finalized reserve keep its finalization", {
  skip_if_not_installed("survey")
  frame <- data.frame(ea_id = 1:12, households = 30)
  listed <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 3, reserve = 2) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, stages = 1, seed = 1)
  listed$code <- ifelse(listed$.reserve_1 == 0L, 1, NA)
  settled <- execute(listed, response_status = code)
  listing <- disp_listing(frame)
  stack <- execute(settled, listing, seed = 2, reps = 3)
  expect_identical(
    sample_reserve_settlement(stack)$pools,
    sample_reserve_settlement(settled)$pools
  )
  seeds <- attr(stack, "metadata")$replicate_seeds
  for (r in 1:3) {
    one <- dplyr::filter(stack, .replicate == r)
    alone <- execute(settled, listing, seed = seeds[r])
    expect_identical(sort(one$hh_id), sort(alone$hh_id))
    expect_equal(sum(weights(as_svydesign(one))), sum(frame$households))
  }
})

test_that("a new phase can be drawn from a recorded sample but not exported", {
  skip_if_not_installed("survey")
  listing <- disp_listing()
  recorded <- execute(disp_recorded(), listing, seed = 12)
  phase_design <- sampling_design() |> draw(n = 10)
  phase2 <- execute(phase_design, recorded, seed = 5)
  expect_identical(nrow(phase2), 10L)
  keys <- c(
    ve_labels,
    joint = "Linearization, joint probabilities",
    gen_boot = "Generalized bootstrap",
    fay_gen_rep = "Fay's generalized replication"
  )
  for (report in list(
    variance_estimators(phase2),
    variance_estimators(phase_design, frame = recorded)
  )) {
    applies <- report$status != "not_applicable"
    expect_true(all(report$status[applies] == "unsupported"))
    for (key in names(keys)) {
      row <- report[report$estimator == keys[[key]], ]
      if (row$status != "not_applicable") {
        expect_null(
          ve_disagreement(row, ve_outcome(key, phase2, NULL)),
          label = key
        )
      }
    }
  }
  # Every unit fielded: the phase of the same sample never recorded.
  frame <- disp_frame()
  s1 <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(ea_id) |>
    draw(n = 4) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, stages = 1, seed = 11)
  plain <- execute(phase_design, execute(s1, listing, seed = 12), seed = 5)
  s1$code <- 1
  fielded <- execute(s1, response_status = code, unit_size = households)
  phase2 <- execute(
    phase_design,
    execute(fielded, listing, seed = 12),
    seed = 5
  )
  expect_identical(phase2$hh_id, plain$hh_id)
  mean_se <- function(x) {
    as.numeric(survey::SE(survey::svymean(
      ~income,
      suppressWarnings(
        as_svydesign(x)
      )
    )))
  }
  expect_equal(mean_se(phase2), mean_se(plain))
  expect_identical(variance_estimators(phase2), variance_estimators(plain))
})

test_that("panels are rejected on a recorded sample, given or stored", {
  frame <- disp_frame()
  listing <- disp_listing(frame)
  recorded <- disp_recorded()
  calendar <- data.frame(panel = 1:2, period = 1:2)
  for (panels in list(2L, calendar)) {
    expect_error(
      execute(recorded, listing, seed = 12, panels = panels),
      "panels",
      class = "samplyr_error_disposition_stage"
    )
  }
  # A master saved with a record before the error existed.
  s1 <- disp_stage1()
  master <- execute(s1, listing, seed = 12, panels = calendar)
  meta <- attr(master, "metadata")
  meta$dispositions <- sample_dispositions(recorded)
  attr(master, "metadata") <- meta
  expect_error(
    execute(master, period = 1),
    "panels",
    class = "samplyr_error_disposition_stage"
  )
})

test_that("a record with no fielded unit is rejected before the next stage", {
  for (code in c("noninterview", "unknown", "ineligible")) {
    s1 <- disp_stage1()
    s1$ea_result <- code
    recorded <- execute(s1, response_status = ea_result, unit_size = households)
    expect_identical(nrow(recorded), 0L)
    expect_error(
      execute(recorded, disp_listing(), seed = 2),
      "No unit",
      class = "samplyr_error_disposition_stage",
      info = code
    )
  }
})

test_that("a continuation without its record is rejected", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  recorded <- disp_recorded()
  s2 <- strip_records(execute(recorded, disp_listing(frame), seed = 12))
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(s2, path)
  stored <- readRDS(path)
  expect_false(holds_dispositions(stored))
  expect_error(as_svydesign(stored), class = "samplyr_error_disposition_export")
  expect_error(
    as_svrepdesign(stored, type = "bootstrap", replicates = 5),
    class = "samplyr_error_disposition_export"
  )
  expect_error(
    as_svrepdesign(stored, type = "fay_gen_rep"),
    class = "samplyr_error_disposition_export"
  )
  expect_error(
    varcomp(stored, ~income),
    class = "samplyr_error_disposition_export"
  )
  # A stored continuation with a stage left to draw.
  eas <- expand.grid(ea = 1:4, commune = 1:6)
  eas$ea_id <- seq_len(nrow(eas))
  eas$households <- 20
  communes <- data.frame(commune = 1:6, households = 80)
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(commune) |>
    draw(n = 3) |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 4)
  s1 <- execute(design, communes, stages = 1, seed = 3)
  s1$code <- ifelse(s1$commune == min(s1$commune), 2, 1)
  r1 <- execute(s1, response_status = code, unit_size = households)
  s2 <- strip_records(execute(r1, eas, stages = 2, seed = 4))
  listing <- disp_listing(eas)
  expect_error(
    execute(s2, listing, seed = 5),
    class = "samplyr_error_disposition_export"
  )
})

test_that("a record where every unit was fielded is exported as if not recorded", {
  skip_if_not_installed("survey")
  skip_if_not_installed("svrep")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  s1 <- disp_stage1()
  s1$ea_result <- "interview"
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  expect_true(holds_dispositions(recorded))
  # The oracle is the same sample never recorded, on the ordinary route.
  pairs <- list(
    stage1 = list(recorded, s1),
    stage2 = list(
      execute(recorded, listing, seed = 12),
      execute(s1, listing, seed = 12)
    )
  )
  total <- function(svy, var) {
    est <- survey::svytotal(stats::as.formula(paste0("~", var)), svy)
    c(stats::coef(est), stats::vcov(est))
  }
  for (stage in names(pairs)) {
    rec <- pairs[[stage]][[1]]
    plain <- pairs[[stage]][[2]]
    var <- if (stage == "stage1") "households" else "income"
    expect_equal(
      total(as_svydesign(rec), var),
      total(as_svydesign(plain), var),
      info = stage
    )
    types <- list(
      list(type = "bootstrap", replicates = 20),
      list(type = "JKn"),
      list(type = "fay_gen_rep"),
      list(type = "rwyb", replicates = 20),
      list(type = "mrbbootstrap", replicates = 20)
    )
    for (args in types) {
      # An error on the unrecorded sample must be the same error.
      rep_total <- function(x) {
        set.seed(5)
        tryCatch(
          total(
            suppressWarnings(rlang::inject(as_svrepdesign(x, !!!args))),
            var
          ),
          error = function(e) class(e)[1]
        )
      }
      expect_equal(
        rep_total(rec),
        rep_total(plain),
        info = paste(stage, args$type)
      )
    }
  }
})

test_that("a recorded sample is exported once its last stage is drawn", {
  skip_if_not_installed("survey")
  recorded <- disp_recorded()
  expect_error(
    as_svydesign(recorded),
    "not drawn",
    class = "samplyr_error_disposition_export"
  )
  expect_error(
    as_svrepdesign(recorded, type = "bootstrap", replicates = 5),
    "not drawn",
    class = "samplyr_error_disposition_export"
  )
})

test_that("the error for an occasion of a master saved with a record names the occasion", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  calendar <- data.frame(panel = 1:2, period = 1:2)
  master <- execute(disp_stage1(), listing, seed = 12, panels = calendar)
  occasion <- execute(master, period = 1)
  stored <- master
  meta <- attr(stored, "metadata")
  meta$dispositions <- sample_dispositions(disp_recorded())
  attr(stored, "metadata") <- meta
  meta <- attr(occasion, "metadata")
  meta$prev_phase$sample <- stored
  attr(occasion, "metadata") <- meta
  expect_error(
    as_svydesign(occasion),
    "occasion of a master",
    class = "samplyr_error_disposition_export"
  )
})

test_that("every next step of a recorded sample succeeds or fails with its class", {
  # The set of states and steps is pinned, and each outcome with it.
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  s1 <- disp_stage1()
  full1 <- s1
  full1$ea_result <- "interview"
  full1 <- execute(full1, response_status = ea_result, unit_size = households)
  rec1 <- disp_recorded()
  res_frame <- data.frame(ea_id = 1:12, households = 30)
  listed <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 3, reserve = 2) |>
    add_stage() |>
    draw(n = 2) |>
    execute(res_frame, stages = 1, seed = 1)
  listed$code <- ifelse(listed$.reserve_1 == 0L, 1, NA)
  res1 <- execute(listed, response_status = code)
  res_listing <- disp_listing(res_frame)
  states <- list(
    recorded_1 = list(rec1, frame, listing),
    recorded_2 = list(execute(rec1, listing, seed = 12), frame, listing),
    fielded_1 = list(full1, frame, listing),
    fielded_2 = list(execute(full1, listing, seed = 12), frame, listing),
    settled_1 = list(res1, res_frame, res_listing),
    settled_2 = list(
      execute(res1, res_listing, seed = 2),
      res_frame,
      res_listing
    ),
    lost_2 = list(
      strip_records(execute(rec1, listing, seed = 12)),
      frame,
      listing
    )
  )
  outcome <- function(expr) {
    tryCatch(
      suppressWarnings(suppressMessages({
        expr
        "ok"
      })),
      error = function(e) sub("^samplyr_(error_)?", "", class(e)[1])
    )
  }
  steps <- list(
    continue = function(x, f, l) execute(x, l, seed = 3),
    reps = function(x, f, l) execute(x, l, seed = 3, reps = 2),
    panels = function(x, f, l) execute(x, l, seed = 3, panels = 2L),
    phase = function(x, f, l) execute(sampling_design() |> draw(n = 2), x),
    taylor = function(x, f, l) as_svydesign(x),
    bootstrap = function(x, f, l) {
      as_svrepdesign(x, type = "bootstrap", replicates = 5)
    },
    jkn = function(x, f, l) as_svrepdesign(x, type = "JKn"),
    fay = function(x, f, l) as_svrepdesign(x, type = "fay_gen_rep"),
    rwyb = function(x, f, l) as_svrepdesign(x, type = "rwyb", replicates = 5),
    summary = function(x, f, l) format(summary(x)),
    replay = function(x, f, l) {
      path <- withr::local_tempfile(fileext = ".json")
      write_design(x, path)
      frames <- list(f, l)[seq_along(get_stages_executed(x))]
      replay_design(read_design(path), frames)
    }
  )
  got <- unlist(
    lapply(names(states), function(s) {
      st <- states[[s]]
      vapply(
        names(steps),
        function(k) {
          paste0(
            s,
            " ",
            k,
            ": ",
            outcome(steps[[k]](st[[1]], st[[2]], st[[3]]))
          )
        },
        ""
      )
    }),
    use.names = FALSE
  )
  expect_identical(
    got,
    c(
      "recorded_1 continue: ok",
      "recorded_1 reps: ok",
      "recorded_1 panels: disposition_stage",
      "recorded_1 phase: ok",
      "recorded_1 taylor: disposition_export",
      "recorded_1 bootstrap: disposition_export",
      "recorded_1 jkn: disposition_export",
      "recorded_1 fay: disposition_export",
      "recorded_1 rwyb: disposition_export",
      "recorded_1 summary: ok",
      "recorded_1 replay: ok",
      "recorded_2 continue: stage_selector",
      "recorded_2 reps: stage_selector",
      "recorded_2 panels: disposition_stage",
      "recorded_2 phase: ok",
      "recorded_2 taylor: ok",
      "recorded_2 bootstrap: ok",
      "recorded_2 jkn: ok",
      "recorded_2 fay: disposition_export",
      "recorded_2 rwyb: disposition_export",
      "recorded_2 summary: ok",
      "recorded_2 replay: ok",
      "fielded_1 continue: ok",
      "fielded_1 reps: ok",
      "fielded_1 panels: disposition_stage",
      "fielded_1 phase: ok",
      "fielded_1 taylor: ok",
      "fielded_1 bootstrap: ok",
      "fielded_1 jkn: ok",
      "fielded_1 fay: ok",
      "fielded_1 rwyb: ok",
      "fielded_1 summary: ok",
      "fielded_1 replay: ok",
      "fielded_2 continue: stage_selector",
      "fielded_2 reps: stage_selector",
      "fielded_2 panels: disposition_stage",
      "fielded_2 phase: ok",
      "fielded_2 taylor: ok",
      "fielded_2 bootstrap: ok",
      "fielded_2 jkn: ok",
      "fielded_2 fay: ok",
      "fielded_2 rwyb: ok",
      "fielded_2 summary: ok",
      "fielded_2 replay: ok",
      "settled_1 continue: ok",
      "settled_1 reps: ok",
      "settled_1 panels: panel_stage_reserve",
      "settled_1 phase: ok",
      "settled_1 taylor: ok",
      "settled_1 bootstrap: ok",
      "settled_1 jkn: svrep_conversion_failed",
      "settled_1 fay: genrep_unsupported",
      "settled_1 rwyb: reserve_full_export",
      "settled_1 summary: ok",
      "settled_1 replay: ok",
      "settled_2 continue: stage_selector",
      "settled_2 reps: stage_selector",
      "settled_2 panels: stage_selector",
      "settled_2 phase: ok",
      "settled_2 taylor: ok",
      "settled_2 bootstrap: ok",
      "settled_2 jkn: svrep_conversion_failed",
      "settled_2 fay: genrep_unsupported",
      "settled_2 rwyb: reserve_full_export",
      "settled_2 summary: ok",
      "settled_2 replay: ok",
      "lost_2 continue: disposition_export",
      "lost_2 reps: disposition_export",
      "lost_2 panels: disposition_export",
      "lost_2 phase: disposition_export",
      "lost_2 taylor: disposition_export",
      "lost_2 bootstrap: disposition_export",
      "lost_2 jkn: disposition_export",
      "lost_2 fay: disposition_export",
      "lost_2 rwyb: disposition_export",
      "lost_2 summary: ok",
      "lost_2 replay: ok"
    )
  )
})

test_that("the export warns of a pool with no fielded unit and names it", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  # Region A fields no EA, and region B loses only ineligible EAs.
  recorded <- disp_recorded(a = c(2, 2, 3, 4), b = c(1, 4, 1, 4))
  listing <- disp_listing(frame)
  listing <- listing[listing$ea_id %in% recorded$ea_id, ]
  s2 <- execute(recorded, listing, seed = 12)
  for (export in list(
    function(x) as_svydesign(x),
    function(x) as_svrepdesign(x, type = "bootstrap", replicates = 5)
  )) {
    w <- expect_warning(
      export(s2),
      class = "samplyr_warning_disposition_no_fielded"
    )
    expect_match(conditionMessage(w), "1 pool of stage 1")
    expect_match(conditionMessage(w), "region = A")
    expect_no_match(conditionMessage(w), "region = B")
  }
  expect_no_warning(
    as_svydesign(execute(disp_recorded(), disp_listing(frame), seed = 12)),
    class = "samplyr_warning_disposition_no_fielded"
  )
})

test_that("a certainty unit not fielded has its full weight in every replicate", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    ea_id = 1:12,
    region = rep(c("A", "B"), each = 6),
    households = c(60, rep(5, 5), 70, rep(4, 5))
  )
  record_certainty <- function(n) {
    s1 <- sampling_design() |>
      add_stage() |>
      stratify_by(region) |>
      cluster_by(ea_id) |>
      draw(
        n = n,
        method = "pps_brewer",
        mos = households,
        certainty_size = 50
      ) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 3)
    s1$code <- ifelse(s1$ea_id == 1, 2, 1)
    recorded <- execute(s1, response_status = code, unit_size = households)
    listing <- disp_listing(frame)
    listing <- listing[listing$ea_id %in% recorded$ea_id, ]
    execute(recorded, listing, seed = 4)
  }
  s2 <- record_certainty(3)
  held <- sample_dispositions(s2)[["1"]]$units$rows
  expect_identical(held$ea_id, 1L)
  expect_true(held$.certainty_1)
  taylor <- suppressWarnings(
    as_svydesign(s2, stages = 1),
    classes = "samplyr_warning_lonely_psu"
  )
  se <- function(svy) {
    as.numeric(survey::SE(survey::svytotal(~income, svy, na.rm = TRUE)))
  }
  for (type in c("auto", "JKn")) {
    rep <- as_svrepdesign(s2, type = type)
    held <- which(rep$variables$ea_id == 1)
    expect_length(held, 1L)
    expect_equal(unique(weights(rep, "analysis")[held, ]), 60, info = type)
    # For a total, the jackknife of ultimate clusters is the linearization.
    expect_equal(se(rep), se(taylor), info = type)
  }
  # The bootstraps exclude the unit from the resampling.
  for (type in c("bootstrap", "subbootstrap")) {
    rep <- as_svrepdesign(s2, type = type, replicates = 20)
    held <- which(rep$variables$ea_id == 1)
    expect_equal(unique(weights(rep, "analysis")[held, ]), 60, info = type)
  }
  # With its certainty unit, region B draws one unit: a stratum of one.
  expect_message(
    lone <- record_certainty(c(A = 3, B = 2)),
    class = "samplyr_message_singleton_pool"
  )
  expect_error(
    as_svrepdesign(lone, type = "JKn"),
    class = "samplyr_error_svrep_conversion_failed"
  )
})

test_that("the report of a recorded sample covers only the resampled strata", {
  skip_if_not_installed("survey")
  record <- function(
    n,
    strata = c("A", rep("B", 8L), rep("C", 8L)),
    stratified = TRUE
  ) {
    frame <- data.frame(ea = seq_along(strata), h = strata, size = 5L)
    listing <- data.frame(
      ea = rep(frame$ea, each = 5L),
      hh = seq_len(5L * nrow(frame)),
      y = seq_len(5L * nrow(frame))
    )
    design <- sampling_design()
    if (stratified) {
      design <- stratify_by(design, h)
    }
    areas <- design |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 12)
    # The census unit of A is not fielded, so it is a census stratum. With
    # no unit in A, the first unit drawn is not fielded instead.
    absent <- if (any(areas$h == "A")) {
      areas$h == "A"
    } else {
      areas$ea == areas$ea[1]
    }
    areas$status <- ifelse(absent, "noninterview", "interview")
    recorded <- execute(areas, response_status = status, unit_size = size)
    suppressMessages(execute(recorded, listing, seed = 13))
  }
  estimator <- c(
    JK1 = "Jackknife (JK1)",
    JKn = "Stratified jackknife (JKn)",
    BRR = "Balanced repeated replication",
    Fay = "Fay's balanced repeated replication",
    bootstrap = "Bootstrap",
    subbootstrap = "Rescaled bootstrap"
  )
  refused <- list(
    even = c("JK1"),
    odd = c("JK1", "BRR", "Fay"),
    one_drawn = c("JK1"),
    lonely = c("JK1", "JKn", "BRR", "Fay", "bootstrap", "subbootstrap"),
    one_stratum = c("JK1"),
    unstratified = c("JKn", "BRR", "Fay")
  )
  samples <- list(
    even = record(c(A = Inf, B = 4, C = 4)),
    odd = record(c(A = Inf, B = 3, C = 3)),
    one_drawn = record(c(A = Inf, B = 4), c("A", rep("B", 8L))),
    lonely = suppressMessages(record(c(A = Inf, B = 1, C = 4))),
    one_stratum = record(4, rep("B", 8L)),
    unstratified = record(4, rep("B", 8L), stratified = FALSE)
  )
  for (case in names(samples)) {
    s <- samples[[case]]
    report <- suppressWarnings(variance_estimators(s))
    for (type in names(estimator)) {
      status <- report$status[report$estimator == estimator[[type]]]
      dots <- c(
        list(s, type = type),
        if (grepl("boot", type)) list(replicates = 20)
      )
      exported <- tryCatch(
        {
          suppressWarnings(do.call(as_svrepdesign, dots))
          TRUE
        },
        samplyr_error_svrep_conversion_failed = function(e) FALSE
      )
      label <- paste(case, type)
      expect_identical(exported, !type %in% refused[[case]], info = label)
      expect_identical(status == "unsupported", !exported, info = label)
    }
  }
})

test_that("the JKn row of a recorded sample follows survey.lonely.psu", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    ea = 1:17,
    h = c("A", rep("B", 8L), rep("C", 8L)),
    size = 5L
  )
  listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85, y = 1:85)
  areas <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 1, C = 4)) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 12)
  # Stratum B has a drawn singleton, A a census unit not fielded.
  areas$status <- ifelse(areas$h == "A", "noninterview", "interview")
  recorded <- execute(areas, response_status = status, unit_size = size)
  s <- suppressMessages(execute(recorded, listing, seed = 13))
  for (policy in c("fail", "adjust", "average", "remove", "certainty")) {
    withr::local_options(survey.lonely.psu = policy)
    report <- suppressWarnings(variance_estimators(s))
    status <- report$status[report$estimator == "Stratified jackknife (JKn)"]
    jkn <- tryCatch(
      suppressWarnings(as_svrepdesign(s, type = "JKn")),
      samplyr_error_svrep_conversion_failed = function(e) NULL
    )
    expect_identical(is_null(jkn), policy == "fail", info = policy)
    expect_identical(status == "unsupported", is_null(jkn), info = policy)
    if (!is_null(jkn)) {
      se <- survey::SE(survey::svytotal(~y, jkn, na.rm = TRUE))
      expect_true(is.finite(se) && se > 0, info = policy)
    }
    sub <- report$status[report$estimator == "Rescaled bootstrap"]
    expect_identical(sub, "unsupported", info = policy)
  }
})

test_that("a drawn stratum of one primary unit is rejected by both report and export", {
  skip_if_not_installed("survey")
  skip_if_slow()
  # Stratum B draws one PSU, C draws n_c. A recorded sample adds a census
  # unit not fielded in A, which the replicates exclude.
  singleton_sample <- function(n_c, recorded) {
    frame <- data.frame(
      ea = 1:17,
      h = c("A", rep("B", 8L), rep("C", 8L)),
      size = 5L
    )
    listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85)
    listing$y <- ifelse(listing$ea %in% 2:9, listing$ea, 0)
    design <- sampling_design() |> stratify_by(h) |> cluster_by(ea)
    if (!recorded) {
      design <- design |>
        draw(n = c(B = 1, C = n_c)) |>
        add_stage() |>
        draw(n = 3)
      return(suppressMessages(execute(
        design,
        list(frame[frame$h != "A", ], listing[listing$ea != 1L, ]),
        seed = 12
      )))
    }
    areas <- design |>
      draw(n = c(A = Inf, B = 1, C = n_c)) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 12) |>
      suppressMessages()
    areas$status <- ifelse(areas$h == "A", "noninterview", "interview")
    recorded <- execute(areas, response_status = status, unit_size = size)
    suppressMessages(execute(recorded, listing, seed = 13))
  }
  estimator <- c(
    JKn = "Stratified jackknife (JKn)",
    bootstrap = "Bootstrap",
    subbootstrap = "Rescaled bootstrap"
  )
  for (recorded in c(FALSE, TRUE)) {
    for (n_c in c(1, 4)) {
      s <- singleton_sample(n_c, recorded)
      for (policy in c("fail", "adjust", "average", "remove", "certainty")) {
        withr::local_options(survey.lonely.psu = policy)
        report <- suppressWarnings(variance_estimators(s))
        for (type in names(estimator)) {
          dots <- c(
            list(s, type = type),
            if (grepl("boot", type)) list(replicates = 20)
          )
          exported <- tryCatch(
            {
              suppressWarnings(do.call(as_svrepdesign, dots))
              TRUE
            },
            samplyr_error_svrep_conversion_failed = function(e) FALSE
          )
          # JKn keeps a contrast under "adjust", or with a larger stratum
          # under the policies that drop a singleton's contrasts.
          expected <- identical(type, "JKn") &&
            (policy == "adjust" || (policy != "fail" && n_c == 4))
          status <- report$status[report$estimator == estimator[[type]]]
          label <- paste(recorded, n_c, policy, type)
          expect_identical(exported, expected, info = label)
          expect_identical(status == "unsupported", !exported, info = label)
        }
      }
    }
  }
})

test_that("a Poisson stage whose units are ultimate clusters is rejected by export and report", {
  # The weights of a Bernoulli first stage sum to a random total, and the
  # export gave that total a standard error of 0.
  skip_if_not_installed("survey")
  frame <- data.frame(ea = 1:24, h = rep(c("A", "B"), c(20L, 4L)), size = 10L)
  frame$mos <- 1 + (frame$ea * 3L) %% 5L
  listing <- data.frame(ea = rep(frame$ea, each = 10L), hh = 1:240)
  build <- function(first, second, codes = c(2, 1)) {
    s1 <- sampling_design() |>
      add_stage() |>
      cluster_by(ea) |>
      first() |>
      add_stage() |>
      second() |>
      execute(frame, stages = 1, seed = 12)
    s1$status <- rep_len(codes[2], nrow(s1))
    s1$status[1] <- codes[1]
    recorded <- execute(s1, response_status = status, unit_size = size)
    execute(recorded, listing, seed = 13)
  }
  bernoulli <- function(d) draw(d, frac = 0.5, method = "bernoulli")
  poisson <- function(d) draw(d, n = 12, method = "pps_poisson", mos = mos)
  srs <- function(d) draw(d, n = 8)
  take_all <- function(d) draw(stratify_by(d, h), n = c(A = 5, B = Inf))
  four <- function(d) draw(d, n = 4)
  stage1 <- "samplyr_error_multistage_poisson_stage1"
  later <- "samplyr_error_multistage_poisson_later"
  cases <- list(
    bernoulli = list(build(bernoulli, four), stage1),
    pps_poisson = list(build(poisson, four), stage1),
    below_certainty = list(build(take_all, bernoulli), later),
    # Below a sampled unit the Poisson draws are included in its total.
    below_sampled = list(build(srs, bernoulli), NA_character_)
  )
  keys <- c("linearization", "JKn", "BRR", "bootstrap", "subbootstrap")
  checked <- character(0)
  for (case in names(cases)) {
    s <- cases[[case]][[1]]
    class <- cases[[case]][[2]]
    report <- variance_estimators(s)
    taylor <- report[report$estimator == "Taylor linearization", ]
    if (is.na(class)) {
      expect_s3_class(as_svydesign(s, stages = 1), "survey.design2")
      expect_error(as_svydesign(s), "stages = 1", class = later)
      expect_identical(taylor$class, later)
      checked <- c(checked, case)
      next
    }
    expect_error(as_svydesign(s), class = class)
    expect_error(as_svydesign(s, stages = 1), class = class)
    expect_identical(taylor$class, class)
    for (type in c("auto", "JK1", "JKn", "BRR", "bootstrap", "subbootstrap")) {
      expect_error(as_svrepdesign(s, type = type), class = class)
    }
    for (key in intersect(keys, names(ve_labels))) {
      row <- report[report$estimator == ve_labels[[key]], ]
      expect_null(
        ve_disagreement(row, ve_outcome(key, s, NULL)),
        label = paste(case, key)
      )
    }
    checked <- c(checked, case)
  }
  expect_setequal(checked, names(cases))
  # With every unit fielded, the route that replicates each stage remains.
  fielded <- build(bernoulli, four, codes = c(1, 1))
  expect_s3_class(
    as_svrepdesign(fielded, type = "rwyb", replicates = 10),
    "svyrep.design"
  )
})

## The export of every stage

# The variance of the total of a three-stage sample drawn by SRSWOR at each
# stage (Sarndal et al. 1992, sec. 4.4), from the frames and the codes alone.
# A unit not fielded has a known total, `size` times `value`, and adds no
# variance below its stage. No code is shared with the export.
disp_hand_total <- function(s, value) {
  srs <- function(t, below, n_pop) {
    n <- length(t)
    between <- if (n < n_pop) n_pop^2 * (1 - n / n_pop) * var(t) / n else 0
    c(n_pop / n * sum(t), between + n_pop / n * sum(below))
  }
  ea <- function(i) {
    size <- s$ea_frame$size[s$ea_frame$ea == i]
    if (s$eas$ea_code[s$eas$ea == i] != 1) {
      return(c(size * value, 0))
    }
    srs(s$rows$y[s$rows$ea == i], 0, size)
  }
  commune <- function(i) {
    if (s$communes$code[s$communes$commune == i] != 1) {
      return(c(s$frame$size[s$frame$commune == i] * value, 0))
    }
    parts <- vapply(s$eas$ea[s$eas$commune == i], ea, numeric(2))
    srs(parts[1, ], parts[2, ], sum(s$ea_frame$commune == i))
  }
  region <- function(r) {
    parts <- vapply(
      s$communes$commune[s$communes$region == r],
      commune,
      numeric(2)
    )
    srs(parts[1, ], parts[2, ], sum(s$frame$region == r))
  }
  rowSums(vapply(unique(s$frame$region), region, numeric(2)))
}

# Region C is taken whole. Communes are lost at stage 1 and EAs at stage 2.
disp_three_srs <- function(seed) {
  ea_frame <- data.frame(
    commune = rep(1:16, each = 4L),
    ea = 1:64,
    size = 4L + (1:64 * 7L) %% 5L
  )
  region <- rep(c("A", "B", "C"), c(7L, 6L, 3L))
  ea_frame$region <- region[ea_frame$commune]
  frame <- data.frame(
    region = region,
    commune = 1:16,
    size = as.integer(tapply(ea_frame$size, ea_frame$commune, sum))
  )
  listing <- ea_frame[rep(1:64, ea_frame$size), c("region", "commune", "ea")]
  listing$hh <- seq_len(nrow(listing))
  listing$y <- listing$commune + (listing$hh * 13L) %% 11L
  communes <- sampling_design() |>
    add_stage() |>
    stratify_by(region) |>
    cluster_by(commune) |>
    draw(n = c(A = 4, B = 3, C = Inf)) |>
    add_stage() |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 2) |>
    execute(frame, stages = 1, seed = seed)
  first <- !duplicated(communes$region)
  communes$code <- ifelse(first, ifelse(communes$region == "B", 4, 2), 1)
  recorded <- execute(communes, response_status = code, unit_size = size)
  names(ea_frame)[names(ea_frame) == "size"] <- "ea_size"
  eas <- execute(recorded, ea_frame, stages = 2, seed = seed + 100)
  eas$ea_code <- ifelse(!duplicated(eas$commune) & eas$commune %% 2 == 0, 2, 1)
  recorded <- execute(eas, response_status = ea_code, unit_size = ea_size)
  names(ea_frame)[names(ea_frame) == "ea_size"] <- "size"
  list(
    sample = execute(recorded, listing, seed = seed + 200),
    frame = frame,
    ea_frame = ea_frame,
    communes = as.data.frame(communes),
    eas = as.data.frame(eas)
  )
}

test_that("the linearization of units not fielded equals the multi-stage variance by hand", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  lost_eas <- 0L
  for (seed in 1:6) {
    s <- disp_three_srs(seed)
    s$rows <- as.data.frame(s$sample)
    svy <- expect_no_warning(as_svydesign(s$sample))
    expect_identical(ncol(svy$cluster), 3L)
    lost_eas <- lost_eas + sum(s$eas$ea_code != 1)
    # The lost units count as zero, then as 9 per household.
    for (value in c(0, 9)) {
      svy$variables$z <- ifelse(
        is.na(svy$variables$hh),
        value,
        svy$variables$y
      )
      total <- survey::svytotal(~z, svy)
      hand <- disp_hand_total(s, value)
      expect_equal(unname(coef(total)), hand[1], info = seed)
      expect_equal(as.numeric(vcov(total)), hand[2], info = seed)
    }
  }
  expect_gt(lost_eas, 0L)
})

test_that("stages has the same meaning with and without units not fielded", {
  skip_if_not_installed("survey")
  s <- disp_three_srs(3)$sample
  depth <- function(...) ncol(as_svydesign(s, ...)$cluster)
  expect_identical(depth(), 3L)
  expect_identical(depth(stages = 1), 1L)
  expect_identical(depth(stages = 1:2), 2L)
  expect_identical(depth(stages = 1:3), 3L)
  correction <- function(...) as_svydesign(s, ...)$fpc$popsize
  # The last kept stage has no correction, and the stages above keep theirs.
  two <- correction(stages = 1:2)
  region <- as_svydesign(s, stages = 1:2)$variables$region
  expect_equal(unique(two[region == "A", 1]), 7)
  expect_true(any(is.infinite(two[, 2])))
  expect_error(
    as_svydesign(s, stages = 2),
    class = "samplyr_error_survey_argument"
  )
})

test_that("one unit not fielded leaves the standard error close to the full sample", {
  # 18 of 20 areas are drawn, so the ultimate clusters overstate it.
  skip_if_not_installed("survey")
  frame <- data.frame(ea = 1:20, size = 10L)
  listing <- data.frame(ea = rep(1:20, each = 10L), hh = 1:200)
  listing$y <- listing$ea * 5 + listing$hh %% 7
  areas <- sampling_design() |>
    cluster_by(ea) |>
    draw(n = 18) |>
    add_stage() |>
    draw(n = 5) |>
    execute(frame, stages = 1, seed = 5)
  se <- function(svy) {
    as.numeric(survey::SE(survey::svymean(~y, svy, na.rm = TRUE)))
  }
  full <- se(as_svydesign(execute(areas, listing, seed = 6)))
  areas$code <- ifelse(areas$ea == sort(areas$ea)[9], 2, 1)
  recorded <- execute(areas, response_status = code, unit_size = size)
  s <- execute(recorded, listing, seed = 6)
  expect_lt(abs(se(as_svydesign(s)) / full - 1), 0.1)
  expect_gt(se(as_svydesign(s, stages = 1)) / full, 2)
})

test_that("a first stage drawn with replacement has one variance with or without the later stages", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  s1 <- sampling_design() |>
    cluster_by(ea_id) |>
    draw(n = 8, method = "pps_multinomial", mos = households) |>
    add_stage() |>
    draw(n = 4) |>
    execute(frame, stages = 1, seed = 7)
  s1$code <- rep(c(2, 1), c(2, nrow(s1) - 2))
  recorded <- execute(s1, response_status = code, unit_size = households)
  s <- execute(recorded, disp_listing(), seed = 8)
  se <- function(...) {
    svy <- as_svydesign(s, ...)
    as.numeric(survey::SE(survey::svytotal(~income, svy, na.rm = TRUE)))
  }
  expect_equal(se(), se(stages = 1))
})

test_that("pps is brewer or FALSE for a sample with units not fielded", {
  skip_if_not_installed("survey")
  s <- execute(disp_recorded(), disp_listing(), seed = 12)
  same <- function(svy) {
    as.numeric(survey::SE(survey::svytotal(~income, svy, na.rm = TRUE)))
  }
  expect_equal(same(as_svydesign(s, pps = "brewer")), same(as_svydesign(s)))
  expect_error(
    as_svydesign(s, pps = "overton"),
    class = "samplyr_error_survey_argument"
  )
  expect_error(
    as_svydesign(s, pps = "brewer", stages = 1),
    class = "samplyr_error_survey_argument"
  )
})

test_that("variance_estimators() agrees with every export of a recorded sample", {
  skip_if_not_installed("survey")
  skip_if_slow()
  build <- function(frame, n, codes, certainty_size = NULL, stage2 = TRUE) {
    s1 <- sampling_design() |>
      add_stage() |>
      stratify_by(region) |>
      cluster_by(ea_id) |>
      draw(
        n = n,
        method = "pps_brewer",
        mos = households,
        certainty_size = certainty_size
      ) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 3)
    s1$code <- codes(s1)
    recorded <- execute(s1, response_status = code, unit_size = households)
    if (!stage2) {
      return(recorded)
    }
    listing <- disp_listing(frame)
    listing$y <- listing$income
    execute(recorded, listing[listing$ea_id %in% recorded$ea_id, ], seed = 4)
  }
  twelve <- data.frame(
    ea_id = 1:12,
    region = rep(c("A", "B"), each = 6),
    households = c(60, rep(5, 5), 70, rep(4, 5))
  )
  two_lost <- function(s) ifelse(seq_len(nrow(s)) %in% c(1, 6), 2, 1)
  certain_lost <- function(s) ifelse(s$ea_id == 1, 2, 1)
  # SRS reports a first-stage FPC, and three units per stratum cannot pair.
  srs <- function(n, digest, reps = NULL) {
    frame <- data.frame(
      ea = 1:24,
      stratum = rep(c("A", "B", "C"), each = 8L),
      size = 5L
    )
    listing <- data.frame(ea = rep(1:24, each = 5L), hh = 1:120, y = 1:120)
    s1 <- sampling_design() |>
      add_stage() |>
      stratify_by(stratum) |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 5, frame_digest = digest)
    s1$code <- ifelse(duplicated(s1$stratum), 1, 2)
    recorded <- execute(s1, response_status = code, unit_size = size)
    execute(recorded, listing, seed = 6, frame_digest = digest, reps = reps)
  }
  cases <- list(
    plain = build(disp_frame(), 4, two_lost),
    fielded = build(disp_frame(), 4, function(s) rep(1, nrow(s))),
    no_fielded = build(disp_frame(), 4, function(s) {
      ifelse(s$region == "A", 2, 1)
    }),
    certainty = build(twelve, 3, certain_lost, certainty_size = 50),
    genuine_lonely = suppressMessages(
      build(twelve, c(A = 3, B = 2), certain_lost, certainty_size = 50),
      classes = "samplyr_message_singleton_pool"
    ),
    early = build(disp_frame(), 4, two_lost, stage2 = FALSE),
    lost = strip_records(build(disp_frame(), 4, two_lost)),
    srs_odd = srs(3, "none"),
    srs_even = srs(4, "none"),
    stack = srs(4, "summary", reps = 2)
  )
  keys <- c(
    ve_labels,
    joint = "Linearization, joint probabilities",
    gen_boot = "Generalized bootstrap",
    fay_gen_rep = "Fay's generalized replication"
  )
  for (case in names(cases)) {
    s <- cases[[case]]
    report <- suppressMessages(variance_estimators(s))
    for (key in names(keys)) {
      row <- report[report$estimator == keys[[key]], ]
      # A row that does not apply describes no export.
      if (identical(row$status, "not_applicable")) {
        next
      }
      expect_null(
        ve_disagreement(row, ve_outcome(key, s, NULL)),
        label = paste(case, key)
      )
    }
  }
  expect_identical(
    names(cases),
    c(
      "plain",
      "fielded",
      "no_fielded",
      "certainty",
      "genuine_lonely",
      "early",
      "lost",
      "srs_odd",
      "srs_even",
      "stack"
    )
  )
})

test_that("a design file restores the sizes of the units not fielded", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  listing <- disp_listing(frame)
  held_weights <- function(x) {
    rows <- as_svydesign(x)$variables
    rows <- rows[is.na(rows$.sample_id), c("ea_id", ".weight")]
    rows[order(rows$ea_id), ".weight"]
  }
  replayed <- function(s2, frames) {
    path <- withr::local_tempfile(fileext = ".json")
    suppressWarnings(write_design(s2, path))
    replay_design(read_design(path), frames)
  }
  check <- function(s1, unit_size, frames = list(frame, listing)) {
    recorded <- rlang::inject(execute(
      s1,
      response_status = ea_result,
      unit_size = !!rlang::sym(unit_size)
    ))
    s2 <- execute(recorded, frames[[2]], seed = 12)
    held <- s1[s1$ea_result != "interview", ]
    held <- held[order(held$ea_id), ]
    # Weight through stage 1 times the size the field gave.
    expected <- held$.weight * held[[unit_size]]
    expect_equal(held_weights(s2), expected)
    expect_identical(held_weights(replayed(s2, frames)), held_weights(s2))
  }
  s1 <- disp_stage1()
  lost <- s1$ea_id[s1$ea_result != "interview"][1]
  # A size corrected in a frame column, in a joined column, in reordered rows.
  corrected <- s1
  corrected$households[corrected$ea_id == lost] <- 1.5 * 7
  check(corrected, "households")
  joined <- s1
  joined$listed_households <- joined$households * 1.5
  check(joined, "listed_households")
  check(corrected[rev(seq_len(nrow(corrected))), ], "households")
  # One draw of a unit drawn twice with replacement.
  small <- data.frame(ea_id = 1:6, households = c(10, 20, 30, 40, 50, 60))
  wr <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 5, method = "pps_multinomial", mos = households) |>
    add_stage() |>
    draw(n = 3) |>
    execute(small, stages = 1, seed = 7)
  twice <- which(wr$ea_id == wr$ea_id[duplicated(wr$ea_id)][1])
  wr$ea_result <- "interview"
  wr$ea_result[twice[1]] <- "noninterview"
  wr$households[twice[1]] <- 1.5 * wr$households[twice[1]]
  check(wr, "households", list(small, disp_listing(small)))
})

test_that("a record without sizes is neither written nor read", {
  s2 <- execute(disp_recorded(), disp_listing(), seed = 12)
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(write_design(s2, path))
  document <- jsonlite::read_json(path)
  # The call that recorded the codes is the earlier call of the chain.
  record <- document$execution$earlier_calls[[1]]$disposition
  expect_length(record$sizes, length(record$codes))
  document$execution$earlier_calls[[1]]$disposition$sizes <- NULL
  old <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(
    document,
    old,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  )
  expect_error(read_design(old), class = "samplyr_error_design_file_malformed")
  # A sample saved with saveRDS() before the record kept its sizes.
  meta <- attr(s2, "metadata")
  meta$dispositions[["1"]]$sizes <- NULL
  attr(s2, "metadata") <- meta
  rds <- withr::local_tempfile(fileext = ".rds")
  saveRDS(s2, rds)
  expect_error(
    write_design(readRDS(rds), withr::local_tempfile(fileext = ".json")),
    "no sizes",
    class = "samplyr_error_serialize_unsupported"
  )
})

test_that("a size column that is a factor is rejected by class alone", {
  s1 <- disp_stage1()
  s1$households <- factor(s1$households)
  expect_no_warning(expect_error(
    execute(s1, response_status = ea_result, unit_size = households),
    class = "samplyr_error_disposition_codes"
  ))
})

test_that("a census unit not fielded is a certainty stratum under SRS", {
  skip_if_not_installed("survey")
  build <- function(frame, n) {
    listing <- data.frame(
      ea = rep(frame$ea, each = 5L),
      hh = seq_len(5L * nrow(frame)),
      y = seq_len(5L * nrow(frame)) %% 7
    )
    s1 <- sampling_design() |>
      stratify_by(h) |>
      cluster_by(ea) |>
      draw(n = n) |>
      add_stage() |>
      draw(n = 3) |>
      execute(frame, stages = 1, seed = 12)
    s1$status <- ifelse(s1$h == "A", "noninterview", "interview")
    recorded <- execute(s1, response_status = status, unit_size = size)
    execute(recorded, listing, seed = 13)
  }
  # Stratum A is one take-all area, not fielded.
  census <- build(
    data.frame(ea = 1:9, h = c("A", rep("B", 8L)), size = 5L),
    c(A = Inf, B = 3)
  )
  expect_warning(
    as_svydesign(census),
    class = "samplyr_warning_disposition_no_fielded"
  )
  taylor <- suppressWarnings(
    as_svydesign(census, stages = 1),
    classes = "samplyr_warning_disposition_no_fielded"
  )
  held <- taylor$variables[is.na(taylor$variables$.sample_id), ]
  expect_identical(held$ea, 1L)
  expect_identical(sum(attr(taylor, "samplyr_census_rows")), 1L)
  jkn <- suppressWarnings(as_svrepdesign(census, type = "JKn"))
  se <- function(svy) {
    as.numeric(survey::SE(survey::svytotal(~y, svy, na.rm = TRUE)))
  }
  # For a total, the jackknife of ultimate clusters is the linearization.
  expect_equal(se(jkn), se(taylor))
  # Closed form: the weights sum to the 45 households in every sample, so the
  # total has no variance. survey treats the placeholder's stratum as a census.
  withr::local_options(survey.lonely.psu = "fail")
  every_row <- function(svy) survey::svytotal(~ I(0 * .weight + 1), svy)
  expect_equal(as.numeric(coef(every_row(taylor))), 45)
  expect_equal(as.numeric(survey::SE(every_row(taylor))), 0)
  expect_equal(as.numeric(survey::SE(every_row(jkn))), 0)
  report <- suppressWarnings(variance_estimators(census))
  expect_identical(
    report$status[report$estimator == "Stratified jackknife (JKn)"],
    "approximate"
  )

  # One area of two drawn in stratum A is a stratum of one, and still warns.
  lone <- suppressMessages(
    build(
      data.frame(ea = 1:10, h = c("A", "A", rep("B", 8L)), size = 5L),
      c(A = 1, B = 3)
    ),
    classes = "samplyr_message_singleton_pool"
  )
  expect_warning(
    suppressWarnings(
      as_svydesign(lone),
      classes = "samplyr_warning_disposition_no_fielded"
    ),
    class = "samplyr_warning_lonely_psu"
  )
  expect_error(
    suppressWarnings(as_svrepdesign(lone, type = "JKn")),
    class = "samplyr_error_svrep_conversion_failed"
  )
})

test_that("a PPS certainty unit not fielded adds no variance to the Taylor export", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  frame <- data.frame(
    ea = 1:12,
    h = rep(c("A", "B"), each = 6L),
    size = c(60, rep(5, 5), 70, rep(4, 5))
  )
  ea <- rep(frame$ea, frame$size)
  listing <- data.frame(ea, hh = seq_along(ea), y = seq_along(ea))
  s1 <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = 3, method = "pps_brewer", mos = size, certainty_size = 50) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 3)
  expect_true(1L %in% s1$ea)
  s1$status <- ifelse(s1$ea == 1L, "noninterview", "interview")
  recorded <- execute(s1, response_status = status, unit_size = size)
  s <- execute(recorded, listing, seed = 4)
  taylor <- suppressWarnings(
    as_svydesign(s, stages = 1),
    classes = "samplyr_warning_disposition_no_fielded"
  )
  # The indicator is defined on the placeholder row as well.
  held <- survey::svytotal(~ I(!is.na(y)), taylor)
  jkn <- suppressWarnings(as_svrepdesign(s, type = "JKn"))
  expect_equal(
    as.numeric(survey::SE(held)),
    as.numeric(survey::SE(survey::svytotal(~ I(!is.na(y)), jkn)))
  )
  observed <- survey::svytotal(~y, taylor, na.rm = TRUE)
  expect_equal(
    as.numeric(survey::SE(observed)),
    as.numeric(survey::SE(survey::svytotal(~y, jkn, na.rm = TRUE)))
  )
})

test_that("a one-stage pool of a finalized reserve worked in full adds no variance", {
  skip_if_not_installed("survey")
  withr::local_options(survey.lonely.psu = "fail")
  settle <- function(census_n, nonrespondent = NULL) {
    frame <- data.frame(
      id = seq_len(census_n + 9L),
      h = c(rep("A", census_n), rep("B", 9L))
    )
    # y lies in the census stratum alone, z varies in both.
    frame$y <- ifelse(frame$h == "A", frame$id, 0)
    frame$z <- frame$id
    issued <- sampling_design() |>
      stratify_by(h) |>
      draw(n = c(A = Inf, B = 3), reserve = 2) |>
      execute(frame, seed = 12)
    issued$status <- ifelse(issued$.reserve_1 == 0L, "interview", NA)
    issued$status[issued$id %in% nonrespondent] <- "noninterview"
    execute(issued, response_status = status)
  }
  total <- function(svy, f) survey::svytotal(f, svy, na.rm = TRUE)
  for (census_n in c(1L, 2L, 4L)) {
    settled <- settle(census_n)
    taylor <- as_svydesign(settled)
    jkn <- as_svrepdesign(settled, type = "JKn")
    # Closed form: every census unit responded, so the total of y is the
    # population's in every sample.
    expected <- sum(seq_len(census_n))
    for (svy in list(taylor, jkn)) {
      expect_equal(as.numeric(coef(total(svy, ~y))), expected)
      expect_equal(as.numeric(survey::SE(total(svy, ~y))), 0)
    }
    # For a total, the jackknife of ultimate clusters is the linearization.
    expect_equal(
      as.numeric(survey::SE(total(jkn, ~z))),
      as.numeric(survey::SE(total(taylor, ~z)))
    )
    for (type in c("bootstrap", "subbootstrap")) {
      rep <- as_svrepdesign(settled, type = type, replicates = 20)
      census <- rep$variables$h %in% "A"
      expect_identical(
        unique(as.vector(weights(rep, "analysis")[census, ])),
        1,
        info = paste(type, census_n)
      )
    }
    # survey's bootstrap scales by the harmonic mean of the primary units
    # per stratum, which the census strata must not enter: stratum B alone.
    boot <- as_svrepdesign(settled, type = "bootstrap", replicates = 20)
    expect_equal(boot$scale, 3 / (2 * 19))
  }
  # A census pool with a nonrespondent is adjusted, so it stays a draw.
  partial <- settle(4L, nonrespondent = 2L)
  expect_gt(as.numeric(survey::SE(total(as_svydesign(partial), ~y))), 0)
})

test_that("a record where every unit was fielded gives the same analysis as no record", {
  skip_if_not_installed("survey")
  frame <- data.frame(
    ea = 1:24,
    stratum = rep(c("A", "B", "C"), each = 8L),
    size = 5L
  )
  listing <- data.frame(
    ea = rep(frame$ea, each = 5L),
    hh = 1:120
  )
  # Areas differ, so varcomp() identifies the between-PSU component.
  listing$y <- 10 * (listing$ea %% 4) + listing$hh %% 3
  areas <- sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(ea) |>
    draw(n = 3) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 5)
  areas$status <- "interview"
  fielded <- execute(
    execute(areas, response_status = status, unit_size = size),
    listing,
    seed = 6
  )
  ordinary <- execute(areas, listing, seed = 6)
  other <- execute(areas, listing, seed = 7)
  for (x in c("fielded", "ordinary", "other")) {
    s <- get(x)
    s$a <- TRUE
    s$b <- TRUE
    assign(x, s)
  }
  expect_identical(fielded$hh, ordinary$hh)
  expect_equal(varcomp(fielded, ~y), varcomp(ordinary, ~y))
  share <- function(s) {
    share_weights(
      s,
      targets = data.frame(person = listing$hh),
      links = data.frame(hh_link = listing$hh, person_link = listing$hh),
      by = c(hh = "hh_link"),
      to = c(person = "person_link"),
      within = NULL,
      multiplicity = complete_links(),
      target_scope = "population"
    )
  }
  expect_equal(share(fielded)$.weight, share(ordinary)$.weight)
  stacked <- function(s) {
    stack_frames(
      a = s,
      b = other,
      key = hh,
      membership = c(a = "a", b = "b")
    )
  }
  expect_equal(stacked(fielded)$.weight, stacked(ordinary)$.weight)

  # A unit not fielded is still an error.
  areas$status[1] <- "noninterview"
  held <- execute(
    execute(areas, response_status = status, unit_size = size),
    listing,
    seed = 6
  )
  expect_error(varcomp(held, ~y), class = "samplyr_error_disposition_export")
})

## Columns that do not describe the unit recorded

test_that("a unit not fielded has no value of a column of its final units", {
  skip_if_not_installed("survey")
  frame <- disp_listing()
  eas <- disp_frame()
  frame <- merge(frame, eas, by = "ea_id")
  # One file with a row per household is the frame of both stages.
  s1 <- execute(disp_design(), frame, stages = 1, seed = 11)
  s1$ea_result <- disp_codes(s1, b = c(1, 1, 1, 1))
  s1$ea_result <- ifelse(
    s1$ea_id %in% unique(s1$ea_id)[2:3],
    "noninterview",
    "interview"
  )
  s <- execute(s1, response_status = ea_result, unit_size = households) |>
    execute(frame, seed = 12)
  held <- sample_dispositions(s)[["1"]]$units$rows
  expect_false("income" %in% names(held))
  expect_true(all(c("region", "households", "ea_result") %in% names(held)))
  fielded <- sum(s$.weight * s$income)
  total <- function(svy) {
    unname(coef(survey::svytotal(~income, svy, na.rm = TRUE)))
  }
  expect_equal(total(as_svydesign(s)), fielded)
  expect_equal(total(as_svydesign(s, stages = 1)), fielded)
  expect_equal(total(as_svrepdesign(s, type = "JKn")), fielded)
})

test_that("a column replaced by a later register has no value for the unit above", {
  skip_if_not_installed("survey")
  # The EA register has a column `income`, as the household register has.
  eas <- disp_frame()
  eas$income <- 1000
  s1 <- execute(disp_design(), eas, stages = 1, seed = 11)
  s1$ea_result <- disp_codes(s1)
  recorded <- execute(s1, response_status = ea_result, unit_size = households)
  # Until a later register replaces it, the column describes the EA.
  held <- sample_dispositions(recorded)[["1"]]$units$rows
  expect_identical(unique(held$income), 1000)
  listing <- disp_listing()
  check <- function(s) {
    held <- sample_dispositions(s)[["1"]]$units$rows
    expect_false("income" %in% names(held))
    expect_true(all(c("region", "households") %in% names(held)))
    for (svy in list(as_svydesign(s), as_svydesign(s, stages = 1))) {
      expect_equal(
        unname(coef(survey::svytotal(~income, svy, na.rm = TRUE))),
        sum(s$.weight * s$income)
      )
    }
  }
  check(execute(recorded, listing, seed = 12))
  stack <- execute(recorded, listing, seed = 12, reps = 2)
  check(stack[stack$.replicate == 1, ])
})

## The report and the exports of methods without a variance estimator

# Every row of the report against the export it describes, the joint
# probabilities excepted.
disp_expect_agreement <- function(s, label) {
  keys <- c(
    ve_labels,
    gen_boot = "Generalized bootstrap",
    fay_gen_rep = "Fay's generalized replication"
  )
  report <- suppressMessages(variance_estimators(s))
  for (key in names(keys)) {
    row <- report[report$estimator == keys[[key]], ]
    if (!identical(row$status, "not_applicable")) {
      expect_null(
        ve_disagreement(row, ve_outcome(key, s, NULL)),
        label = paste(label, key)
      )
    }
  }
  stats::setNames(report$status, report$estimator)
}

test_that("the report of a recorded sample with variance strata agrees with its exports", {
  skip_if_not_installed("survey")
  frame <- disp_frame()
  frame$half <- rep(1:2, each = 6)
  s1 <- sampling_design() |>
    add_stage() |>
    stratify_by(region, half, variance_strata = region) |>
    cluster_by(ea_id) |>
    draw(n = 2) |>
    add_stage() |>
    draw(n = 3) |>
    execute(frame, stages = 1, seed = 3)
  s1$code <- ifelse(seq_len(nrow(s1)) == 2, 2, 1)
  s <- execute(s1, response_status = code, unit_size = households) |>
    execute(disp_listing(frame), seed = 4)
  status <- disp_expect_agreement(s, "variance strata")
  expect_identical(
    unname(status[ve_labels[c("JKn", "BRR", "Fay", "bootstrap")]]),
    rep("unsupported", 4)
  )
})

test_that("a recorded sample keeps the errors of a method without a variance estimator", {
  skip_if_not_installed("survey")
  class <- "samplyr_error_variance_method_unsupported"
  frame <- disp_frame()
  frame$x <- frame$ea_id %% 5
  frame$z <- frame$ea_id %% 7
  listing <- disp_listing(frame)
  listing$y <- listing$income
  first <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 8, method = "lpm2", spread = c(x, z)) |>
    add_stage() |>
    draw(n = 3)
  s1 <- execute(first, frame, stages = 1, seed = 3)
  s1$code <- ifelse(seq_len(nrow(s1)) == 2, 2, 1)
  recorded <- execute(s1, response_status = code, unit_size = households) |>
    execute(listing, seed = 4)
  plain <- execute(s1, listing, seed = 4)
  for (s in list(plain, recorded)) {
    expect_error(as_svydesign(s, stages = 1), class = class)
    for (type in c("JK1", "bootstrap")) {
      expect_error(as_svrepdesign(s, type = type), class = class)
    }
    expect_s3_class(
      suppressWarnings(as_svrepdesign(s, type = "subbootstrap")),
      "svyrep.design"
    )
  }
  status <- disp_expect_agreement(recorded, "lpm2")
  expect_identical(
    unname(status[ve_labels[c("JK1", "bootstrap", "subbootstrap")]]),
    c("unsupported", "unsupported", "approximate")
  )

  # Below a certainty EA, the households are the primary units.
  listing$u <- listing$hh_id %% 11
  listing$v <- listing$hh_id %% 13
  second <- sampling_design() |>
    add_stage() |>
    cluster_by(ea_id) |>
    draw(n = 6, method = "pps_brewer", mos = mos, certainty_size = 500) |>
    add_stage() |>
    draw(n = 4, method = "lpm2", spread = c(u, v))
  frame$mos <- ifelse(frame$ea_id == 1, 1000, 10)
  s1 <- execute(second, frame, stages = 1, seed = 3)
  s1$code <- ifelse(s1$ea_id == max(s1$ea_id), 2, 1)
  s <- execute(s1, response_status = code, unit_size = households) |>
    execute(listing, seed = 4)
  expect_error(as_svydesign(s, stages = 1), class = class)
  disp_expect_agreement(s, "lpm2 below certainty")
})
