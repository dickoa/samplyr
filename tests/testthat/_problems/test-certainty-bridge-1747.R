# Extracted from test-certainty-bridge.R:1747

# prequel ----------------------------------------------------------------------
certainty_bridge_design <- function(plan = certainty_plan_fixture()) {
  sampling_design("bridge") |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    draw(n = plan)
}
certainty_tampered_file <- function(path, f) {
  doc <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  doc <- f(doc)
  out <- withr::local_tempfile(fileext = ".json", .local_envir = parent.frame())
  jsonlite::write_json(
    doc,
    out,
    auto_unbox = TRUE,
    digits = NA,
    na = "null",
    null = "null"
  )
  out
}
segment_frame <- function() {
  frame <- certainty_element_frame()
  frame$segment <- ceiling(frame$person / 100)
  frame$segment_size <- ave(
    frame$person,
    frame$psu_id,
    frame$segment,
    FUN = length
  )
  frame
}
segment_design <- function(plan, per_psu = 1) {
  sampling_design() |>
    add_stage() |>
    stratify_by(stratum) |>
    cluster_by(psu_id) |>
    draw(n = plan, method = "pps_systematic", mos = N) |>
    add_stage() |>
    cluster_by(segment) |>
    draw(n = per_psu, method = "pps_systematic", mos = segment_size) |>
    add_stage()
}
systematic_jip <- function(pik) {
  ends <- cumsum(pik)
  starts <- ends - pik
  cuts <- sort(unique(c(0, 1, (c(starts, ends) %% 1))))
  out <- matrix(0, length(pik), length(pik))
  for (k in seq_len(length(cuts) - 1L)) {
    u <- (cuts[k] + cuts[k + 1L]) / 2 + 0:(ceiling(sum(pik)) - 1L)
    taken <- vapply(
      seq_along(pik),
      function(i) {
        any(u > starts[i] & u <= ends[i])
      },
      logical(1)
    )
    out[taken, taken] <- out[taken, taken] + (cuts[k + 1L] - cuts[k])
  }
  out
}
pair_design_frame <- function() {
  certainty_element_frame(certainty_pair_register())
}
pair_sample <- function(method = "pps_brewer", seed = 4) {
  frame <- pair_design_frame()
  frame$y <- (frame$person %% 7) + (frame$N %% 5)
  execute(
    certainty_zone_design(certainty_pair_fixture(), method),
    frame,
    seed = seed
  )
}

# test -------------------------------------------------------------------------
skip_if_slow()
skip_if_not_installed("survey")
skip_if_not_installed("svrep")
s <- pair_sample()
v_lin <- stats::vcov(survey::svytotal(~y, as_svydesign(s)))[1]
expect_no_warning(as_svrepdesign(s, type = "JKn"))
v <- variance_estimators(s)
expect_identical(
    v$status[v$estimator == "Stratified jackknife (JKn)"],
    "supported"
  )
