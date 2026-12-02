# Extracted from test-prn.R:1214

# prequel ----------------------------------------------------------------------
two_stage_bernoulli <- function(first, second) {
  sampling_design() |>
    add_stage() |>
    cluster_by(psu) |>
    draw(
      frac = 0.5,
      method = "bernoulli",
      prn = {{ first }},
      on_empty = "silent"
    ) |>
    add_stage() |>
    draw(
      frac = 0.5,
      method = "bernoulli",
      prn = {{ second }},
      on_empty = "silent"
    )
}
prn_repeated_design <- function(method = "bernoulli", parent = "srswr") {
  design <- sampling_design() |>
    add_stage() |>
    cluster_by(psu)
  design <- if (parent == "srswr") {
    draw(design, n = 4, method = "srswr")
  } else {
    draw(design, n = 4, method = parent, mos = sz)
  }
  design <- add_stage(design)
  switch(
    method,
    bernoulli = draw(design, frac = 0.5, method = method, prn = u),
    pps_poisson = draw(design, frac = 0.5, method = method, mos = m, prn = u),
    draw(design, n = 2, method = method, mos = m, prn = u)
  )
}
prn_repeated_frame <- function() {
  data.frame(
    psu = rep(1:2, each = 4),
    sz = rep(c(3, 1), each = 4),
    id = 1:8,
    u = c(0.1, 0.2, 0.6, 0.7, 0.15, 0.35, 0.55, 0.85),
    m = 1,
    y = rep(1:4, 2)
  )
}

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
frame <- prn_repeated_frame()[1:4, ]
s <- suppressMessages(execute(prn_repeated_design(), frame, seed = 2))
path <- withr::local_tempfile(fileext = ".json")
write_design(s, path, frame = frame)
replayed <- suppressMessages(replay_design(path, frame))
