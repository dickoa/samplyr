# Extracted from test-export-replicates.R:467

# test -------------------------------------------------------------------------
skip_if_not_installed("survey")
frame <- data.frame(ea = 1:17, h = c("A", rep("B", 8L), rep("C", 8L)))
listing <- data.frame(ea = rep(frame$ea, each = 5L), hh = 1:85, y = 1:85)
design <- sampling_design() |>
    stratify_by(h) |>
    cluster_by(ea) |>
    draw(n = c(A = Inf, B = 4, C = 4)) |>
    add_stage() |>
    draw(n = 3)
ordinary <- execute(design, list(frame, listing), seed = 12)
areas <- execute(design, frame, stages = 1, seed = 12)
areas$status <- ifelse(areas$h == "A", "noninterview", "interview")
recorded <- execute(
    execute(areas, response_status = status, unit_size = 5),
    listing,
    seed = 13
  )
