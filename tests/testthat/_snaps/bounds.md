# the capping message names the strata and the units moved

    Code
      invisible(execute(draw(stratify_by(sampling_design(), h, variance = variance,
      alloc = "neyman"), n = 300), frame, seed = 1))
    Message
      The allocation exceeds the number of units in 1 of 3 strata, and that stratum is selected in full.
      i Capped strata: "A".
      i 17 units are reallocated to the other strata.

