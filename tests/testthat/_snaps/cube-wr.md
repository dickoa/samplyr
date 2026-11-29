# a stage below samples only when it takes every unit

    Code
      execute(sampled, frame, seed = 1)
    Condition
      Error in `execute()`:
      ! Stage 1 is drawn with "cube_wr" and a stage below it samples.
      x A unit can be hit several times, and the variance of separate subsamples of one unit has no form here yet.
      i Use the method at the last stage, or above stages that take every unit with `draw(frac = 1)`. "pps_chromy" draws a first stage with replacement above sampled stages.

