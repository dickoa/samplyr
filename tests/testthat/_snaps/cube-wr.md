# every unit must be selected at a stage below cube_wr

    Code
      execute(sampled, frame, seed = 1)
    Condition
      Error in `execute()`:
      ! Stage 1 is drawn with "cube_wr", and a stage below it is sampled.
      x A unit can be hit several times, and samplyr has no variance form for separate subsamples of one unit.
      i Use the method at the last stage, or above stages that select every unit with `draw(frac = 1)`. Above sampled stages, use "pps_chromy" for minimum replacement, or a method with replacement such as "pps_multinomial".

