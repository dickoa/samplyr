# the forms stop with an error on what they cannot use

    Code
      exact_variance(dplyr::select(spatial, -lat))
    Condition
      Error in `as_svrepdesign()`:
      ! The variance form of stage 1 requires its coordinates in the rows of the sample, which no longer contain them as finite numbers.
      x Columns: lat.
      i Keep the columns used by the draw in the sample.

