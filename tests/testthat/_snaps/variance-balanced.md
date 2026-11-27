# the forms refuse what they cannot read

    Code
      exact_variance(dplyr::select(spatial, -lat))
    Condition
      Error in `as_svrepdesign()`:
      ! The variance form of stage 1 reads its coordinates from the sample's rows, which no longer hold them as finite numbers.
      x Columns: lat.
      i Keep the columns the draw used on the sample.

