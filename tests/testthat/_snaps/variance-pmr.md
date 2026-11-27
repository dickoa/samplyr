# systematic minimum replacement takes the reading with replacement only

    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(minimum_replacement = "syg"))
    Condition
      Error in `as_svrepdesign()`:
      ! Generalized replicates cannot represent stage 1, drawn with "pps_systematic_mr".
      x A systematic walk never selects some pairs of units together, so the exact form of `minimum_replacement = "syg"` does not exist for it.
      i `type = "subbootstrap"` gives a generic bootstrap for this stage.
    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(systematic = "sd2"))
    Condition
      Error in `as_svrepdesign()`:
      ! Successive differences are not given to stage 1, drawn with minimum replacement.
      i Use `systematic = "approximate"`.

