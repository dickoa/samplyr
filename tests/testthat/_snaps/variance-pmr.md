# the exact form is refused where a single unit holds the extra hit

    Code
      pmr_variance(s, minimum_replacement = "syg")
    Condition
      Error in `as_svrepdesign()`:
      ! Stage 1 has 1 stratum where a single unit holds an extra hit.
      x The extra hits of such a stratum are a sample of one unit, which has no variance estimator, so `minimum_replacement = "syg"` has no exact form there.
      i `minimum_replacement = "approximate"` reads every hit of the stage as a draw with replacement. Strata collapsed before sampling hold more extra hits each.

# systematic minimum replacement takes the reading with replacement only

    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(minimum_replacement = "syg"))
    Condition
      Error in `as_svrepdesign()`:
      ! Generalized replicates cannot represent stage 1, drawn with "pps_systematic_mr".
      x A systematic walk never selects some pairs of units together, so the exact form of `minimum_replacement = "syg"` does not exist for it.
      i `minimum_replacement = "approximate"` and `"brewer"` need no joint probabilities.
    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(systematic = "sd2"))
    Condition
      Error in `as_svrepdesign()`:
      ! Successive differences are not given to stage 1, drawn with minimum replacement.
      i Use `systematic = "approximate"`.

