# the exact form is an error where a single unit has the extra hit

    Code
      pmr_variance(s, minimum_replacement = "syg")
    Condition
      Error in `as_svrepdesign()`:
      ! Stage 1 has 1 stratum where a single unit has an extra hit.
      x The extra hits of such a stratum are a sample of one unit, which has no variance estimator, so `minimum_replacement = "syg"` has no exact form there.
      i `minimum_replacement = "approximate"` treats every hit of such a stratum as a draw with replacement. Consider combining selection strata before sampling to increase the number of extra hits per stratum.

# systematic minimum replacement takes the reading with replacement only

    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(minimum_replacement = "syg"))
    Condition
      Error in `as_svrepdesign()`:
      ! Generalized replicates cannot represent stage 1, drawn with "pps_systematic_mr".
      x A systematic walk never selects some pairs of units together, so the exact form of `minimum_replacement = "syg"` does not exist for it.
      i `minimum_replacement = "approximate"` and `"brewer"` require no joint probabilities.
    Code
      as_svrepdesign(s, type = "gen_boot", systematic_variance = "approximate",
        variance_options = list(systematic = "sd2"))
    Condition
      Error in `as_svrepdesign()`:
      ! Successive differences are not available for stage 1, drawn with minimum replacement.
      i Use `systematic = "approximate"`.

