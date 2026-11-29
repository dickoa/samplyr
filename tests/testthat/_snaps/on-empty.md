# no export describes a sample that selected nothing

    Code
      as_svydesign(samples$one_phase)
    Condition
      Error in `as_svydesign()`:
      ! `as_svydesign()` cannot export a sample with no rows.
      x The selection is empty, a valid realization of a random-size design. Its estimate of every total is zero, and it holds nothing to estimate a variance from.
      i Check `nrow()` before analyzing one realization. Over repeated executions, count an empty one as an estimate of zero.

