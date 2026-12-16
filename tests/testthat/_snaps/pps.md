# the shortfall message reads as intended

    Code
      invisible(execute(poisson_design(n = 40), skewed_pps_frame(), seed = 1))
    Condition
      Warning:
      Stage 1: the expected sample size under "pps_poisson" is below the reachable target in 1 pool.
      x Reachable 40 units, expected 6.9.
      x 3 units have an inclusion probability clipped at 1.
      i Select dominant units with certainty through `certainty_size` or `certainty_prop`.
      i See `?selection_methods` for the target and expected sample sizes under "pps_poisson".

