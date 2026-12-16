# the message for a take-all stage names its cause

    Code
      invisible(execute(subsample_households(frac = 0.5, method = "systematic",
        round = "nearest"), one_household_pools(), seed = 1))
    Condition
      Warning:
      Stage 3: every unit of every pool is selected.
      x Requested 6 units, selected all 6 available.
      i Every pool has a single unit, so each pool is selected in full.
      i To subsample the units selected at an earlier stage, execute that stage alone and draw a new design from the result, which records a second phase.
      i The sampling variance of this stage is zero. Earlier stages are unaffected, and the design is a census only when every unit is selected at every stage.
    Code
      invisible(execute(draw(stratify_by(sampling_design(), g), frac = 0.2, min_n = 3),
      data.frame(g = rep(1:5, each = 3), id = 1:15), seed = 1))
    Condition
      Warning:
      Stage 1: every unit of every pool is selected.
      x Requested 15 units, selected all 15 available.
      i The fraction is below 1, but after rounding or raising to `min_n` the sample size of every pool equals its size.
      i The sampling variance of this stage is zero. Earlier stages are unaffected, and the design is a census only when every unit is selected at every stage.

# the aggregated messages read as intended

    Code
      invisible(execute(short_psu_design(), short_psu_frame(), seed = 1))
    Condition
      Warning:
      Stage 2: the requested sample size exceeds the number of units in 3 of 6 pools, and every unit of those pools is selected.
      x Requested 60 units, selected 39.
      i Capped pools: "c1", "c2", and "c3".
      i Weights can differ across pools when some are sampled and others are selected in full. Every capped pool is listed in the pool_keys field of the warning's payload, and its size in the capped rows of `frame_summary(sample, detail = "pool")`.
    Code
      invisible(execute(many_pool_design(60), many_pool_frame(n_pools = 60, small = 40),
      seed = 1))
    Condition
      Warning:
      Stage 2: the requested sample size exceeds the number of units in 40 of 60 pools, and every unit of those pools is selected.
      x Requested 600 units, selected 280.
      i Capped pools: "c001", "c002", "c003", "c004", "c005", and 35 more.
      i Weights can differ across pools when some are sampled and others are selected in full. Every capped pool is listed in the pool_keys field of the warning's payload, and its size in the capped rows of `frame_summary(sample, detail = "pool")`.

# the census and nominal-cap messages read as intended

    Code
      invisible(execute(draw(stratify_by(sampling_design(), stratum, alloc = "proportional"),
      n = 20), strat, seed = 1))
    Condition
      Warning:
      Stage 1: every unit of every pool is selected.
      x Requested 20 units, selected all 10 available.
      i Exhausted pools: "A" and "B".
      i The sampling variance of this stage is zero. Earlier stages are unaffected, and the design is a census only when every unit is selected at every stage.
    Code
      invisible(execute(draw(add_stage(draw(cluster_by(add_stage(sampling_design(),
      "psu"), psu), n = 2), "unit"), n = 10), data.frame(psu = rep(c("c1", "c2", "c3"),
      each = 4), id = 1:12), seed = 1))
    Condition
      Warning:
      Stage 2: every unit of every pool is selected.
      x Requested 20 units, selected all 8 available.
      i Exhausted pools: "c1" and "c2".
      i The sampling variance of this stage is zero. Earlier stages are unaffected, and the design is a census only when every unit is selected at every stage.
    Code
      invisible(execute(draw(sampling_design(), n = 20, method = "bernoulli"),
      data.frame(id = 1:10), seed = 1))
    Condition
      Warning:
      Stage 1: the target expected sample size exceeds the number of units in 1 of 1 pool.
      x Requested 20 units, target capped at 10.
      i With a random-size method, the realized sample size can be smaller than the capped target.

