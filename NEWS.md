# samplyr 0.52.0

Initial release. samplyr specifies survey sampling designs as pipelines,
executes them against sampling frames, and keeps the design metadata
needed for weighting, replay, and export to the survey and srvyr packages.

## Design grammar

* A design is built with `sampling_design()`, `add_stage()`,
  `stratify_by()`, `cluster_by()` and `draw()`, independently of any frame,
  and run with `execute()`. The same design can be reused across frames.
* Multi-stage designs run against one hierarchical frame or one register per
  stage. Stages can be executed one at a time, and `execute()` on a
  partial sample runs the remaining stages. Either way the rows of a later
  stage keep the columns of the units selected above them. A sample
  passed as the frame of a new design starts a second phase, whose rows
  keep the position of the first-phase rows they came from, so the export
  links the phases without a declared identifier, and the hit of a unit
  drawn more than once, so a subsample within each hit exports as one
  phase.
* Cluster ids may be numbered within the level above them, so town 1 of
  every county is a separate unit. `cluster_by(nest = FALSE)` instead declares
  ids unique across strata and checks it.
* `validate_frame()` runs every check `execute()` would run, and
  `frame_summary()` previews pool sizes and selection probabilities without
  drawing. Both name the pools too small for their sample size, and
  `validate_frame()` also names the strata an explicit size table gives a
  sample size that a parent does not contain.
* `Inf` in a named `n` or an `n` table selects every unit of a stratum, so a
  take-all stratum stays complete when a design runs on a later register. The
  `take_all` strata of a svyplan allocation are read this way.
* `draw(on_capped = "error")` stops with an error before anything is drawn
  when a fixed sample size exceeds a pool the stage could reach. By default
  such a pool is selected in full, with a warning.
* `draw(reserve = r)` lists `r` reserve units after the main sample of each
  pool, or the whole pool with `reserve = Inf`, in a random release order,
  so units that fail in the field are replaced inside the design.
  `execute(sample, response_status = col)` finalizes the lists from the
  field's AAPOR disposition codes and weights the respondents, as
  `?reserve_lists` describes.
* A unit of an upper stage that the field could not reach, such as an EA
  closed by insecurity, is recorded with `execute(sample, response_status =
  col, unit_size = size)` before the next stage is drawn. The weights stay
  unchanged, and the export keeps the unit as a row with its weight, so
  the analysis can adjust for it, as `?units_not_fielded` describes.
* `compare_designs()` compares two designs on one frame, by allocation or
  by the first-order inclusion probability or expected number of hits of
  every unit. A protocol requirement written as a design can be checked
  this way without a reference implementation.
* Designs, samples, summaries, design comparisons, frame stacks and rotation
  programs print as plain text, and each has a `format()` method that
  returns the printed lines. A design prints the verbs of each stage under
  its heading, and `summary()` gives the counts and figures of each stage
  under the same headings.
* `exante_expectation()` returns the inclusion probability a design gives
  each unit of a register, or its expected number of hits under a design
  drawn with or minimum replacement, without drawing.
* Errors name the argument or frame column at fault and suggest the fix.
  Every condition has a stable class for programmatic handling, and
  errors, warnings and messages inherit `samplyr_error`, `samplyr_warning`
  and `samplyr_message`.

## Selection methods

* Eighteen built-in methods: simple random sampling with and without
  replacement, systematic and Bernoulli sampling, seven PPS methods
  without replacement, three with or minimum replacement (multinomial,
  Chromy's sequential method and systematic PPS with minimum
  replacement), and balanced sampling (cube, cube with replacement, local
  pivotal, spatially correlated Poisson).
* Certainty selection for large units through absolute or proportional
  thresholds, also for the methods that can select a unit more than once,
  which then select it once. Units a fixed-size PPS draw selects with
  certainty by their size are reported, and `frame_summary()` counts them
  before drawing.
* Permanent random numbers coordinate samples across surveys and rounds,
  for simple random sampling too, whose draws on the same numbers are
  nested in the sample size. Within one survey, each stage and each phase
  needs separate numbers, and a stage that reuses those its units were
  selected on is an error, since its probabilities would no longer multiply.
* Custom methods registered with `sondage::register_method()` work
  throughout the package.

## Stratification and allocation

* Proportional, equal, Neyman, optimal and power allocation, custom sizes
  per stratum, and minimum and maximum sizes per stratum.
* Sampling fractions with bounds per stratum.
* Control sorting and serpentine ordering for implicit stratification.
* `stratify_by(variance_strata = )` groups strata that draw one unit for the
  variance, the collapsed strata estimator, at any stage and within each
  parent unit, from a frame column checked before the draw. The sample and
  its weights do not change. Linearization and the replicate types that
  support the groups use them. Phases, shared weights, finalized reserves
  and frame stacks do not support them, and `variance_estimators()` reports
  which route uses them.

## Panels and replication

* Panel assignment and rotation schedules that index time by reporting
  period and subround, as svyplan does. `execute(master, period = ,
  subround = )` draws an occasion with exact activation weights, or
  a window of several, such as a quarter of monthly subrounds or a rolling
  quarter, pooled into one sample. `rotation_program()` links the
  selections of a panel replenished across frame vintages, and
  `stack_periods()` stacks periods or occasions for change estimation.
  Both take a master drawn one cohort at a time.
  `subrounds()` spreads a sample over the subrounds of one period visited
  once, such as the months of a yearly survey. The later stages can be
  drawn one occasion at a time as listing proceeds, a schedule's `visit`
  column opening new cohorts in primary units that stay in the survey.
  Small strata need a unit in each period rather than in each subround.
* `execute(reps = R)` draws independent replicate samples.

## Analysis and export

* `as_svydesign()`, `as_svrepdesign()`, `as_survey_design()` and
  `as_survey_rep()` export a sample with its strata, clusters, weights and
  finite population corrections for every stage.
* Linearization and replicate weights (bootstrap, jackknife, BRR,
  Rao-Wu-Yue-Beaumont, random groups) cover multi-stage, PPS, certainty,
  balanced and two-phase designs. Rao-Wu-Yue-Beaumont replicates a
  two-phase sample with a Bernoulli, Poisson or SRSWOR second phase.
  `variance_estimators()` reports before sampling which estimators a design
  supports, and on an executed sample reads what the sample drew, so the
  frame is not needed to determine them.
* The generalized bootstrap and Fay's generalized replication build
  replicate weights from the sample's own variance estimator, stage by
  stage, with exact joint probabilities for CPS and Sampford at every stage
  and for Brewer's method with two draws per stratum or in a stratum small
  enough to enumerate, successive differences in the sampler's order as an
  option for systematic stages, the local mean form for spatially balanced
  stages, the residuals on the balancing variables as an option for cube
  stages, bounded ones included, with the landing phase's variance from
  redraws on the frame as a further option, minimum-replacement stages read
  on their extra hits, with Brewer's approximation or Chromy's exact joint
  probabilities as options, and two-phase samples in the pair form of
  Hidiroglou, Rao and Haziza, generalized to a first-phase term over
  clusters, with Poisson second phases, second phases drawn in several
  SRSWOR stages, and spatially balanced or balanced second phases
  included. A `seed` makes the columns reproducible. With it, `gen_boot`
  also matches the two phases of a sample where the form allows, as the
  `phase1_aligned` entry of its replication record says, so a calibration
  of the second phase on the first is recomputed in every replicate.
* `stages = 1` exports any single-phase sample by ultimate clusters, the
  variance many survey programs publish, with certainty units and take-all
  strata moved down a stage, and `stages = 1:k` includes the stages
  below k in the stage-k totals.
* A drawn occasion exports by ultimate clusters, the variance rotating
  surveys publish, for any method that drew its master, and its replicate
  weights follow the same design. `method` gives its two-phase export, and
  the generalized replicates follow that two-phase form.
* `joint_expectation()` gives joint inclusion probabilities or joint
  expected hits.
* A sample whose rows or design columns were changed after execution is
  an error at export.

## Reproducibility

* `write_design()` and `read_design()` save designs and samples as
  versioned JSON with an execution receipt, and `replay_design()`
  reproduces a sample from its frame.
* Most executions record a digest of the frame, so `summary()` and the
  diagnostics describe a sample without its frame and `validate_frame()`
  detects a frame that changed. `frame_digest = "none"` turns it off, and
  `?execute` lists the executions that record none.
* A design file writes a rotation schedule in full, one row per panel and
  occasion with its activation and visit, and records an MD5 checksum of
  it, so `read_design()` stops with an error on a schedule edited after the
  execution.

## Planning with svyplan

* `draw()` takes svyplan sample-size and allocation objects directly,
  including classic and joint allocations at any number of stages,
  multi-domain and certainty-aware plans, and allocations over strata
  crossed from several variables.
* `design_effect()`, `effective_n()` and `varcomp()` measure an executed
  sample for the next round of planning. `varcomp()` describes a mean or a
  proportion by default, and a total with `estimator = "expansion"`.

## Indirect sampling and multiple frames

* `share_weights()` applies the generalized weight share method to reach a
  linked population.
* `stack_frames()` combines samples from overlapping frames for
  multiple-frame estimation. The inclusion probability or expected hits of a
  unit in each frame are declared with `declared_overlaps()` or resolved from
  the registers with `exante_overlaps()`, for frames drawn with or without
  replacement. Its replicate export offers the pseudo-maximum-likelihood
  estimator for two frames of known sizes, recomputed in every replicate.

## Datasets

* `bfa_eas`, 44,570 enumeration areas from Burkina Faso, with companion
  variance and cost tables.
* `zwe_eas`, 107,250 enumeration areas from Zimbabwe.
* `ken_enterprises`, 17,004 synthetic establishments from Kenya.

## Documentation

Four vignettes: get started, analysis with survey and srvyr, saving and
replaying designs, and design semantics. The book
[Survey Sampling Design with R](https://www.stats4d.com/sampling-design-r-book/)
covers planning, coordination, rotating panels and validation in depth.
