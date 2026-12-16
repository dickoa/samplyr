## Two-phase variance forms

#' The two-phase form from a phase-1 form and the phase-2 selection
#'
#' Sigma = Sigma_1|s2 (.) C + Sigma_2|s1, with C_kl = q_k q_l / q_kl
#' (Sarndal, Swensson and Wretman 1992, sec. 9.3). With a Poisson or
#' Bernoulli phase 2 it is the phase-1 form restricted to the phase-2 rows,
#' plus diag((1 - q_k) (1 - d_k)), d_k the phase-1 diagonal, PSD while
#' d_k <= 1. Otherwise the form is PSD only over the components the
#' phase-1 blocks and the phase-2 pools connect, so each component is one
#' block: diagonal plus low rank for SRSWOR, dense for a joint matrix q_kl.
#' A census pool (q = 1) adds no second-phase variance.
#'
#' A phase-2 unit can contain complete blocks of a phase-1 term, as a panel
#' of primary units contains the later stages of each. Two rows of such a
#' block are selected together, so C is q there and the block enters scaled
#' by the q of its unit. A phase-2 unit that splits the blocks of a term is
#' rejected.
#' @param form1 The phase-1 form over the phase-1 rows.
#' @param link The phase-1 row of each phase-2 row.
#' @param unit2 The phase-2 unit of each phase-2 row, 1 to the number of units.
#' @param pool2,q The pool and the phase-2 inclusion probability of each
#'   phase-2 unit.
#' @param kind "poisson", "srswor" or "joint".
#' @param q_joint For "joint", a list over pools of the units' joint
#'   probabilities, in the order of the pool's units.
#' @param unit1 The phase-2 sampling unit of every phase-1 row, or NULL
#'   when it is not known. A phase-1 term whose units are those units, one
#'   to one, and whose kernels vanish on constants uses the pair form.
#' @param twophase "syg" for the pair form where a term qualifies, "ht"
#'   for the Horvitz-Thompson type diagonal everywhere.
#' @param pool1 The phase-2 pool of every phase-1 row, coded as `pool2`,
#'   NA outside every pool, or NULL when it is not known. Without it the
#'   form has no nested construction.
#' @param conditional_psd What to do when the conditional part of the
#'   nested construction is indefinite: "no_projection" returns the form
#'   without the construction, "projection" sets its negative directions to
#'   zero, so the covariance of the construction is then at or above the
#'   form.
#'
#' The pair form (Hidiroglou, Rao and Haziza 2009, eq. 12) writes a phase-1
#' term on pairs,
#' sum_{k<l} w_kl (z_k - z_l)^2 with w_kl = -Sigma_1,kl, and divides each
#' pair of the phase-2 sample by q_kl. It has the off-diagonal entries of
#' the form above and the diagonal q_k^2 sum_{l != k} w_kl / q_kl, in
#' place of q_k Sigma_1,kk. Both are unbiased given phase 1.
#' @return The form, with the attribute `twophase_terms`, the count of the
#'   phase-1 terms using each diagonal.
#' @noRd
variance_twophase_form <- function(
  form1,
  link,
  unit2,
  pool2,
  q,
  kind,
  q_joint = NULL,
  psd = "no_projection",
  max_block = 2000,
  unit1 = NULL,
  twophase = "syg",
  pool1 = NULL,
  conditional_psd = "no_projection",
  conditional_terms = list(),
  call = rlang::caller_env()
) {
  n_rows <- length(link)
  n_units <- length(q)
  # The phase-1 unit of each phase-2 unit, per term, as (k, j) pairs. A
  # phase-2 unit containing several units of a term is not covered here.
  fine <- logical(length(form1$terms))
  term_units <- lapply(seq_along(form1$terms), function(t) {
    term <- form1$terms[[t]]
    j <- term$unit[link]
    pairs <- unique(data.frame(k = unit2, j = j)[!is.na(j), , drop = FALSE])
    if (anyDuplicated(pairs$k)) {
      block <- variance_term_locator(term)$block[pairs$j]
      if (all(tapply(pairs$k, block, function(k) length(unique(k))) == 1L)) {
        fine[t] <<- TRUE
        return(pairs)
      }
      abort_samplyr(
        c(
          "A second-phase unit spans several first-phase units.",
          "i" = "Two-phase replicates require each second-phase unit to lie
                 inside one unit of a first-phase stage, or to contain whole
                 units of it, such as second-phase elements of first-phase
                 clusters."
        ),
        class = "samplyr_error_genrep_unsupported",
        call = call
      )
    }
    pairs[order(pairs$k, pairs$j), , drop = FALSE]
  })
  # The blocks of a term contained in phase-2 units, each scaled by its q.
  within <- lapply(which(fine), function(t) {
    term <- form1$terms[[t]]
    pairs <- term_units[[t]]
    owner <- rep(NA_integer_, length(term$blocks))
    owner[variance_term_locator(term)$block[pairs$j]] <- pairs$k
    blocks <- lapply(seq_along(term$blocks), function(b) {
      if (is.na(owner[b])) {
        term$blocks[[b]]
      } else {
        variance_block_scale(term$blocks[[b]], q[owner[b]])
      }
    })
    variance_term(
      term$unit[link],
      blocks,
      term$members,
      n_units = term$n_units,
      call = call
    )
  })
  form1$terms <- form1$terms[!fine]
  term_units <- term_units[!fine]
  paired <- if (identical(twophase, "syg") && !identical(kind, "poisson")) {
    vapply(form1$terms, variance_term_takes_pairs, logical(1), unit1 = unit1)
  } else {
    rep(FALSE, length(form1$terms))
  }
  # A term whose units contain several phase-2 units, or none as an empty
  # parent does, uses the generalized pair form: pairs plus row sums.
  held <- lapply(form1$terms, variance_term_units_held, unit1 = unit1)
  generalized <- identical(twophase, "syg") &
    !identical(kind, "poisson") &
    !paired &
    vapply(held, function(m) any(m > 1L) || (any(m == 0L) && any(m > 0L)), NA)
  row_sums <- lapply(seq_along(form1$terms), function(t) {
    if (generalized[t]) variance_term_row_sums(form1$terms[[t]], held[[t]])
  })
  paired <- paired | generalized
  counted <- c(syg = sum(paired), ht = sum(!paired))
  restricted <- lapply(form1$terms, function(term) {
    variance_term(
      term$unit[link],
      term$blocks,
      term$members,
      n_units = term$n_units,
      call = call
    )
  })
  locate <- lapply(form1$terms, variance_term_locator)
  diag1 <- variance_twophase_diag(form1, term_units, locate, n_units)

  if (identical(kind, "poisson")) {
    a <- (1 - q) * (1 - diag1)
    if (all(a >= -100 * .Machine$double.eps)) {
      form <- variance_twophase_poisson(
        c(restricted, within),
        unit2,
        q,
        pmax(a, 0),
        n_rows,
        call
      )
      # The phase-1 terms come first and unchanged, so the factors are the
      # phase-1 factors of the rows plus an independent part.
      attr(form, "phase1_aligned") <- !any(fine)
      attr(form, "twophase_terms") <- counted
      if (!any(fine)) {
        # The same parts as a nested construction, for a two-phase RWYB.
        attr(form, "poisson_nested") <- list(
          form1 = form1,
          phase1_row = link[match(seq_len(n_units), unit2)],
          unit = unit2,
          pools = list(),
          rows1 = list(),
          conditional = variance_form(
            form$terms[length(form$terms)],
            n_rows,
            call = call
          ),
          projected = FALSE
        )
      }
      return(form)
    }
    # A phase-1 diagonal above one, possible under Sen-Yates-Grundy, excludes
    # the diagonal shortcut, so each phase-1 component is checked in full.
    component <- variance_twophase_components(
      term_units,
      locate,
      seq_len(n_units)
    )
    blocks <- lapply(unique(component), function(c) {
      k <- which(component == c)
      if (length(k) > max_block) {
        abort_samplyr(
          c(
            "The two-phase form of phase 2, component {c}, has {length(k)}
             units, more than the {.field max_block} of {max_block} for a dense
             matrix.",
            "i" = "Raise {.field max_block} in {.arg variance_options}."
          ),
          class = "samplyr_error_variance_block_too_large",
          call = call
        )
      }
      low <- variance_twophase_pool_lowrank(form1, term_units, locate, k)
      variance_block_dense_matrix(
        diag(low$d + a[k], length(k)) + low$u %*% low$w %*% t(low$u),
        paste0("phase 2, component ", c),
        psd = psd,
        call = call
      )
    })
    members <- lapply(unique(component), function(c) which(component == c))
    term <- variance_term(
      unit2,
      blocks,
      members,
      n_units = n_units,
      call = call
    )
    form <- variance_form(c(list(term), within), n_rows, call = call)
    attr(form, "twophase_terms") <- counted
    return(form)
  }
  # Phase 1 couples units of a block and phase 2 those of a pool, so each
  # connected component is built as one PSD block.
  component <- variance_twophase_components(term_units, locate, pool2)
  blocks <- list()
  members <- list()
  conditional <- list()
  for (c in unique(component)) {
    k <- which(component == c)
    where <- paste0("phase 2, component ", c)
    blocks[[length(blocks) + 1L]] <- if (identical(kind, "srswor")) {
      built <- variance_twophase_srs_component(
        form1,
        term_units,
        locate,
        k,
        pool2[k],
        q[k],
        diag1[k],
        where,
        psd,
        max_block,
        call,
        paired = paired,
        row_sums = row_sums
      )
      conditional <- c(conditional, list(built$conditional))
      built$block
    } else {
      variance_twophase_joint_component(
        form1,
        term_units,
        locate,
        k,
        pool2[k],
        q[k],
        q_joint,
        pool2,
        where,
        psd,
        max_block,
        call,
        paired = paired,
        with_syg = !identical(kind, "separate"),
        row_sums = row_sums
      )
    }
    members[[length(members) + 1L]] <- k
  }
  term <- variance_term(unit2, blocks, members, n_units = n_units, call = call)
  form <- variance_form(
    c(list(term), within, conditional_terms),
    n_rows,
    call = call
  )
  attr(form, "twophase_terms") <- counted
  # Phase-1 factors of phase-2 rows, recentered on each stratum's phase-1 mean,
  # plus an independent conditional part.
  first <- match(seq_len(n_units), unit2)
  pools <- lapply(
    split(seq_len(n_units), pool2)[
      !vapply(
        split(q, pool2),
        function(v) {
          is_certainty_probability(v[1L])
        },
        logical(1)
      )
    ],
    as.integer
  )
  rows1 <- if (identical(kind, "srswor") && !any(fine)) {
    variance_twophase_pool_rows(form1, pools, pool1, unit1, q, max_block)
  }
  if (!is_null(rows1)) {
    moving <- !vapply(rows1, is_null, logical(1))
    # With fixed phase-1 counts, each component keeps its own block when all
    # are semidefinite. Otherwise the part is built dense over the units.
    by_component <- !any(moving) &&
      !any(vapply(conditional, is_null, logical(1)))
    built <- if (by_component) {
      list(
        form = variance_form(
          list(variance_term(
            unit2,
            conditional,
            members,
            n_units = n_units,
            call = call
          )),
          n_rows,
          call = call
        ),
        projected = FALSE
      )
    } else if (any(moving) || identical(conditional_psd, "projection")) {
      variance_twophase_moving_conditional(
        form1,
        term,
        link[first],
        pools,
        rows1,
        unit2,
        n_rows,
        max_block,
        conditional_psd,
        call
      )
    }
    if (!is_null(built)) {
      attr(form, "nested") <- list(
        form1 = form1,
        phase1_row = link[first],
        unit = unit2,
        pools = pools,
        rows1 = rows1,
        conditional = built$form,
        projected = built$projected
      )
    }
  }
  form
}

#' The phase-1 rows behind each phase-2 stratum whose phase-1 count varies
#'
#' One row per phase-1 unit of the stratum. A stratum whose indicator has
#' no variance under the phase-1 form, as for a phase-1 stratum, gets NULL:
#' the mean of the phase-1 factors over its units is zero.
#' @return A list along `pools`, or NULL when the strata cannot be read on
#'   the phase-1 rows, contain an empty parent, or do not contain the units
#'   that the phase-2 fractions imply.
#' @noRd
variance_twophase_pool_rows <- function(
  form1,
  pools,
  pool1,
  unit1,
  q,
  max_block
) {
  if (
    is_null(pool1) ||
      is_null(unit1) ||
      length(pool1) != form1$n_rows ||
      length(unit1) != form1$n_rows
  ) {
    return(NULL)
  }
  out <- vector("list", length(pools))
  for (h in seq_along(pools)) {
    rows <- which(as.character(pool1) == names(pools)[h])
    if (anyNA(unit1[rows])) {
      return(NULL)
    }
    rows <- rows[!duplicated(unit1[rows])]
    if (length(rows) != round(length(pools[[h]]) / q[pools[[h]][1L]])) {
      return(NULL)
    }
    indicator <- numeric(form1$n_rows)
    indicator[rows] <- 1
    if (variance_form_quad(form1, indicator)[1L, 1L] > 1e-9 * length(rows)) {
      out[[h]] <- rows
    }
  }
  out
}

#' The conditional part when the phase-1 count of a phase-2 stratum varies
#'
#' The two-phase block over the phase-2 units minus M Sigma_1 M', with M
#' the restriction to the phase-2 units, the centering within each stratum
#' and, for the strata of `rows1`, the mean over the phase-1 units of the
#' stratum. Dense, so limited to `max_block`.
#' @param psd "no_projection" for no part when the difference is indefinite,
#'   "projection" for its nearest semidefinite matrix, with a warning.
#' @return A list with the `form` and whether it was `projected`, or NULL
#'   when the difference is indefinite and not projected, or too large.
#' @noRd
variance_twophase_moving_conditional <- function(
  form1,
  term,
  phase1_row,
  pools,
  rows1,
  unit2,
  n_rows,
  max_block,
  psd,
  call
) {
  rank1 <- sum(variance_form_ranks(form1))
  n_units <- term$n_units
  if (max(n_units, form1$n_rows, rank1) > max_block) {
    return(NULL)
  }
  factor1 <- variance_form_perturb(form1, diag(rank1))
  mapped <- factor1[phase1_row, , drop = FALSE]
  for (h in seq_along(pools)) {
    k <- pools[[h]]
    shift <- colMeans(mapped[k, , drop = FALSE])
    if (!is_null(rows1[[h]])) {
      shift <- shift - colMeans(factor1[rows1[[h]], , drop = FALSE])
    }
    mapped[k, ] <- mapped[k, , drop = FALSE] - rep(shift, each = length(k))
  }
  sigma <- matrix(0, n_units, n_units)
  for (b in seq_along(term$blocks)) {
    m <- term$members[[b]]
    sigma[m, m] <- variance_block_dense(term$blocks[[b]])
  }
  block <- tryCatch(
    variance_block_dense_matrix(
      sigma - tcrossprod(mapped),
      "the second phase's part of the factors matched with the first phase",
      psd = psd,
      call = call
    ),
    samplyr_error_variance_indefinite = function(e) NULL
  )
  if (is_null(block)) {
    return(NULL)
  }
  list(
    form = variance_form(
      list(variance_term(
        unit2,
        list(block),
        list(seq_len(n_units)),
        n_units = n_units,
        call = call
      )),
      n_rows,
      call = call
    ),
    projected = !is_null(block$projection)
  )
}

#' Whether a phase-1 term can be written on pairs of phase-2 units
#'
#' Its kernels must vanish on constants, so that each diagonal entry is the
#' sum of the unit's pair weights over the phase-1 sample, and the units
#' phase 2 samples must be the term's units, one to one over the phase-1
#' rows. A stage-1 term over clusters of several phase-2 units fails the
#' second: its form on those units does not vanish on constants.
#' @noRd
variance_term_takes_pairs <- function(term, unit1) {
  inside <- !is.na(term$unit)
  if (
    is_null(unit1) ||
      length(unit1) != length(term$unit) ||
      !any(inside) ||
      anyNA(unit1[inside])
  ) {
    return(FALSE)
  }
  pairs <- unique(data.frame(a = term$unit[inside], b = unit1[inside]))
  if (anyDuplicated(pairs$a) || anyDuplicated(pairs$b)) {
    return(FALSE)
  }
  all(vapply(
    term$blocks,
    function(block) {
      n <- variance_block_size(block)
      on_ones <- drop(variance_block_quad(block, matrix(1, n, 1L)))
      scale <- sum(abs(variance_block_entries(
        block,
        seq_len(n),
        diagonal = TRUE
      )))
      abs(on_ones) <= 1e-8 * max(scale, .Machine$double.eps)
    },
    logical(1)
  ))
}

#' The diagonal of the pair form minus the Horvitz-Thompson type one, over
#' a component, summed over the terms that use pairs
#'
#' For a term Sigma_t over the component's units, and r = 1 / q,
#'   q_k^2 sum_{l != k} w_kl / q_kl - q_k Sigma_t,kk
#' with 1 / q_kl = `pair(k, l)`, given as a function applying
#' sum_l Sigma_t,kl x_kl for the off-diagonal weights it requires.
#' @param weight A function of the term's dense-free parts returning
#'   sum_{l != k} Sigma_t,kl / q_kl for every unit k.
#' @param row_sums Per term, NULL or the term's row sums over phase 1 by term
#'   unit; a term with row sums r uses the generalized pair form, whose
#'   diagonal adds q_k r_k.
#' @noRd
variance_twophase_pair_shift <- function(
  form1,
  term_units,
  locate,
  k,
  q,
  paired,
  weight,
  row_sums = list()
) {
  shift <- numeric(length(k))
  for (t in which(paired)) {
    parts <- variance_twophase_term_parts(
      form1$terms[[t]],
      term_units[[t]],
      locate[[t]],
      k
    )
    own <- parts$d
    for (p in seq_along(parts$u)) {
      own <- own + rowSums((parts$u[[p]] %*% parts$w[[p]]) * parts$u[[p]])
    }
    apply_term <- function(x) {
      out <- parts$d * x
      for (p in seq_along(parts$u)) {
        out <- out +
          drop(
            parts$u[[p]] %*%
              (parts$w[[p]] %*% crossprod(parts$u[[p]], x))
          )
      }
      out
    }
    shift <- shift - q^2 * weight(apply_term, own) - q * own
    r <- if (t <= length(row_sums)) row_sums[[t]]
    if (!is_null(r)) {
      pairs <- term_units[[t]]
      j <- pairs$j[match(k, pairs$k)]
      shift <- shift + q * ifelse(is.na(j), 0, r[j])
    }
  }
  shift
}

#' The number of phase-2 units that each unit of a phase-1 term contains,
#' read on the phase-1 rows, or zeros when the phase-2 unit of the rows is
#' unknown
#' @noRd
variance_term_units_held <- function(term, unit1) {
  if (is_null(unit1) || length(unit1) != length(term$unit)) {
    return(integer(term$n_units))
  }
  keep <- !is.na(term$unit) & !is.na(unit1)
  pairs <- unique(data.frame(j = term$unit[keep], k = unit1[keep]))
  tabulate(pairs$j, term$n_units)
}

#' A term's row sums over phase 1, by term unit
#'
#' With M_j the number of phase-2 units in term unit j, and M the vector of
#' the M_j, the row sums of the term written on the phase-2 units are B M
#' for each block B. A block that vanishes on constants
#' over units of equal M has none.
#' @noRd
variance_term_row_sums <- function(term, counts) {
  out <- numeric(term$n_units)
  for (b in seq_along(term$blocks)) {
    block <- term$blocks[[b]]
    at <- term$members[[b]]
    m <- counts[at]
    n <- length(at)
    on_ones <- drop(variance_block_quad(block, matrix(1, n, 1L)))
    if (all(m == m[1L]) && abs(on_ones) <= 1e-12 * max(1, abs(m[1L]))) {
      next
    }
    out[at] <- drop(variance_block_dense(block) %*% m)
  }
  out
}

#' A Poisson or Bernoulli phase 2: the phase-1 terms restricted to phase 2,
#' and diag((1 - q_k) (1 - d_k)), nonnegative here
#' @noRd
variance_twophase_poisson <- function(restricted, unit2, q, a, n_rows, call) {
  phase2 <- variance_term(
    unit2,
    list(variance_block_diagonal(a)),
    list(seq_along(q)),
    n_units = length(q),
    call = call
  )
  variance_form(c(restricted, list(phase2)), n_rows, call = call)
}

#' Components of the phase-2 units linked by a phase-1 block or a pool
#' @noRd
variance_twophase_components <- function(term_units, locate, pool2) {
  n <- length(pool2)
  parent <- seq_len(n)
  find <- function(x) {
    while (parent[x] != x) {
      parent[x] <<- parent[parent[x]]
      x <- parent[x]
    }
    x
  }
  join <- function(group) {
    group <- unique(group[!is.na(group)])
    if (length(group) < 2L) {
      return(invisible(NULL))
    }
    root <- find(group[1L])
    for (g in group[-1L]) {
      r <- find(g)
      if (r != root) parent[r] <<- root
    }
  }
  for (k in split(seq_len(n), pool2)) {
    join(k)
  }
  for (t in seq_along(term_units)) {
    pairs <- term_units[[t]]
    for (k in split(pairs$k, locate[[t]]$block[pairs$j])) {
      join(k)
    }
  }
  roots <- vapply(seq_len(n), find, integer(1))
  match(roots, unique(roots))
}

#' For each term unit, its block and its place among the block's members
#' @noRd
variance_term_locator <- function(term) {
  block <- integer(term$n_units)
  place <- integer(term$n_units)
  for (b in seq_along(term$members)) {
    block[term$members[[b]]] <- b
    place[term$members[[b]]] <- seq_along(term$members[[b]])
  }
  list(block = block, place = place)
}

#' The phase-1 form's diagonal at each phase-2 unit
#' @noRd
variance_twophase_diag <- function(form1, term_units, locate, n_units) {
  out <- numeric(n_units)
  for (t in seq_along(form1$terms)) {
    parts <- variance_twophase_term_parts(
      form1$terms[[t]],
      term_units[[t]],
      locate[[t]],
      seq_len(n_units)
    )
    out <- out + parts$d
    for (p in seq_along(parts$u)) {
      out <- out + rowSums((parts$u[[p]] %*% parts$w[[p]]) * parts$u[[p]])
    }
  }
  out
}

#' One term's part of the phase-1 form over the phase-2 units `k`, as a
#' diagonal and a list of low-rank pieces (u, w)
#'
#' Within a block, phase-2 units that are each one distinct phase-1 unit
#' enter a diagonal block's diagonal, a projector's rank-one piece or a
#' centered diagonal's rank-two piece. Otherwise they enter through the
#' incidence of their phase-1 units and the block's submatrix over those.
#' @noRd
variance_twophase_term_parts <- function(term, pairs, locate, k) {
  m <- length(k)
  d <- numeric(m)
  us <- list()
  ws <- list()
  local <- match(pairs$k, k)
  pairs <- pairs[!is.na(local), , drop = FALSE]
  local <- local[!is.na(local)]
  if (nrow(pairs) == 0L) {
    return(list(d = d, u = us, w = ws))
  }
  block_of <- locate$block[pairs$j]
  for (b in unique(block_of)) {
    in_b <- which(block_of == b)
    block <- term$blocks[[b]]
    places <- locate$place[pairs$j[in_b]]
    rows <- local[in_b]
    distinct <- unique(places)
    one_to_one <- !anyDuplicated(places) && !anyDuplicated(rows)
    if (one_to_one && identical(block$kind, "diagonal")) {
      d[rows] <- d[rows] + block$a[places]
      next
    }
    if (one_to_one && identical(block$kind, "projector")) {
      d[rows] <- d[rows] + block$a[places]
      col <- numeric(m)
      col[rows] <- (sqrt(block$a) * block$v)[places]
      us[[length(us) + 1L]] <- matrix(col, m, 1)
      ws[[length(ws) + 1L]] <- matrix(-1, 1, 1)
      next
    }
    if (one_to_one && identical(block$kind, "centered_diagonal")) {
      n <- length(block$a)
      d[rows] <- d[rows] + block$a[places]
      cols <- matrix(0, m, 2)
      cols[rows, 1] <- block$a[places]
      cols[rows, 2] <- 1
      us[[length(us) + 1L]] <- cols
      ws[[length(ws) + 1L]] <- matrix(
        c(0, -1 / n, -1 / n, sum(block$a) / n^2),
        2,
        2
      )
      next
    }
    g <- matrix(0, m, length(distinct))
    g[cbind(rows, match(places, distinct))] <- 1
    us[[length(us) + 1L]] <- g
    ws[[length(ws) + 1L]] <- variance_block_entries(block, distinct)
  }
  list(d = d, u = us, w = ws)
}

#' Entries of a block, from its own structure, never its dense form
#'
#' The diagonal at the places `i` when `diagonal`, otherwise the submatrix
#' over the places `i` (rows) and `j` (columns).
#' @noRd
variance_block_entries <- function(block, i, j = i, diagonal = FALSE) {
  same <- if (!diagonal) outer(i, j, "==")
  switch(
    block$kind,
    diagonal = if (diagonal) block$a[i] else same * block$a[i],
    projector = {
      w <- sqrt(block$a) * block$v
      if (diagonal) {
        block$a[i] - w[i]^2
      } else {
        same * block$a[i] - outer(w[i], w[j])
      }
    },
    centered_diagonal = {
      n <- length(block$a)
      a <- block$a
      if (diagonal) {
        a[i] - 2 * a[i] / n + sum(a) / n^2
      } else {
        same * a[i] - outer(a[i], a[j], "+") / n + sum(a) / n^2
      }
    },
    difference = {
      p1 <- block$pairs[, 1]
      p2 <- block$pairs[, 2]
      degree <- numeric(block$n)
      sums <- rowsum(c(block$c, block$c), c(p1, p2))
      degree[as.integer(rownames(sums))] <- sums
      if (diagonal) {
        degree[i]
      } else {
        out <- same * degree[i]
        for (p in seq_along(block$c)) {
          out[i == p1[p], j == p2[p]] <- out[i == p1[p], j == p2[p]] -
            block$c[p]
          out[i == p2[p], j == p1[p]] <- out[i == p2[p], j == p1[p]] -
            block$c[p]
        }
        out
      }
    },
    rows = {
      l <- variance_rows_matrix(block) * sqrt(block$c)
      if (diagonal) {
        colSums(l[, i, drop = FALSE]^2)
      } else {
        crossprod(l[, i, drop = FALSE], l[, j, drop = FALSE])
      }
    },
    dense = {
      f <- block$factor
      if (diagonal) {
        rowSums(f[i, , drop = FALSE]^2)
      } else {
        f[i, , drop = FALSE] %*% t(f[j, , drop = FALSE])
      }
    },
    raw = if (diagonal) {
      block$matrix[cbind(i, i)]
    } else {
      block$matrix[i, j, drop = FALSE]
    },
    lowrank = {
      ui <- block$u[i, , drop = FALSE]
      if (diagonal) {
        block$d[i] + rowSums((ui %*% block$w) * ui)
      } else {
        same * block$d[i] + ui %*% block$w %*% t(block$u[j, , drop = FALSE])
      }
    }
  )
}

#' The phase-1 form over the phase-2 units `k` as D + U W U'
#' @noRd
variance_twophase_pool_lowrank <- function(form1, term_units, locate, k) {
  m <- length(k)
  d <- numeric(m)
  us <- list(matrix(0, m, 0))
  ws <- list()
  for (t in seq_along(form1$terms)) {
    parts <- variance_twophase_term_parts(
      form1$terms[[t]],
      term_units[[t]],
      locate[[t]],
      k
    )
    d <- d + parts$d
    us <- c(us, parts$u)
    ws <- c(ws, parts$w)
  }
  list(d = d, u = do.call(cbind, us), w = variance_blockdiag(ws))
}

#' @noRd
variance_blockdiag <- function(ws) {
  sizes <- vapply(ws, nrow, integer(1))
  out <- matrix(0, sum(sizes), sum(sizes))
  at <- 0L
  for (i in seq_along(ws)) {
    idx <- at + seq_len(sizes[i])
    out[idx, idx] <- ws[[i]]
    at <- at + sizes[i]
  }
  out
}

#' The block of an SRSWOR phase-2 component, diagonal plus low rank
#'
#' Sigma_1|c (.) C + Sigma_2|c over the component's units, with, per pool h,
#' C_h = delta_h J_h + (q_h - delta_h) I_h and Sigma_2|h = a_2 (I - J/m).
#' The phase-1 part keeps its columns, and each pool adds a copy of the
#' columns it touches scaled by delta_h - 1, and one column of ones.
#'
#' The conditional block is that form minus M Sigma_1|c M', with M the
#' centering within each pool that is not a census. A phase-2 stratum of
#' fixed size estimates its phase-1 count without error, which the phase-1
#' factors restricted to the phase-2 rows do not reproduce and the centered
#' ones do. When the difference is positive semidefinite, phase-2 factors
#' built as the centered phase-1 factors plus an independent part with this
#' block have the covariance of the form, and stay aligned with phase 1.
#' @return A list with the `block` and the `conditional` block, NULL when
#'   the difference is indefinite.
#' @noRd
variance_twophase_srs_component <- function(
  form1,
  term_units,
  locate,
  k,
  pool,
  q,
  d1,
  where,
  psd,
  max_block,
  call,
  paired = logical(0),
  row_sums = list()
) {
  m <- length(k)
  low <- variance_twophase_pool_lowrank(form1, term_units, locate, k)
  d <- low$d
  if (any(paired)) {
    # 1 / q_kl is 1 / (q_k q_l), times delta_h within a pool that is not a
    # census, so the sum over l != k is two products with the term.
    delta <- rep(1, m)
    for (h in unique(pool)) {
      at <- which(pool == h)
      q_h <- q[at[1L]]
      if (!is_certainty_probability(q_h) && length(at) > 1L) {
        n_h <- round(length(at) / q_h)
        delta[at] <- length(at) * (n_h - 1) / (n_h * (length(at) - 1))
      }
    }
    shift <- variance_twophase_pair_shift(
      form1,
      term_units,
      locate,
      k,
      q,
      paired,
      row_sums = row_sums,
      function(apply_term, own) {
        r <- 1 / q
        out <- r * (apply_term(r) - own * r)
        for (h in unique(pool)) {
          at <- which(pool == h)
          if (delta[at[1L]] == 1) {
            next
          }
          in_h <- numeric(m)
          in_h[at] <- r[at]
          out[at] <- out[at] +
            (delta[at[1L]] - 1) *
              r[at] *
              (apply_term(in_h)[at] - own[at] * r[at])
        }
        out
      }
    )
    d <- d + shift
  }
  us <- list(low$u)
  ws <- list(low$w)
  for (h in unique(pool)) {
    at <- which(pool == h)
    m_h <- length(at)
    q_h <- q[at[1L]]
    if (is_certainty_probability(q_h)) {
      next
    }
    if (m_h < 2L) {
      abort_samplyr(
        c(
          "A second-phase stratum has one sampled unit that was not selected
           with certainty.",
          "i" = "Its variance cannot be estimated from one unit. Collapse
                 the strata before sampling."
        ),
        class = "samplyr_error_variance_singleton",
        call = call
      )
    }
    n_h <- round(m_h / q_h)
    delta <- m_h * (n_h - 1) / (n_h * (m_h - 1))
    a2 <- (1 - q_h) * m_h / (m_h - 1)
    d[at] <- d[at] + (delta - 1) * low$d[at] + (q_h - delta) * d1[at] + a2
    if (ncol(low$u) > 0L) {
      u_h <- low$u
      u_h[-at, ] <- 0
      keep <- colSums(abs(u_h)) > 0
      if (any(keep)) {
        us[[length(us) + 1L]] <- u_h[, keep, drop = FALSE]
        ws[[length(ws) + 1L]] <- (delta - 1) * low$w[keep, keep, drop = FALSE]
      }
    }
    ones <- numeric(m)
    ones[at] <- 1
    us[[length(us) + 1L]] <- matrix(ones, m, 1)
    ws[[length(ws) + 1L]] <- matrix(-a2 / m_h, 1, 1)
  }
  u <- do.call(cbind, us)
  if (ncol(u) > max_block) {
    abort_samplyr(
      c(
        "The two-phase form of {where} requires a low-rank part of {ncol(u)}
         columns, more than {.field max_block} ({max_block}).",
        "i" = "Raise {.field max_block} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_block_too_large",
      call = call
    )
  }
  block <- variance_block_lowrank(
    d,
    u,
    variance_blockdiag(ws),
    where,
    psd = psd,
    max_dense = max_block,
    call = call
  )
  # M Sigma_1 M' = (M D M') + (M U) W (M U)', and M D M' is D plus a part of
  # rank two per centered pool.
  mu <- low$u
  cd <- list()
  cw <- list()
  for (h in unique(pool)) {
    at <- which(pool == h)
    if (is_certainty_probability(q[at[1L]])) {
      next
    }
    m_h <- length(at)
    if (ncol(mu) > 0L) {
      mu[at, ] <- mu[at, , drop = FALSE] -
        rep(colMeans(low$u[at, , drop = FALSE]), each = m_h)
    }
    cols <- matrix(0, m, 2L)
    cols[at, 1L] <- low$d[at]
    cols[at, 2L] <- 1
    cd[[length(cd) + 1L]] <- cols
    cw[[length(cw) + 1L]] <- matrix(
      c(0, -1 / m_h, -1 / m_h, sum(low$d[at]) / m_h^2),
      2L
    )
  }
  conditional <- tryCatch(
    variance_block_lowrank(
      d - low$d,
      do.call(cbind, c(list(u, mu), cd)),
      variance_blockdiag(c(
        list(variance_blockdiag(ws), -low$w),
        lapply(cw, function(w) -w)
      )),
      paste0(where, ", conditional part"),
      psd = "no_projection",
      max_dense = max_block,
      call = call
    ),
    samplyr_error_variance_indefinite = function(e) NULL,
    samplyr_error_variance_block_too_large = function(e) NULL
  )
  list(block = block, conditional = conditional)
}

#' A PPS phase-2 component's block, dense, from the pools' joint
#' probabilities: Sigma_1|c (.) C plus Sen-Yates-Grundy within each pool
#'
#' With `with_syg = FALSE` the block is the phase-1 part alone, for a second
#' phase whose conditional part is given separately.
#' @noRd
variance_twophase_joint_component <- function(
  form1,
  term_units,
  locate,
  k,
  pool,
  q,
  q_joint,
  pool2,
  where,
  psd,
  max_block,
  call,
  paired = logical(0),
  with_syg = TRUE,
  row_sums = list()
) {
  m <- length(k)
  if (m > max_block) {
    abort_samplyr(
      c(
        "The two-phase form of {where} has {m} units, more than the {.field
         max_block} of {max_block} for a dense matrix.",
        "i" = "Raise {.field max_block} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_block_too_large",
      call = call
    )
  }
  low <- variance_twophase_pool_lowrank(form1, term_units, locate, k)
  sigma1 <- diag(low$d, m) + low$u %*% low$w %*% t(low$u)
  cmat <- matrix(1, m, m)
  syg <- matrix(0, m, m)
  pools <- unique(pool2)
  for (h in unique(pool)) {
    at <- which(pool == h)
    qj <- q_joint[[match(h, pools)]]
    qh <- q[at]
    cmat[at, at] <- tcrossprod(qh) / qj
    if (with_syg) {
      w2 <- (tcrossprod(qh) - qj) / qj
      diag(w2) <- 0
      syg[at, at] <- diag(rowSums(w2), length(at)) - w2
    }
  }
  out <- sigma1 * cmat + syg
  if (any(paired)) {
    # 1 / q_kl = C_kl / (q_k q_l) off the diagonal.
    inverse_joint <- cmat / tcrossprod(q)
    diag(inverse_joint) <- 0
    shift <- variance_twophase_pair_shift(
      form1,
      term_units,
      locate,
      k,
      q,
      paired,
      row_sums = row_sums,
      function(apply_term, own) {
        vapply(
          seq_len(m),
          function(i) {
            pick <- numeric(m)
            pick[i] <- 1
            sum(apply_term(pick) * inverse_joint[i, ])
          },
          0
        )
      }
    )
    diag(out) <- diag(out) + shift
  }
  variance_block_dense_matrix(out, where, psd = psd, call = call)
}

## From a two-phase sample

#' The two-phase form of an executed two-phase sample
#'
#' Phase 1 is read as a separate sample (`build_variance_input()`), and
#' phase 2, one stage drawn from the phase-1 rows, through its stage weights,
#' which are the phase-2 inclusion probabilities given phase 1.
#' @param pps_joint,frame Passed to `build_variance_input()` for phase 1.
#' @return A list with the `form`, the phase-2 `rows` and their `weight`.
#' @noRd
build_twophase_variance_form <- function(
  x,
  psd = "no_projection",
  systematic = "approximate",
  max_block = 2000,
  balanced = "approximate",
  neighbors = 3L,
  pps_brewer = "auto",
  pps_joint = TRUE,
  frame = NULL,
  twophase = "syg",
  conditional_psd = "no_projection",
  call = rlang::caller_env()
) {
  refuse <- function(why) {
    abort_samplyr(
      c(
        "Generalized replicates cannot represent this two-phase sample.",
        "x" = why
      ),
      class = "samplyr_error_genrep_unsupported",
      call = call
    )
  }
  phase1 <- get_prev_phase(x)$sample
  input1 <- build_variance_input(
    phase1,
    pps_brewer = pps_brewer,
    pps_joint = pps_joint,
    frame = frame,
    call = call
  )
  if (any(vapply(input1$stages, function(s) !is_null(s$pmr), logical(1)))) {
    refuse(
      "Its first phase has a stage drawn with minimum replacement or balanced
       with replacement, for which no two-phase form is available."
    )
  }
  form1 <- build_variance_form(
    input1,
    psd = psd,
    systematic = systematic,
    balanced = balanced,
    neighbors = neighbors,
    two_phase = TRUE,
    call = call
  )
  design2 <- get_design(x)
  stages2 <- get_stages_executed(x)
  if (length(stages2) != 1L) {
    return(build_twophase_multistage_form(
      x,
      phase1,
      input1,
      form1,
      refuse,
      psd = psd,
      max_block = max_block,
      twophase = twophase,
      conditional_psd = conditional_psd,
      call = call
    ))
  }
  df2 <- as.data.frame(x)
  n1 <- nrow(as.data.frame(phase1))
  if (!phase_rows_linked(df2, ".phase1_row", n1)) {
    refuse(
      "Its second-phase rows do not identify the first-phase rows they come
       from."
    )
  }
  spec <- export_stage_spec(df2, design2, stages2, phase = 2L)
  entry <- spec$stage[[1]]
  draw <- design2$stages[[stages2]]$draw_spec
  kind <- variance_twophase_kind(draw, entry$kind)
  # A spatial or balanced phase 2 has a form separate from phase 1.
  if (is_null(kind) && twophase_separate_family(draw)) {
    kind <- "separate"
  }
  if (is_null(kind)) {
    refuse(paste0(
      "Its second phase is drawn with ",
      draw$method,
      ", for which no two-phase form is available."
    ))
  }
  units <- twophase_phase2_units(df2, entry)
  strata <- units$strata
  unit_row <- units$unit_row
  ids <- units$ids
  unit2 <- units$unit2
  pool2 <- units$pool2
  q <- units$q
  q_joint <- NULL
  conditional_terms <- list()
  if (identical(kind, "separate")) {
    # Its pairs are read as independent in the phase-1 part.
    q_joint <- lapply(unique(pool2), function(h) {
      joint <- tcrossprod(q[pool2 == h])
      diag(joint) <- q[pool2 == h]
      joint
    })
    conditional_terms <- twophase_conditional_terms(
      x,
      df2,
      balanced = balanced,
      neighbors = neighbors,
      call = call
    )
  }
  if (identical(kind, "joint")) {
    joint <- variance_stage_joint(
      x,
      df2,
      design2,
      stages2,
      1L,
      unit_row,
      entry$prob,
      call
    )
    q_joint <- lapply(unique(pool2), function(h) {
      k <- which(pool2 == h)
      idx <- joint$index[sort(ids)[k]]
      joint$matrix[idx, idx, drop = FALSE]
    })
  }
  # The unit phase 2 samples, read on every phase-1 row.
  rows1 <- input1$rows
  unit_vars <- c(entry$strata$user, design2$stages[[stages2]]$clusters$vars)
  unit1 <- if (is_null(design2$stages[[stages2]]$clusters)) {
    seq_len(nrow(rows1))
  } else if (all(unit_vars %in% names(rows1))) {
    group_ids(rows1, unit_vars)
  }
  unit1 <- twophase_mask_placeholders(unit1, input1)
  # The phase-2 stratum of every phase-1 row, coded as the phase-2 rows'.
  pool1 <- if (length(entry$strata$user) == 0L) {
    rep(1L, nrow(rows1))
  } else if (all(entry$strata$user %in% names(rows1))) {
    strata[match(
      variance_frame_key(rows1, entry$strata$user),
      variance_frame_key(df2, entry$strata$user)
    )]
  }
  # input1 contains the phase-1 rows in the order of its draw.
  link <- match(df2$.phase1_row, sample_draw_order(phase1))
  form <- variance_twophase_form(
    form1,
    link,
    unit2,
    pool2,
    q,
    kind,
    q_joint = q_joint,
    psd = psd,
    max_block = max_block,
    unit1 = unit1,
    twophase = twophase,
    pool1 = pool1,
    conditional_psd = conditional_psd,
    conditional_terms = conditional_terms,
    call = call
  )
  list(form = form, rows = df2, weight = df2$.weight, stages = input1$stages)
}

#' The two-phase form of an occasion returned by `execute(master, period = )`
#'
#' The master is phase 1. Given the frozen quotas, an occasion activates a
#' simple random sample of the assignment units of each block, so phase 2
#' is SRSWOR of those units stratified by block, with the activation
#' probability that the record contains. A block whose units are all
#' activated adds no variance.
#' @param frame Passed to `build_variance_input()` for the master.
#' @return A list with the `form`, the `rows` of the occasion among the
#'   analysis rows of the master, and their `weight`.
#' @noRd
build_occasion_variance_form <- function(
  x,
  psd = "no_projection",
  systematic = "approximate",
  max_block = 2000,
  balanced = "approximate",
  neighbors = 3L,
  minimum_replacement = "approximate",
  pps_brewer = "auto",
  frame = NULL,
  twophase = "syg",
  conditional_psd = "no_projection",
  call = rlang::caller_env()
) {
  prev <- get_prev_phase(x)
  master <- prev$sample
  check_occasion_master_identity(sample_occasion(x), master, call = call)
  input1 <- build_variance_input(
    master,
    minimum_replacement = minimum_replacement,
    pps_brewer = pps_brewer,
    frame = frame,
    call = call
  )
  form1 <- build_variance_form(
    input1,
    psd = psd,
    systematic = systematic,
    balanced = balanced,
    neighbors = neighbors,
    minimum_replacement = minimum_replacement,
    two_phase = TRUE,
    call = call
  )
  df1 <- input1$rows
  # The occasion's own columns, such as measurements joined to it.
  design1 <- prev$design %||% get_design(master)
  stages1 <- prev$stages %||% get_stages_executed(master)
  carried <- setdiff(names(x), protected_sample_cols(df1, design1, stages1))
  at <- match(df1$.sample_id, x$.sample_id)
  for (nm in carried) {
    df1[[nm]] <- as.data.frame(x)[[nm]][at]
  }
  if (is_null(sample_panel_record(x))) {
    active <- !is.na(at) | is.na(df1$.sample_id)
    unit <- seq_len(nrow(df1))
    block <- rep("1", nrow(df1))
    prob <- rep(1, nrow(df1))
    helpers <- character(0)
  } else {
    phase2 <- activation_phase2_columns(df1, x, call = call)
    cols <- phase2$cols
    active <- phase2$df[[cols$active]]
    unit <- phase2$df[[cols$unit]]
    block <- phase2$df[[cols$block]]
    prob <- phase2$df[[cols$prob]]
    helpers <- unlist(cols, use.names = FALSE)
  }
  link <- which(active)
  ids <- unique(unit[link])
  unit2 <- match(unit[link], ids)
  first <- match(seq_along(ids), unit2)
  form <- variance_twophase_form(
    form1,
    link,
    unit2,
    block[link][first],
    prob[link][first],
    "srswor",
    psd = psd,
    max_block = max_block,
    unit1 = unit,
    twophase = twophase,
    pool1 = block,
    conditional_psd = conditional_psd,
    call = call
  )
  rows <- df1[link, setdiff(names(df1), helpers), drop = FALSE]
  list(
    form = form,
    rows = rows,
    weight = input1$weight[link] / prob[link],
    stages = input1$stages
  )
}

#' The phase-2 strata, units and unit probabilities of a drawn phase 2
#'
#' One pool and one probability per unit, in the order of the units' ids,
#' as read in the two-phase form.
#' @noRd
twophase_phase2_units <- function(df2, entry) {
  strata <- if (length(entry$strata$user)) {
    group_ids(df2, entry$strata$user)
  } else {
    rep(1L, nrow(df2))
  }
  unit_row <- group_ids(
    data.frame(pool = strata, unit = entry$unit$id),
    c("pool", "unit")
  )
  first <- !duplicated(unit_row)
  ids <- unit_row[first]
  list(
    strata = strata,
    unit_row = unit_row,
    ids = ids,
    unit2 = match(unit_row, ids),
    pool2 = strata[first][order(ids)],
    q = entry$prob[first][order(ids)]
  )
}

#' The phase-2 pools of one unit not selected with certainty, by SRSWOR
#'
#' The pools that the SRSWOR two-phase form rejects. `NULL` when phase 2 is
#' not a single SRSWOR stage, since its form then applies other rules.
#' @noRd
twophase_srs_singletons <- function(sample2) {
  design2 <- get_design(sample2)
  stages2 <- get_stages_executed(sample2)
  if (length(stages2) != 1L) {
    return(NULL)
  }
  df2 <- as.data.frame(sample2)
  entry <- export_stage_spec(df2, design2, stages2, phase = 2L)$stage[[1]]
  kind <- variance_twophase_kind(
    design2$stages[[stages2]]$draw_spec,
    entry$kind
  )
  if (!identical(kind, "srswor")) {
    return(NULL)
  }
  units <- twophase_phase2_units(df2, entry)
  sizes <- tabulate(units$pool2)
  q_pool <- units$q[match(seq_along(sizes), units$pool2)]
  sum(sizes == 1L & !is_certainty_probability(q_pool))
}

#' The phase-2 kind of a stage's method, or NULL
#' @noRd
variance_twophase_kind <- function(draw, stage_kind) {
  declared <- draw$method_variance
  if (draw$method %in% rs_poisson_methods || identical(declared, "poisson")) {
    return("poisson")
  }
  if (
    draw$method %in% c("srswor", "systematic") || identical(declared, "srs")
  ) {
    return("srswor")
  }
  if (
    draw$method %in%
      c(variance_joint_methods, "pps_brewer", "pps_sps", "pps_pareto")
  ) {
    return("joint")
  }
  NULL
}

## A second phase of several stages

#' Why a second phase of several stages has no two-phase form, or NULL
#'
#' Every stage is drawn by SRSWOR, or by a method declaring the `"srs"`
#' family, so that pairs of rows have a closed-form probability; only the
#' first stage is stratified; and the last stage is drawn on rows.
#' @param traits2 The second phase's stage traits.
#' @noRd
twophase_multistage_reason <- function(design2, traits2) {
  for (pos in seq_along(traits2)) {
    t <- traits2[[pos]]
    if (
      !identical(variance_twophase_kind(t$draw, t$kind), "srswor") ||
        t$systematic
    ) {
      return(paste0(
        "The second phase has several stages, and ",
        t$name,
        " is drawn with ",
        t$method,
        ". A second phase of several stages requires every stage drawn by",
        " SRSWOR."
      ))
    }
    if (pos > 1L && t$stratified) {
      return(paste0(
        "The second phase has several stages, and ",
        t$name,
        " is stratified. Only the first stage of such a second phase can be."
      ))
    }
  }
  last <- traits2[[length(traits2)]]
  if (last$clustered) {
    return(paste0(
      "The second phase has several stages, and its last, ",
      last$name,
      ", is drawn on clusters. The last stage must be drawn on rows."
    ))
  }
  NULL
}

#' Pairwise probabilities of rows drawn in nested SRSWOR stages
#'
#' Two rows share the probability of each stage down to the stage where
#' their units differ, have there the joint probability of two units of one
#' parent, p (n - 1) / (N - 1), and below it their respective probabilities.
#' @param prob,unit Matrices, rows by stages, of the probability and the
#'   unit of each stage, for the rows of one first-stage stratum.
#' @noRd
twophase_multistage_joint <- function(prob, unit) {
  m <- nrow(prob)
  joint <- matrix(1, m, m)
  same <- matrix(TRUE, m, m)
  for (j in seq_len(ncol(prob))) {
    parent <- if (j == 1L) {
      rep(1L, m)
    } else {
      vctrs::vec_group_id(as.data.frame(unit[, seq_len(j - 1L), drop = FALSE]))
    }
    # The units drawn in each row's pool, and its population N = n / p.
    n <- vapply(
      parent,
      function(g) length(unique(unit[parent == g, j])),
      integer(1)
    )
    big_n <- n / prob[, j]
    ratio <- ifelse(big_n > 1, (n - 1) / (big_n - 1), 0)
    pa <- matrix(prob[, j], m, m)
    eq <- outer(unit[, j], unit[, j], "==")
    joint <- joint *
      ifelse(same & eq, pa, ifelse(same, pa * matrix(ratio, m, m), pa * t(pa)))
    same <- same & eq
  }
  joint
}

#' The two-phase form of a second phase drawn in several stages
#'
#' The phase-1 part is the phase-1 form read on pairs of phase-2 rows, each
#' divided by its pairwise probability, and the conditional part is the
#' multistage form of phase 2 alone, built on the phase-1 rows as its frame.
#' Both are unbiased given phase 1. A first-phase stage whose units each
#' contain several phase-2 rows uses the generalized pair form.
#' @noRd
build_twophase_multistage_form <- function(
  x,
  phase1,
  input1,
  form1,
  refuse,
  psd,
  max_block,
  twophase,
  conditional_psd,
  call
) {
  design2 <- get_design(x)
  stages2 <- get_stages_executed(x)
  df1 <- as.data.frame(phase1)
  reason <- twophase_multistage_reason(
    design2,
    stage_variance_traits(design2, stages2)
  )
  if (!is_null(reason)) {
    refuse(reason)
  }
  df2 <- as.data.frame(x)
  if (!phase_rows_linked(df2, ".phase1_row", nrow(df1))) {
    refuse(
      "Its second-phase rows do not identify the first-phase rows they come
       from."
    )
  }
  spec <- export_stage_spec(df2, design2, stages2, phase = 2L)
  strata <- spec$stage[[1]]$strata$user
  n2 <- nrow(df2)
  pool2 <- if (length(strata)) group_ids(df2, strata) else rep(1L, n2)
  sizes <- tabulate(pool2)
  if (any(sizes > max_block)) {
    abort_samplyr(
      c(
        "The two-phase form of a second-phase stratum has {max(sizes)} rows,
         more than the {.field max_block} of {max_block} for a dense matrix.",
        "i" = "Raise {.field max_block} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_block_too_large",
      call = call
    )
  }
  prob <- do.call(cbind, lapply(spec$stage, `[[`, "prob"))
  unit <- do.call(cbind, lapply(spec$stage, function(e) e$unit$id))
  q_joint <- lapply(unique(pool2), function(h) {
    at <- which(pool2 == h)
    twophase_multistage_joint(
      prob[at, , drop = FALSE],
      unit[at, , drop = FALSE]
    )
  })
  conditional_terms <- twophase_conditional_terms(x, df2, call = call)
  rows1 <- input1$rows
  pool1 <- if (length(strata) == 0L) {
    rep(1L, nrow(rows1))
  } else if (all(strata %in% names(rows1))) {
    pool2[match(
      variance_frame_key(rows1, strata),
      variance_frame_key(df2, strata)
    )]
  }
  link <- match(df2$.phase1_row, sample_draw_order(phase1))
  form <- variance_twophase_form(
    form1,
    link,
    seq_len(n2),
    pool2,
    apply(prob, 1L, prod),
    "separate",
    q_joint = q_joint,
    psd = psd,
    max_block = max_block,
    unit1 = twophase_mask_placeholders(seq_len(nrow(rows1)), input1),
    twophase = twophase,
    pool1 = pool1,
    conditional_psd = conditional_psd,
    conditional_terms = conditional_terms,
    call = call
  )
  list(form = form, rows = df2, weight = df2$.weight, stages = input1$stages)
}

#' The phase-2 unit of every phase-1 row, NA on the zero-weight rows of
#' parents left empty, which phase 2 can never select
#' @noRd
twophase_mask_placeholders <- function(unit1, input1) {
  if (is_null(unit1) || is_null(input1$zero_from)) {
    return(unit1)
  }
  unit1[!is.na(input1$zero_from)] <- NA_integer_
  unit1
}

## A second phase with a form separate from phase 1

#' Whether a second phase is spatially balanced or balanced, the families
#' whose phase-2 form is read separately from phase 1 in the two-phase form
#' @noRd
twophase_separate_family <- function(draw) {
  is_null(draw$bounds) &&
    !(!is_null(draw$aux) && !is_null(draw$spread)) &&
    (draw$method %in%
      c(spatial_balanced_methods, "cube") ||
      identical(draw$method_variance, "spatial") ||
      identical(draw$method_variance, "balanced"))
}

#' The terms of the phase-2 form, built on the phase-1 rows as its frame
#'
#' The sample with its link to phase 1 removed is a one-phase sample of the
#' phase-1 rows, whose weights put y / pi1 in the form's variable. Its terms
#' are returned on the rows of `df2`.
#' @noRd
twophase_conditional_terms <- function(
  x,
  df2,
  balanced = "approximate",
  neighbors = 3L,
  call = rlang::caller_env()
) {
  x2 <- x
  meta <- attr(x2, "metadata")
  meta$prev_phase <- NULL
  attr(x2, "metadata") <- meta
  # Phase 2 is drawn from the phase-1 rows, which give its cluster sums.
  input2 <- build_variance_input(
    x2,
    frame = as.data.frame(get_prev_phase(x)$sample),
    call = call
  )
  form2 <- build_variance_form(
    input2,
    psd = "no_projection",
    balanced = balanced,
    neighbors = neighbors,
    two_phase = TRUE,
    call = call
  )
  at <- match(df2$.sample_id, input2$rows$.sample_id)
  lapply(form2$terms, function(term) {
    variance_term(
      term$unit[at],
      term$blocks,
      term$members,
      n_units = term$n_units,
      call = call
    )
  })
}

#' A first-phase stage whose units each contain several second-phase units
#'
#' Its term is not written on pairs of second-phase units, so the two-phase
#' form keeps the Horvitz-Thompson type diagonal there, which is indefinite
#' on most samples and is then projected by the export. Read from the
#' phase-1 rows, as read at export. A take-all stage and units
#' selected with certainty have no term.
#' @param units2 The columns that identify a second-phase unit, or NULL for
#'   rows.
#' @return The export entry of the stage, or NULL.
#' @noRd
twophase_unpaired_stage <- function(design1, stages1, df1, units2) {
  if (is_null(df1) || !all(units2 %in% names(df1))) {
    return(NULL)
  }
  spec <- tryCatch(
    export_stage_spec(df1, design1, stages1),
    error = null_unless_internal
  )
  if (is_null(spec)) {
    return(NULL)
  }
  unit2 <- if (is_null(units2)) {
    seq_len(nrow(df1))
  } else {
    group_ids(df1, units2)
  }
  for (entry in spec$stage) {
    certain <- entry$certainty %||% rep(FALSE, nrow(df1))
    keep <- !(certain %in% TRUE) & !is.na(entry$unit$id)
    if (isTRUE(entry$census) || !any(keep)) {
      next
    }
    held <- tapply(unit2[keep], entry$unit$id[keep], function(u) {
      length(unique(u))
    })
    if (any(held > 1L)) {
      return(entry)
    }
  }
  NULL
}
