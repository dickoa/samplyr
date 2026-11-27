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
#' A phase-2 unit can hold whole blocks of a phase-1 term, as a panel of
#' primary units holds the later stages of each. Two rows of such a block
#' are selected together, so C is q there and the block enters scaled by
#' the q of its unit. A phase-2 unit that cuts across a term's blocks is
#' refused.
#' @param form1 The phase-1 form over the phase-1 rows.
#' @param link The phase-1 row of each phase-2 row.
#' @param unit2 The phase-2 unit of each phase-2 row, 1 to the number of units.
#' @param pool2,q The pool and the phase-2 inclusion probability of each
#'   phase-2 unit.
#' @param kind "poisson", "srswor" or "joint".
#' @param q_joint For "joint", a list over pools of the units' joint
#'   probabilities, in the order of the pool's units.
#' @noRd
variance_twophase_form <- function(form1, link, unit2, pool2, q, kind,
                                   q_joint = NULL, psd = "refuse",
                                   max_pool = 2000,
                                   call = rlang::caller_env()) {
  n_rows <- length(link)
  n_units <- length(q)
  # The phase-1 unit of each phase-2 unit, per term, as (k, j) pairs. A
  # phase-2 unit holding several units of a term, as a phase-2 cluster of
  # phase-1 elements does, makes the estimator depend on more than the
  # phase-2 totals, which these forms do not carry.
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
          "i" = "Two-phase replicates need each second-phase unit inside one
                 unit of a first-phase stage, or holding whole units of it,
                 such as second-phase elements of first-phase clusters."
        ),
        class = "samplyr_error_genrep_unsupported",
        call = call
      )
    }
    pairs[order(pairs$k, pairs$j), , drop = FALSE]
  })
  # The blocks of a term held within phase-2 units, each scaled by its q.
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
    variance_term(term$unit[link], blocks, term$members,
      n_units = term$n_units, call = call)
  })
  form1$terms <- form1$terms[!fine]
  term_units <- term_units[!fine]
  restricted <- lapply(form1$terms, function(term) {
    variance_term(term$unit[link], term$blocks, term$members,
      n_units = term$n_units, call = call)
  })
  locate <- lapply(form1$terms, variance_term_locator)
  diag1 <- variance_twophase_diag(form1, term_units, locate, n_units)

  if (identical(kind, "poisson")) {
    a <- (1 - q) * (1 - diag1)
    if (all(a >= -100 * .Machine$double.eps)) {
      form <- variance_twophase_poisson(c(restricted, within), unit2, q,
        pmax(a, 0), n_rows, call)
      # The phase-1 terms come first and unchanged, so the factors are the
      # phase-1 factors of the rows plus an independent part.
      attr(form, "phase1_aligned") <- !any(fine)
      return(form)
    }
    # A phase-1 diagonal above one, as Sen-Yates-Grundy can have, leaves the
    # diagonal shortcut, so the check sees each phase-1 component whole.
    component <- variance_twophase_components(term_units, locate,
      seq_len(n_units))
    blocks <- lapply(unique(component), function(c) {
      k <- which(component == c)
      if (length(k) > max_pool) {
        abort_samplyr(
          c(
            "The two-phase form of phase 2, component {c} has {length(k)}
             units, more than the {max_pool} a dense block takes.",
            "i" = "Raise {.field max_pool} in {.arg variance_options}."
          ),
          class = "samplyr_error_variance_pool_too_large",
          call = call
        )
      }
      low <- variance_twophase_pool_lowrank(form1, term_units, locate, k)
      variance_block_dense_matrix(
        diag(low$d + a[k], length(k)) + low$u %*% low$w %*% t(low$u),
        paste0("phase 2, component ", c), psd = psd, call = call)
    })
    members <- lapply(unique(component), function(c) which(component == c))
    term <- variance_term(unit2, blocks, members, n_units = n_units,
      call = call)
    return(variance_form(c(list(term), within), n_rows, call = call))
  }
  # Phase 1 couples the units of one of its blocks, and phase 2 those of
  # one pool, so the form is PSD only over the components they connect,
  # each built as one block.
  component <- variance_twophase_components(term_units, locate, pool2)
  blocks <- list()
  members <- list()
  conditional <- list()
  for (c in unique(component)) {
    k <- which(component == c)
    where <- paste0("phase 2, component ", c)
    blocks[[length(blocks) + 1L]] <- if (identical(kind, "srswor")) {
      built <- variance_twophase_srs_component(form1, term_units, locate, k,
        pool2[k], q[k], diag1[k], where, psd, max_pool, call)
      conditional <- c(conditional, list(built$conditional))
      built$block
    } else {
      variance_twophase_joint_component(form1, term_units, locate, k,
        pool2[k], q[k], q_joint, pool2, where, psd, max_pool, call)
    }
    members[[length(members) + 1L]] <- k
  }
  term <- variance_term(unit2, blocks, members, n_units = n_units,
    call = call)
  form <- variance_form(c(list(term), within), n_rows, call = call)
  nested <- identical(kind, "srswor") && !any(fine) &&
    !any(vapply(conditional, is_null, logical(1)))
  if (nested) {
    # The same form as the phase-1 factors centered within each phase-2
    # stratum, plus an independent conditional part.
    first <- match(seq_len(n_units), unit2)
    attr(form, "nested") <- list(
      form1 = form1,
      phase1_row = link[first],
      unit = unit2,
      pools = lapply(
        split(seq_len(n_units), pool2)[
          !vapply(split(q, pool2), function(v) {
            is_certainty_probability(v[1L])
          }, logical(1))
        ],
        as.integer
      ),
      conditional = variance_form(
        list(variance_term(unit2, conditional, members, n_units = n_units,
          call = call)),
        n_rows, call = call
      )
    )
  }
  form
}

#' A Poisson or Bernoulli phase 2: the phase-1 terms restricted to phase 2,
#' and diag((1 - q_k) (1 - d_k)), nonnegative here
#' @noRd
variance_twophase_poisson <- function(restricted, unit2, q, a, n_rows, call) {
  phase2 <- variance_term(unit2, list(variance_block_diagonal(a)),
    list(seq_along(q)), n_units = length(q), call = call)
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
    if (length(group) < 2L) return(invisible(NULL))
    root <- find(group[1L])
    for (g in group[-1L]) {
      r <- find(g)
      if (r != root) parent[r] <<- root
    }
  }
  for (k in split(seq_len(n), pool2)) join(k)
  for (t in seq_along(term_units)) {
    pairs <- term_units[[t]]
    for (k in split(pairs$k, locate[[t]]$block[pairs$j])) join(k)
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
    parts <- variance_twophase_term_parts(form1$terms[[t]], term_units[[t]],
      locate[[t]], seq_len(n_units))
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
      ws[[length(ws) + 1L]] <- matrix(c(0, -1 / n, -1 / n,
        sum(block$a) / n^2), 2, 2)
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
  switch(block$kind,
    diagonal = if (diagonal) block$a[i] else same * block$a[i],
    projector = {
      w <- sqrt(block$a) * block$v
      if (diagonal) block$a[i] - w[i]^2 else
        same * block$a[i] - outer(w[i], w[j])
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
      if (diagonal) colSums(l[, i, drop = FALSE]^2) else
        crossprod(l[, i, drop = FALSE], l[, j, drop = FALSE])
    },
    dense = {
      f <- block$factor
      if (diagonal) rowSums(f[i, , drop = FALSE]^2) else
        f[i, , drop = FALSE] %*% t(f[j, , drop = FALSE])
    },
    raw = if (diagonal) block$matrix[cbind(i, i)] else
      block$matrix[i, j, drop = FALSE],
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
    parts <- variance_twophase_term_parts(form1$terms[[t]], term_units[[t]],
      locate[[t]], k)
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

#' An SRSWOR phase-2 component's block, diagonal plus low rank
#'
#' Sigma_1|c (.) C + Sigma_2|c over the component's units, with, per pool h,
#' C_h = delta_h J_h + (q_h - delta_h) I_h and Sigma_2|h = a_2 (I - J/m).
#' The phase-1 part keeps its own columns, and each pool adds a copy of the
#' columns it touches scaled by delta_h - 1, and one column of ones.
#'
#' The conditional block is that form minus M Sigma_1|c M', with M the
#' centering within each pool that is not taken whole. A phase-2 stratum of
#' fixed size estimates its phase-1 count without error, which the phase-1
#' factors restricted to the phase-2 rows do not reproduce and the centered
#' ones do. When the difference is positive semidefinite, phase-2 factors
#' built as the centered phase-1 factors plus an independent part with this
#' block have the form's covariance, and stay aligned with phase 1.
#' @return A list with the `block` and the `conditional` block, NULL when
#'   the difference is indefinite.
#' @noRd
variance_twophase_srs_component <- function(form1, term_units, locate, k,
                                            pool, q, d1, where, psd,
                                            max_pool, call) {
  m <- length(k)
  low <- variance_twophase_pool_lowrank(form1, term_units, locate, k)
  d <- low$d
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
          "A second-phase stratum has one sampled unit that was not taken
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
  if (ncol(u) > max_pool) {
    abort_samplyr(
      c(
        "The two-phase form of {where} needs a low-rank part of {ncol(u)}
         columns, more than {.field max_pool} ({max_pool}).",
        "i" = "Raise {.field max_pool} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_pool_too_large",
      call = call
    )
  }
  block <- variance_block_lowrank(d, u, variance_blockdiag(ws), where,
    psd = psd, max_dense = max_pool, call = call)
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
      c(0, -1 / m_h, -1 / m_h, sum(low$d[at]) / m_h^2), 2L)
  }
  conditional <- tryCatch(
    variance_block_lowrank(
      d - low$d,
      do.call(cbind, c(list(u, mu), cd)),
      variance_blockdiag(c(list(variance_blockdiag(ws), -low$w),
        lapply(cw, function(w) -w))),
      paste0(where, ", conditional part"), psd = "refuse",
      max_dense = max_pool, call = call
    ),
    samplyr_error_variance_indefinite = function(e) NULL,
    samplyr_error_variance_pool_too_large = function(e) NULL
  )
  list(block = block, conditional = conditional)
}

#' A PPS phase-2 component's block, dense, from the pools' joint
#' probabilities: Sigma_1|c (.) C plus Sen-Yates-Grundy within each pool
#' @noRd
variance_twophase_joint_component <- function(form1, term_units, locate, k,
                                              pool, q, q_joint, pool2,
                                              where, psd, max_pool, call) {
  m <- length(k)
  if (m > max_pool) {
    abort_samplyr(
      c(
        "The two-phase form of {where} has {m} units, more than the
         {max_pool} a dense block takes.",
        "i" = "Raise {.field max_pool} in {.arg variance_options}."
      ),
      class = "samplyr_error_variance_pool_too_large",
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
    w2 <- (tcrossprod(qh) - qj) / qj
    diag(w2) <- 0
    syg[at, at] <- diag(rowSums(w2), length(at)) - w2
  }
  variance_block_dense_matrix(sigma1 * cmat + syg, where, psd = psd,
    call = call)
}

## From a two-phase sample

#' The two-phase form of an executed two-phase sample
#'
#' Phase 1 is read as a sample of its own (`build_variance_input()`), and
#' phase 2, one stage drawn from phase 1's rows, through its stage weights,
#' which are the phase-2 inclusion probabilities given phase 1.
#' @return A list with the `form`, the phase-2 `rows` and their `weight`.
#' @noRd
build_twophase_variance_form <- function(x, psd = "refuse",
                                         systematic = "approximate",
                                         max_pool = 2000,
                                         balanced = "approximate",
                                         neighbors = 3L,
                                         pps_brewer = "auto",
                                         call = rlang::caller_env()) {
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
  input1 <- build_variance_input(phase1, pps_brewer = pps_brewer,
    call = call)
  if (any(vapply(input1$stages, function(s) !is_null(s$pmr), logical(1)))) {
    refuse("Its first phase has a stage drawn with minimum replacement,
      which has no two-phase form here.")
  }
  form1 <- build_variance_form(input1, psd = psd, systematic = systematic,
    balanced = balanced, neighbors = neighbors, call = call)
  design2 <- get_design(x)
  stages2 <- get_stages_executed(x)
  if (length(stages2) != 1L) {
    refuse("Its second phase has several stages.")
  }
  df2 <- as.data.frame(x)
  n1 <- nrow(as.data.frame(phase1))
  if (!phase_rows_linked(df2, ".phase1_row", n1)) {
    refuse("Its second-phase rows do not carry the first-phase rows they
      came from.")
  }
  spec <- export_stage_spec(df2, design2, stages2, phase = 2L)
  entry <- spec$stage[[1]]
  draw <- design2$stages[[stages2]]$draw_spec
  kind <- variance_twophase_kind(draw, entry$kind)
  if (is_null(kind)) {
    refuse(paste0("Its second phase is drawn with ", draw$method,
      ", which has no two-phase form here."))
  }
  strata <- if (length(entry$strata$user)) {
    group_ids(df2, entry$strata$user)
  } else {
    rep(1L, nrow(df2))
  }
  unit_row <- group_ids(data.frame(pool = strata, unit = entry$unit$id),
    c("pool", "unit"))
  first <- !duplicated(unit_row)
  ids <- unit_row[first]
  unit2 <- match(unit_row, ids)
  pool2 <- strata[first][order(ids)]
  q <- entry$prob[first][order(ids)]
  q_joint <- NULL
  if (identical(kind, "joint")) {
    joint <- variance_stage_joint(x, df2, design2, stages2, 1L, unit_row,
      entry$prob, call)
    q_joint <- lapply(unique(pool2), function(h) {
      k <- which(pool2 == h)
      idx <- joint$index[sort(ids)[k]]
      joint$matrix[idx, idx, drop = FALSE]
    })
  }
  form <- variance_twophase_form(form1, df2$.phase1_row, unit2, pool2, q,
    kind, q_joint = q_joint, psd = psd, max_pool = max_pool, call = call)
  list(form = form, rows = df2, weight = df2$.weight)
}

#' The two-phase form of a materialized occasion
#'
#' The master is phase 1. Given the frozen quotas, an occasion activates a
#' simple random sample of the assignment units of each block, so phase 2
#' is SRSWOR of those units stratified by block, with the activation
#' probability the record holds. A block taken whole adds no variance.
#' @return A list with the `form`, the occasion's `rows` among the master's
#'   analysis rows, and their `weight`.
#' @noRd
build_occasion_variance_form <- function(x, psd = "refuse",
                                         systematic = "approximate",
                                         max_pool = 2000,
                                         balanced = "approximate",
                                         neighbors = 3L,
                                         minimum_replacement = "approximate",
                                         pps_brewer = "auto",
                                         call = rlang::caller_env()) {
  prev <- get_prev_phase(x)
  master <- prev$sample
  metadata <- attr(x, "metadata")
  check_occasion_master_identity(metadata, master, call = call)
  input1 <- build_variance_input(master,
    minimum_replacement = minimum_replacement, pps_brewer = pps_brewer,
    call = call)
  form1 <- build_variance_form(input1, psd = psd, systematic = systematic,
    balanced = balanced, neighbors = neighbors,
    minimum_replacement = minimum_replacement, call = call)
  df1 <- input1$rows
  # The occasion's own columns, such as measurements joined to it.
  design1 <- prev$design %||% get_design(master)
  stages1 <- prev$stages %||% get_stages_executed(master)
  carried <- setdiff(names(x), protected_sample_cols(df1, design1, stages1))
  at <- match(df1$.sample_id, x$.sample_id)
  for (nm in carried) {
    df1[[nm]] <- as.data.frame(x)[[nm]][at]
  }
  if (is_null(metadata$panel_assignment)) {
    active <- !is.na(at) | is.na(df1$.sample_id)
    unit <- seq_len(nrow(df1))
    block <- rep("1", nrow(df1))
    prob <- rep(1, nrow(df1))
    helpers <- character(0)
  } else {
    phase2 <- activation_phase2_columns(df1, x, metadata, call = call)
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
  form <- variance_twophase_form(form1, link, unit2, block[link][first],
    prob[link][first], "srswor", psd = psd, max_pool = max_pool, call = call)
  rows <- df1[link, setdiff(names(df1), helpers), drop = FALSE]
  list(form = form, rows = rows, weight = input1$weight[link] / prob[link])
}

#' The phase-2 kind a stage's method gives, or NULL
#' @noRd
variance_twophase_kind <- function(draw, stage_kind) {
  declared <- draw$method_variance
  if (draw$method %in% rs_poisson_methods || identical(declared, "poisson")) {
    return("poisson")
  }
  if (draw$method %in% c("srswor", "systematic") ||
      identical(declared, "srs")) {
    return("srswor")
  }
  if (draw$method %in% c(variance_joint_methods, "pps_brewer", "pps_sps",
                         "pps_pareto")) {
    return("joint")
  }
  NULL
}
