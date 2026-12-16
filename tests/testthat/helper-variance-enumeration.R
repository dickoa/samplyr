## Every sample of a small design, with its probability

## A design is a list with `hits`, one row per possible sample and one column
## per unit (the number of times the sample selects the unit), and `prob`, the
## probability of each row. The designs are built from their definitions
## alone, without samplyr or sondage, so they can judge both.

enum_design <- function(hits, prob) {
  hits <- unname(as.matrix(hits))
  storage.mode(hits) <- "double"
  key <- apply(hits, 1L, paste, collapse = ",")
  first <- !duplicated(key)
  prob <- as.vector(tapply(prob, factor(key, levels = key[first]), sum))
  keep <- prob > 0
  list(
    hits = hits[first, , drop = FALSE][keep, , drop = FALSE],
    prob = prob[keep]
  )
}

enum_subsets <- function(N, n) {
  idx <- utils::combn(N, n)
  hits <- matrix(0, ncol(idx), N)
  hits[cbind(rep(seq_len(ncol(idx)), each = n), as.vector(idx))] <- 1
  hits
}

enum_srswor <- function(N, n) {
  hits <- enum_subsets(N, n)
  enum_design(hits, rep(1 / nrow(hits), nrow(hits)))
}

enum_poisson <- function(pik) {
  N <- length(pik)
  hits <- as.matrix(expand.grid(rep(list(0:1), N)))
  prob <- apply(hits, 1L, function(s) prod(ifelse(s == 1, pik, 1 - pik)))
  enum_design(hits, prob)
}

## Conditional Poisson of size n with working weights w:
## p(s) proportional to prod(w[s]).
enum_cps <- function(w, n) {
  hits <- enum_subsets(length(w), n)
  prob <- apply(hits, 1L, function(s) prod(w[s == 1]))
  enum_design(hits, prob / sum(prob))
}

## Sampford (1967): p(s) proportional to
## (n - sum(pik[s])) * prod(pik[s] / (1 - pik[s])), for 0 < pik < 1.
enum_sampford <- function(pik) {
  n <- round(sum(pik))
  hits <- enum_subsets(length(pik), n)
  prob <- apply(hits, 1L, function(s) {
    (n - sum(pik[s == 1])) * prod(pik[s == 1] / (1 - pik[s == 1]))
  })
  enum_design(hits, prob / sum(prob))
}

## Systematic selection along the cumulated sizes with a uniform start u in
## [0, 1): unit k takes one hit for each point u + j in (C[k - 1], C[k]].
## Expected hits above one give repeated hits, as minimum replacement does.
enum_systematic <- function(mu) {
  cum <- c(0, cumsum(mu))
  breaks <- sort(c(0, 1, cum %% 1))
  # Rounding must not leave a sliver between two equal breakpoints.
  breaks <- breaks[c(TRUE, diff(breaks) > 1e-12)]
  breaks[length(breaks)] <- 1
  hits <- t(vapply(
    seq_len(length(breaks) - 1L),
    function(b) {
      u <- (breaks[b] + breaks[b + 1L]) / 2
      floor(cum[-1L] - u) - floor(cum[-length(cum)] - u)
    },
    numeric(length(mu))
  ))
  enum_design(hits, diff(breaks))
}

## Chromy (1979) with minimum replacement: the integer part of each unit's
## expected hits is assigned, and the sequential procedure runs on the
## fractional parts in circular order from a start drawn proportional to
## them. With V the cumulated fractional parts, I = floor(V), F = V - I and
## T the hits so far, a unit crossing no integer is hit with probability
## (F - F0) / (1 - F0) when T equals I, and a unit crossing one is hit for
## certain when T equals the previous I and with probability F / F0
## otherwise.
enum_chromy <- function(mu) {
  N <- length(mu)
  whole <- floor(mu + 1e-9)
  frac <- pmax(mu - whole, 0)
  frac[frac < 1e-9] <- 0
  act <- which(frac > 0)
  K <- length(act)
  m <- round(sum(frac))
  if (K == 0L) {
    return(enum_design(matrix(whole, 1L), 1))
  }
  rows <- list()
  prob <- numeric(0)
  walk <- function(ord, t, hits_so_far, taken, p) {
    if (p == 0) {
      return(invisible())
    }
    if (t > K) {
      h <- whole
      h[taken] <- h[taken] + 1
      rows[[length(rows) + 1L]] <<- h
      prob[length(prob) + 1L] <<- p
      return(invisible())
    }
    v0 <- if (t == 1L) 0 else sum(frac[ord[seq_len(t - 1L)]])
    v1 <- if (t == K) m else sum(frac[ord[seq_len(t)]])
    i0 <- floor(v0 + 1e-9)
    f0 <- max(v0 - i0, 0)
    i1 <- floor(v1 + 1e-9)
    f1 <- max(v1 - i1, 0)
    if (f0 < 1e-9) {
      f0 <- 0
    }
    if (f1 < 1e-9) {
      f1 <- 0
    }
    q <- if (i1 == i0) {
      if (hits_so_far == i0) (f1 - f0) / (1 - f0) else 0
    } else {
      if (hits_so_far == i0) {
        1
      } else if (f0 > 0) {
        f1 / f0
      } else {
        0
      }
    }
    walk(ord, t + 1L, hits_so_far + 1L, c(taken, ord[t]), p * q)
    walk(ord, t + 1L, hits_so_far, taken, p * (1 - q))
  }
  for (s in seq_len(K)) {
    ord <- act[(seq_len(K) + s - 2L) %% K + 1L]
    walk(ord, 1L, 0L, integer(0), frac[act[s]] / sum(frac))
  }
  enum_design(do.call(rbind, rows), prob)
}

## Brewer's (1975) draw by draw method for inclusion probabilities pik
## below one that sum to n: at draw i, with a the probabilities already
## taken, m = n - a and r = n - i + 1, unit k among the rest is taken with
## probability proportional to pik_k (m - pik_k) / (m - pik_k r).
enum_brewer <- function(pik) {
  N <- length(pik)
  n <- round(sum(pik))
  rows <- list()
  prob <- numeric(0)
  walk <- function(i, a, rest, taken, p) {
    if (i > n) {
      hits <- numeric(N)
      hits[taken] <- 1
      rows[[length(rows) + 1L]] <<- hits
      prob[length(prob) + 1L] <<- p
      return(invisible())
    }
    m <- n - a
    w <- pik[rest] * (m - pik[rest]) / (m - pik[rest] * (n - i + 1))
    w <- w / sum(w)
    for (j in seq_along(rest)) {
      walk(i + 1L, a + pik[rest[j]], rest[-j], c(taken, rest[j]), p * w[j])
    }
  }
  walk(1L, 0, seq_len(N), integer(0), 1)
  enum_design(do.call(rbind, rows), prob)
}

## n ordered draws with replacement, unit k drawn with probability p[k].
enum_ppswr <- function(p, n) {
  N <- length(p)
  draws <- as.matrix(expand.grid(rep(list(seq_len(N)), n)))
  hits <- t(apply(draws, 1L, tabulate, nbins = N))
  prob <- apply(draws, 1L, function(d) prod(p[d]))
  enum_design(hits, prob)
}

enum_srswr <- function(N, n) enum_ppswr(rep(1 / N, N), n)

## Independent designs side by side, such as strata, with their units in
## the order given.
enum_independent <- function(...) {
  parts <- list(...)
  Reduce(
    function(a, b) {
      grid <- expand.grid(i = seq_along(a$prob), j = seq_along(b$prob))
      enum_design(
        cbind(a$hits[grid$i, , drop = FALSE], b$hits[grid$j, , drop = FALSE]),
        a$prob[grid$i] * b$prob[grid$j]
      )
    },
    parts
  )
}

## Two stages: `first` over the primary units, and `second[[i]]` over the
## elements of primary unit i, drawn independently within each selected
## unit. Elements are numbered unit by unit, in the order of `second`.
enum_two_stage <- function(first, second) {
  sizes <- vapply(second, function(d) ncol(d$hits), integer(1))
  offset <- c(0L, cumsum(sizes))
  rows <- list()
  probs <- numeric(0)
  for (r in seq_along(first$prob)) {
    selected <- which(first$hits[r, ] == 1)
    combos <- expand.grid(lapply(selected, function(i) {
      seq_along(second[[i]]$prob)
    }))
    for (k in seq_len(nrow(combos))) {
      hits <- numeric(sum(sizes))
      p <- first$prob[r]
      for (j in seq_along(selected)) {
        i <- selected[j]
        pick <- combos[k, j]
        hits[offset[i] + seq_len(sizes[i])] <- second[[i]]$hits[pick, ]
        p <- p * second[[i]]$prob[pick]
      }
      rows[[length(rows) + 1L]] <- hits
      probs <- c(probs, p)
    }
  }
  enum_design(do.call(rbind, rows), probs)
}

## Two phases: `first` over the population, and `second(s)` an enumerated
## design over the units `s` of a phase-1 sample, in that order. Each record
## is one (phase-1, phase-2) sample with its probability and the phase-2
## inclusion probabilities given that phase-1 sample.
enum_two_phase <- function(first, second) {
  records <- list()
  for (r in seq_along(first$prob)) {
    s1 <- which(first$hits[r, ] == 1)
    d2 <- second(s1)
    q <- enum_mean_hits(d2)
    q_joint <- enum_joint_hits(d2)
    for (j in seq_along(d2$prob)) {
      records[[length(records) + 1L]] <- list(
        s1 = s1,
        s2 = s1[d2$hits[j, ] == 1],
        prob = first$prob[r] * d2$prob[j],
        q = q[d2$hits[j, ] == 1],
        q_joint = q_joint[d2$hits[j, ] == 1, d2$hits[j, ] == 1, drop = FALSE]
      )
    }
  }
  records
}

## Truth and expectation over every two-phase sample. `estimate(rec)` gives
## an estimator's value on one record, and the double-expansion total uses
## the phase-1 inclusion probabilities `pi1`.
enum_two_phase_moments <- function(records, y, pi1, estimate) {
  prob <- vapply(records, `[[`, 0, "prob")
  totals <- vapply(
    records,
    function(rec) {
      sum(y[rec$s2] / (pi1[rec$s2] * rec$q))
    },
    0
  )
  values <- vapply(records, estimate, 0)
  mean_total <- sum(prob * totals)
  list(
    truth = sum(prob * (totals - mean_total)^2),
    expectation = sum(prob * values),
    mean_total = mean_total
  )
}

## Moments and expectations

enum_mean_hits <- function(design) colSums(design$prob * design$hits)

enum_joint_hits <- function(design) {
  crossprod(design$hits, design$prob * design$hits)
}

## The expectation and variance of a statistic f(hits) over every sample.
enum_expect <- function(design, f) {
  sum(design$prob * apply(design$hits, 1L, f))
}

enum_variance <- function(design, f) {
  values <- apply(design$hits, 1L, f)
  sum(design$prob * (values - sum(design$prob * values))^2)
}

## The Horvitz-Thompson (or Hansen-Hurwitz) total of y for one sample.
enum_ht_total <- function(y, mu) {
  function(hits) sum(hits * y / mu)
}
