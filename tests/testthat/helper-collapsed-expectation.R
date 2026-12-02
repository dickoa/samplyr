## Expectation of the ultimate-cluster variance estimator under any choice
## of variance strata
##
## The estimator is the one every survey export of samplyr uses:
##
##   v = sum_g n_g / (n_g - 1) * sum_{i in s_g} (t_i - tbar_g)^2,
##
## with t_i = Yhat_i / pi_i the weighted total of sampled unit i and g the
## variance stratum it is assigned to. When each variance stratum holds a
## fixed number n_g of sampled units, its expectation is exact:
##
##   E[v] = sum_g n_g / (n_g - 1) *
##            [ sum_{k in U_g} (Y_k^2 + V2_k) / pi_k - (V_g + Y_g^2) / n_g ]
##
## where V2_k is the variance of Yhat_k from the later stages, Y_g the total
## of the units of g, and V_g = Var(sum_{i in s_g} t_i), computed from the
## joint inclusion probabilities of the units of g.

## The variance of the Horvitz-Thompson total of a set of units, from their
## totals, later-stage variances and inclusion probabilities.
ht_variance <- function(Y, V2, pik, pikl) {
  z <- Y / pik
  delta <- pikl - outer(pik, pik)
  as.numeric(crossprod(z, delta %*% z)) + sum(V2 / pik)
}

## E[v] and the true variance. Y, V2 and pik hold one value per population
## unit, pikl is the joint inclusion matrix of all population units and
## group the variance stratum of each unit. Each group's expected count
## sum(pik) must be its fixed sample count.
uc_expectation <- function(Y, V2, pik, pikl, group) {
  groups <- unique(group)
  terms <- vapply(
    groups,
    function(g) {
      k <- which(group == g)
      n_g <- sum(pik[k])
      V_g <- ht_variance(Y[k], V2[k], pik[k], pikl[k, k, drop = FALSE])
      n_g /
        (n_g - 1) *
        (sum((Y[k]^2 + V2[k]) / pik[k]) - (V_g + sum(Y[k])^2) / n_g)
    },
    numeric(1)
  )
  list(
    expected = sum(terms),
    by_group = stats::setNames(terms, groups),
    variance = ht_variance(Y, V2, pik, pikl)
  )
}

## The bias of v split in two, for variance strata that are unions of
## design strata sampled independently of each other with fixed counts n_h:
##
##   E[v] - V = sum_g n_g / (n_g - 1) * sum_{h in g} (V_WR_h - V_h)   [wr]
##            + sum_g n_g / (n_g - 1) * sum_{h in g} n_h (Y_h / n_h - Y_g / n_g)^2
##                                                                   [between]
##
## V_WR_h = sum_{k in h} (Y_k^2 + V2_k) / pi_k - Y_h^2 / n_h is the variance
## of drawing stratum h with replacement at expected hits pi_k, and V_h its
## variance under the design. The first part is the with-replacement
## approximation, zero when n_h = 1. The second is the between-strata term
## of collapsing, Wolter (2007) eq. 2.5.3 and Corollary 2.5.1 when n_h = 1.
uc_bias_parts <- function(Y, V2, pik, pikl, stratum, group) {
  parts <- lapply(unique(group), function(g) {
    in_g <- which(group == g)
    n_g <- sum(pik[in_g])
    Y_g <- sum(Y[in_g])
    by_h <- vapply(
      unique(stratum[in_g]),
      function(h) {
        k <- in_g[stratum[in_g] == h]
        n_h <- sum(pik[k])
        Y_h <- sum(Y[k])
        V_h <- ht_variance(Y[k], V2[k], pik[k], pikl[k, k, drop = FALSE])
        V_wr <- sum((Y[k]^2 + V2[k]) / pik[k]) - Y_h^2 / n_h
        c(wr = V_wr - V_h, between = n_h * (Y_h / n_h - Y_g / n_g)^2)
      },
      numeric(2)
    )
    n_g / (n_g - 1) * rowSums(by_h)
  })
  out <- Reduce(`+`, parts)
  c(out, total = sum(out))
}

## The estimator itself, from the sampled units' weighted totals.
uc_estimate <- function(t, group) {
  sum(tapply(t, group, function(x) {
    n <- length(x)
    n / (n - 1) * sum((x - mean(x))^2)
  }))
}
