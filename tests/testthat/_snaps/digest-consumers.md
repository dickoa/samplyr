# tbl_sum shows one coverage line

    Code
      print(tbl_sum(s))
    Output
                   A tbl_sample                  Sampling                   Weights 
                      "24 × 13" "2 stages | 24/120 units"        "4.46 [3.1, 6.39]" 

# summary prints the realization report from the digest

    Code
      summary(s)
    Output
      Sample summary
      24/120 rows, seed 8
      
      Stage 1: Clusters
        stratify  stratum
        cluster   cluster
        draw      pps_brewer, mos = mos
        8/24 clusters in 4 strata
        N_h  6
        n_h  2
        f_h  0.3333
      
      Stage 2: Units
        draw      srswor
        24/40 units in 8/24 pools
        N_h  5
        n_h  3
        f_h  0.6000
      
      Weights
        mean  min   max    CV  Kish DEFF  n_eff
        4.46  3.1  6.39  0.27       1.07     22

# summary shows replicate ranges for random-size designs

    Code
      summary(r)
    Output
      Sample summary
      40 rows, 3 replicates, seed 3
      
      Stage 1
        stratify    stratum
        draw        bernoulli, on_empty = silent
        12 to 15 units across replicates in 4 strata
        N_h         30
        n_h         1 to 8 across replicates
        n_expected  12
      
      Weights
        not computed for stacked replicates, select one with
        dplyr::filter(x, .replicate == 1)

