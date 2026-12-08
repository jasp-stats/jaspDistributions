# Normal distribution estimates with exact intervals match (sigma)

    Code
      do.call(rbind, table)
    Output
           estimate  label           lower      name            se        upper    
      [1,] 0.1322028 "\\(\\mu\\)"    -0.4261948 "mean"          0.246843  0.6906003
      [2,] 0.780586  "\\(\\sigma\\)" 0.5369145  "std.deviation" 0.1839859 1.425046 

# Normal distribution estimates with exact intervals match (sigma2)

    Code
      do.call(rbind, table)
    Output
           estimate  label             lower      name       se        upper    
      [1,] 0.1322028 "\\(\\mu\\)"      -0.4261948 "mean"     0.246843  0.6906003
      [2,] 0.6093144 "\\(\\sigma^2\\)" 0.2882772  "variance" 0.2872336 2.030755 

# Normal distribution estimates with exact intervals match (tau)

    Code
      do.call(rbind, table)
    Output
           estimate  label         lower      name        se        upper    
      [1,] 0.1322028 "\\(\\mu\\)"  -0.4261948 "mean"      0.246843  0.6906003
      [2,] 1.641189  "\\(\\tau\\)" 0.4924277  "precision" 0.7736638 3.468884 

# Normal distribution variance SE matches

    Code
      do.call(rbind, table)
    Output
           estimate  label             lower       name       se         upper    
      [1,] 0.1304151 "\\(\\mu\\)"      -0.05105636 "mean"     0.09145747 0.3118866
      [2,] 0.8364469 "\\(\\sigma^2\\)" 0.6448136   "variance" 0.1188874  1.128776 

# Wald distribution Mle matches

    Code
      do.call(rbind, table)
    Output
           estimate label            lower    name    se       upper   
      [1,] 42.88462 "\\(\\mu\\)"     38.24934 "mean"  2.502819 48.08162
      [2,] 484.2519 "\\(\\lambda\\)" 281.1839 "shape" 134.3073 833.9732

---

    Code
      do.call(rbind, table)
    Output
           estimate label            lower    name    se       upper   
      [1,] 74.3     "\\(\\mu\\)"     70.30738 "mean"  2.093867 78.51936
      [2,] 4923.952 "\\(\\lambda\\)" 2607.04  "shape" 1597.541 9299.938

# Sinh-arcsinh distribution MLE matches

    Code
      parameterTable
    Output
           estimate  label             lower      name         se         upper    
      [1,] 22.16501  "\\(\\mu\\)"      21.54308   "location"   0.3173202  22.78695 
      [2,] 1.742016  "\\(\\sigma\\)"   1.219388   "scale"      0.3170296  2.488641 
      [3,] 0.2116832 "\\(\\epsilon\\)" 0.04518989 "asymmetry"  0.08494713 0.3781765
      [4,] 0.7616662 "\\(\\delta\\)"   0.6192263  "tailweight" 0.08045734 0.9368713

---

    Code
      modelFitTable
    Output
           aic      bic      log_lik   n_obs n_par
      [1,] 984.6501 997.8832 -488.3251 202   4    

