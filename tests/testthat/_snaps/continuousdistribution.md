# Parameters are estimated and the fit is assessed

    Code
      do.call(rbind, parameterTable[["data"]])
    Output
           estimate   label             lower      name       se        upper     
      [1,] -0.1887486 "\\(\\mu\\)"      -0.3987608 "mean"     0.1058414 0.02126363
      [2,] 1.120239   "\\(\\sigma^2\\)" 0.8635881  "variance" 0.1592239 1.511751  

---

    Code
      do.call(rbind, modelFitTable[["data"]])
    Output
           aic      bic      log_lik  n_obs n_par
      [1,] 298.1419 303.3523 -147.071 100   2    

---

    Code
      do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
    Output
           p_value     statistic  test              
      [1,] 0.05495118  0.08784131 "Lilliefors"      
      [2,] 0.01672249  0.1609149  "Cramér–von Mises"
      [3,] 0.007955715 1.06884    "Anderson-Darling"
      [4,] 0.004930163 0.9612354  "Shapiro-Wilk"    
      [5,] 0.003423504 0.9568326  "Shapiro-Francia" 

# Maximum likelihood with normal theory uncertainty works

    Code
      do.call(rbind, parameterTable[["data"]])
    Output
           estimate label           lower     name    se        upper   
      [1,] 1.901867 "\\(\\alpha\\)" 1.471459  "shape" 0.2489759 2.458171
      [2,] 1.068929 "\\(\\theta\\)" 0.7971953 "scale" 0.1599675 1.433286

---

    Code
      do.call(rbind, parameterTable[["data"]])
    Output
           estimate label           lower     name    se        upper   
      [1,] 1.901867 "\\(\\alpha\\)" 1.413886  "shape" 0.2489744 2.389848
      [2,] 1.068929 "\\(\\theta\\)" 0.7554013 "scale" 0.159966  1.382457

# Bootstrap uncertainty works

    Code
      do.call(rbind, parameterTable[["data"]])
    Output
           estimate  label            lower     name   se        upper   
      [1,] 0.9837106 "\\(\\lambda\\)" 0.8131418 "rate" 0.1064005 1.211043

# The fit can be assessed on a different variable

    Code
      do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
    Output
           p_value      statistic test                
      [1,] 1.098726e-39 0.6723088 "Kolmogorov-Smirnov"
      [2,] 0            20.88503  "Cramér–von Mises"  
      [3,] 6e-06        "∞"       "Anderson-Darling"  

# The fit of a fully specified distribution can be assessed

    Code
      do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
    Output
           p_value     statistic test                
      [1,] 0.009159539 0.1641052 "Kolmogorov-Smirnov"
      [2,] 0.01300359  0.6939306 "Cramér–von Mises"  
      [3,] 0.01597629  3.469495  "Anderson-Darling"  

# Goodness-of-fit p-values can be bootstrapped

    Code
      do.call(rbind, table[["data"]])
    Output
           p_value statistic  test                
      [1,] 0.93    0.05071411 "Kolmogorov-Smirnov"
      [2,] 0.96    0.02965454 "Cramér–von Mises"  
      [3,] 0.98    0.1905067  "Anderson-Darling"  

