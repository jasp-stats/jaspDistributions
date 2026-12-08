testthat::context("Single distribution (ContinuousDistribution) -- Verification")

# The snapshots were verified by hand.

for (parametrization in c("sigma", "sigma2", "tau")) {
  testthat::test_that(paste0("Normal distribution estimates with exact intervals match (", parametrization, ")"), {
    testthat::local_edition(3)
    withr::local_options(width = 200)
    options <- jaspTools::analysisOptions("ContinuousDistribution")
    options$distribution    <- "Normal"
    options$parametrization <- parametrization
    options$parameters      <- list(list(value = "mu", mu = 0, fixed = FALSE), list(value = parametrization, fixed = FALSE))
    options$parameters[[2]][[parametrization]] <- 1
    options$estimationVariable   <- "Normal10(mu=0,sigma=1)"
    options$parameterUncertainty <- TRUE
    set.seed(1)
    results <- jaspTools::runAnalysis("ContinuousDistribution", "Distributions.csv", options)

    table <- results[["results"]][["parameterTable"]][["data"]]
    testthat::expect_snapshot(do.call(rbind, table))
  })
}


testthat::test_that("Normal distribution variance SE matches", {
  # See also jaspDistributions commit defe8ee (#287): the standard errors of sigma^2 and tau were too small
  # by a factor sqrt(n) in the former Gaussian analysis.
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma2"
  options$parameters      <- list(list(value = "mu", mu = 0, fixed = FALSE), list(value = "sigma2", sigma2 = 1, fixed = FALSE))
  options$estimationVariable   <- "Normal100(mu=0,sigma=1)"
  options$parameterUncertainty <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "Distributions.csv", options)
  table <- results[["results"]][["parameterTable"]][["data"]]
  testthat::expect_snapshot(do.call(rbind, table))
})


testthat::test_that("Wald distribution Mle matches", {
  # Examples taken from Folks & Chhikara (1975). The Inverse Gaussian Distribution and its Statistical Application -- A review. 
  testthat::local_edition(3)
  withr::local_options(width = 200)
  data <- list(
    shelflife = c(24, 24, 26, 26, 32, 32, 33, 33, 33, 35, 41, 42, 43, 47, 48, 48, 48, 50, 52, 54, 55, 57, 57, 57, 57, 61),
    toughness = c(54.4, 62.6, 63.2, 67.0, 70.2, 70.5, 70.6, 71.4, 71.8, 74.1, 74.1, 74.3, 78.8, 81.8, 83.0, 84.4, 85.3, 86.9, 87.3)
  )
  
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Wald"
  options$parametrization <- "mu"
  options$parameters      <- list(list(value = "mu", mu = 1, fixed = FALSE), list(value = "lambda", lambda = 1, fixed = FALSE))
  options$estimationVariable   <- "x"
  options$parameterUncertainty <- TRUE
  options$ppPlot <- TRUE
  options$goodnessOfFitTest <- TRUE
  options$pdfPlot <- FALSE
  for (name in names(data)) {
    set.seed(1)
    results <- jaspTools::runAnalysis("ContinuousDistribution", data.frame(x = data[[name]]), options)
    
    table <- results[["results"]][["parameterTable"]][["data"]]
    testthat::expect_snapshot(do.call(rbind, table))
  
    plots    <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_plots"]][["collection"]]
    plotName <- plots[["fitAssessment_plots_ppPlot"]][["data"]]
    plot     <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(test = plot, name = sprintf("verified-wald-%s", name))
  }
})

testthat::test_that("Sinh-arcsinh distribution MLE matches", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  # Data: Body mass index of 102 male and 100 female athletes of the Australian Institute of Sport, courtesy of
  # R. Telford and R. Cunningham, made public by Cook & Weisberg (1994), An Introduction to Regression Graphics;
  # copied from sn::ais$BMI. 
  # Reference fit: Pewsey (2018), TEST 27:147-172, Table 2 (SASN):
  # mu = 22.16, sigma = 1.74, epsilon = 0.21, delta = 0.76, max. log-likelihood = -488.33
  bmi <- c(
    20.56, 20.67, 21.86, 21.88, 18.96, 21.04, 21.69, 20.62, 22.64, 
    19.44, 25.75, 21.2, 22.03, 25.44, 22.63, 21.86, 22.27, 21.27, 
    23.47, 23.19, 23.17, 24.54, 22.96, 19.76, 23.36, 22.67, 24.24, 
    24.21, 20.46, 20.81, 20.17, 23.06, 24.4, 23.97, 22.62, 19.16, 
    21.15, 21.4, 21.03, 21.77, 21.38, 21.47, 24.45, 22.63, 22.8, 
    23.58, 20.06, 23.01, 24.64, 18.26, 24.47, 23.99, 26.24, 20.04, 
    25.72, 25.64, 19.87, 23.35, 22.42, 20.42, 22.13, 25.17, 23.72, 
    21.28, 20.87, 19, 22.04, 20.12, 21.35, 28.57, 26.95, 28.13, 26.85, 
    25.27, 31.93, 16.75, 19.54, 20.42, 22.76, 20.12, 22.35, 19.16, 
    20.77, 19.37, 22.37, 17.54, 19.06, 20.3, 20.15, 25.36, 22.12, 
    21.25, 20.53, 17.06, 18.29, 18.37, 18.93, 17.79, 17.05, 20.31, 
    22.46, 23.88, 23.68, 23.15, 22.32, 24.02, 23.29, 25.11, 22.81, 
    26.25, 21.38, 22.52, 26.73, 23.57, 25.84, 24.06, 23.85, 25.09, 
    23.84, 25.31, 19.69, 26.07, 25.5, 23.69, 26.79, 25.61, 25.06, 
    24.93, 22.96, 20.69, 23.97, 24.64, 25.93, 23.69, 25.38, 22.68, 
    23.36, 22.44, 22.57, 19.81, 21.19, 20.39, 21.12, 21.89, 29.97, 
    27.39, 23.11, 21.75, 20.89, 22.83, 22.02, 20.07, 20.15, 21.24, 
    19.63, 23.58, 21.65, 25.17, 23.25, 32.52, 22.59, 30.18, 34.42, 
    21.86, 23.99, 24.81, 21.68, 21.04, 23.12, 20.76, 23.13, 22.35, 
    22.28, 23.55, 19.85, 26.51, 24.78, 33.73, 30.18, 23.31, 24.51, 
    25.37, 23.67, 24.28, 25.82, 21.93, 23.38, 23.07, 25.21, 23.25, 
    22.93, 26.86, 21.26, 25.43, 24.54, 27.79, 23.58, 27.56, 23.76, 
    22.01, 22.34, 21.07)
  
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Shash"
  options$parametrization <- "default"
  options$parameters      <- list(
    list(value = "mu",      mu = 0,      fixed = FALSE), 
    list(value = "sigma",   lambda = 1,  fixed = FALSE),
    list(value = "epsilon", epsilon = 0, fixed = FALSE),
    list(value = "delta",   delta = 1,   fixed = FALSE)
    )
  options$estimationVariable   <- "bmi"
  options$parameterUncertainty <- TRUE
  options$modelFitTable <- TRUE
  options$pdfPlot <- FALSE

  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", data.frame(bmi = bmi), options)
  
  table <- results[["results"]][["parameterTable"]][["data"]]
  parameterTable <- do.call(rbind, table)
  testthat::expect_snapshot(parameterTable)

  table <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]][["fitAssessment_statistics_modelFitTable"]][["data"]]
  modelFitTable <- do.call(rbind, table)
  testthat::expect_snapshot(modelFitTable)

})