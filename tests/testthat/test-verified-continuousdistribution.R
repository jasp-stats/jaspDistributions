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