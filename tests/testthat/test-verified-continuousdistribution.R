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