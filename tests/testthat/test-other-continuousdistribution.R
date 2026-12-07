testthat::context("Single distribution (ContinuousDistribution) - all distributions")

distributions <- list(
  # unbounded
  Normal                     = list(parametrization = "sigma",  parameters = list(mu = 0, sigma = 1)),
  StandardNormal             = list(parametrization = "",       parameters = list()),
  StandardT                  = list(parametrization = "",       parameters = list(nu = 5)),
  StudentT                   = list(parametrization = "",       parameters = list(nu = 5, mu = 0, sigma = 1)),
  NoncentralT                = list(parametrization = "",       parameters = list(nu = 5, kappa = 0)),
  NoncentralStudentT         = list(parametrization = "",       parameters = list(nu = 5, kappa = 0, mu = 0, sigma = 1)),
  Cauchy                     = list(parametrization = "",       parameters = list(mu = 0, sigma = 1)),
  Gumbel                     = list(parametrization = "",       parameters = list(mu = 0, beta = 1)),
  Laplace                    = list(parametrization = "",       parameters = list(mu = 0, beta = 1)),
  Logistic                   = list(parametrization = "",       parameters = list(mu = 0, sigma = 1)),
  SkewedGeneralizedT         = list(parametrization = "",       parameters = list(mu = 0, sigma = 1, lambda = 0, p = 2, q = 2)),
  SymmetricGeneralizedNormal = list(parametrization = "",       parameters = list(mu = 0, alpha = 1, beta = 2)),
  SkewNormal                 = list(parametrization = "",       parameters = list(xi = 0, omega = 1, alpha = 0)),
  SkewCauchy                 = list(parametrization = "",       parameters = list(xi = 0, omega = 1, alpha = 0)),
  SkewT                      = list(parametrization = "",       parameters = list(xi = 0, omega = 1, alpha = 0, nu = 5)),
  Shash                      = list(parametrization = "",       parameters = list(mu = 0, sigma = 1, epsilon = 0, delta = 1)),
  # bounded, fixed support
  Beta                       = list(parametrization = "",       parameters = list(alpha = 2, beta = 2)),
  BetaPrime                  = list(parametrization = "",       parameters = list(alpha = 2, beta = 2)),
  CentralF                   = list(parametrization = "",       parameters = list(nu1 = 5, nu2 = 5)),
  NoncentralF                = list(parametrization = "",       parameters = list(nu1 = 5, nu2 = 5, kappa = 1)),
  ChiSquared                 = list(parametrization = "",       parameters = list(nu = 5)),
  NoncentralChiSquared       = list(parametrization = "",       parameters = list(nu = 5, kappa = 1)),
  Exponential                = list(parametrization = "lambda", parameters = list(lambda = 1)),
  Gamma                      = list(parametrization = "theta",  parameters = list(alpha = 2, theta = 1)),
  InverseGamma               = list(parametrization = "theta",  parameters = list(alpha = 2, theta = 1)),
  Gompertz                   = list(parametrization = "",       parameters = list(eta = 1, beta = 1)),
  LogLogistic                = list(parametrization = "mu",     parameters = list(mu = 0, sigma = 1)),
  LogNormal                  = list(parametrization = "",       parameters = list(mu = 0, sigma = 1)),
  Wald                       = list(parametrization = "mu",     parameters = list(mu = 1, lambda = 1)),
  Weibull                    = list(parametrization = "",       parameters = list(shape = 2, scale = 1)),
  # bounded, support depends on the parameters
  Amoroso                    = list(parametrization = "",       parameters = list(a = 0, theta = 1, alpha = 2, beta = 1)),
  # the bounds of the stretched beta are not estimated (as in Compare Distributions)
  StretchedBeta              = list(parametrization = "",       parameters = list(alpha = 2, beta = 2, min = 0, max = 1), fixed = c("min", "max")),
  Frechet                    = list(parametrization = "",       parameters = list(alpha = 2, sigma = 1, theta = 0)),
  Pareto                     = list(parametrization = "",       parameters = list(alpha = 2, beta = 1)),
  Triangular                 = list(parametrization = "",       parameters = list(a = 0, b = 1, c = 0.5)),
  Uniform                    = list(parametrization = "",       parameters = list(min = 0, max = 1)),
  # shifted
  ShiftedExponential         = list(parametrization = "lambda", parameters = list(lambda = 1, shift = 0)),
  ShiftedLogNormal           = list(parametrization = "",       parameters = list(mu = 0, sigma = 1, shift = 0)),
  ShiftedGamma               = list(parametrization = "theta",  parameters = list(alpha = 2, theta = 1, shift = 0)),
  ShiftedInverseGamma        = list(parametrization = "theta",  parameters = list(alpha = 2, theta = 1, shift = 0)),
  ShiftedLogLogistic         = list(parametrization = "mu",     parameters = list(mu = 0, sigma = 1, shift = 0)),
  ShiftedWald                = list(parametrization = "mu",     parameters = list(mu = 1, lambda = 1, shift = 0)),
  ShiftedWeibull             = list(parametrization = "",       parameters = list(shape = 2, scale = 1, shift = 0))
)

for (name in names(distributions)) {
  testthat::test_that(paste("Distribution", name, "can be specified and fitted"), {
    specification <- distributions[[name]]
    fixed         <- specification[["fixed"]] %||% character(0)

    # the data are drawn from the distribution with the default parameter values
    parameters <- specification[["parameters"]]
    parameters[fixed] <- lapply(parameters[fixed], DistributionS7::fixed)
    distribution <- do.call(getExportedValue("DistributionS7", name), parameters)
    set.seed(1)
    data <- data.frame(x = DistributionS7::rng(distribution, 200))

    options <- jaspTools::analysisOptions("ContinuousDistribution")
    options$distribution       <- name
    options$parametrization    <- specification[["parametrization"]]
    options$parameters         <- lapply(names(specification[["parameters"]]), function(parameter) {
      row <- list(value = parameter, fixed = parameter %in% fixed)
      row[[parameter]] <- specification[["parameters"]][[parameter]]
      row
    })
    options$estimationVariable <- "x"
    options$pdfPlot            <- TRUE
    options$modelFitTable      <- TRUE
    results <- jaspTools::runAnalysis("ContinuousDistribution", data, options)

    testthat::expect_identical(results[["status"]], "complete", info = results[["results"]][["errorMessage"]])

    parameterTable <- results[["results"]][["parameterTable"]]
    testthat::expect_identical(parameterTable[["status"]], "complete")

    estimates <- vapply(parameterTable[["data"]], `[[`, numeric(1), "estimate")
    testthat::expect_length(estimates, DistributionS7::nfree(distribution))
    testthat::expect_true(all(is.finite(estimates)))

    modelFit <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]][["fitAssessment_statistics_modelFitTable"]]
    testthat::expect_identical(modelFit[["status"]], "complete")
    testthat::expect_true(is.finite(modelFit[["data"]][[1]][["log_lik"]]))

    pdfPlot <- results[["results"]][["distributionPlots"]][["collection"]][["distributionPlots_pdfPlot"]]
    testthat::expect_identical(pdfPlot[["status"]], "complete")
  })
}
