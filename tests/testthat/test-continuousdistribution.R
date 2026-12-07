testthat::context("Single distribution (ContinuousDistribution)")

normalParameters <- list(
  list(value = "mu",    mu    = 0, fixed = FALSE),
  list(value = "sigma", sigma = 1, fixed = FALSE)
)


testthat::test_that("Without a distribution, an empty parameter table is shown", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "complete")
  testthat::expect_identical(results[["results"]][["parameterTable"]][["title"]], "Parameters - no distribution selected")
  testthat::expect_length(results[["results"]][["parameterTable"]][["data"]], 0L)
})

testthat::test_that("A specified distribution is displayed", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma"
  options$parameters      <- list(
    list(value = "mu",    mu    = 1, fixed = FALSE),
    list(value = "sigma", sigma = 2, fixed = FALSE)
  )
  options$distributionTable           <- TRUE
  options$distributionTableBasedOn    <- "cdf"
  options$distributionTableCdfMin     <- 0.1
  options$distributionTableCdfMax     <- 0.9
  options$distributionTablePointCount <- 5
  options$pdfPlot <- TRUE
  options$cdfPlot <- TRUE
  options$qfPlot  <- TRUE
  options$distributionPlotHighlightDensity     <- list(list(value = "#", point = "1", color = "#E15759"))
  options$distributionPlotHighlightProbability <- list(list(value = "#", min = "-Inf", max = "0", color = "#4E79A7"))
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "complete")

  # nothing was estimated: all parameters with their specified values, without notes about estimation
  parameterTable <- results[["results"]][["parameterTable"]]
  testthat::expect_equal(sapply(parameterTable[["data"]], `[[`, "estimate"), c(1, 2))
  testthat::expect_length(parameterTable[["footnotes"]], 0L)

  table <- results[["results"]][["distributionTable"]][["data"]]
  cdf      <- sapply(table, `[[`, "cdf")
  quantile <- sapply(table, `[[`, "quantile")
  testthat::expect_equal(cdf,                          seq(0.1, 0.9, length.out = 5))
  testthat::expect_equal(quantile,                     qnorm(cdf, 1, 2))
  testthat::expect_equal(sapply(table, `[[`, "pdf"),   dnorm(quantile, 1, 2))
  testthat::expect_equal(sapply(table, `[[`, "ccdf"),  1 - cdf)

  plots <- results[["results"]][["distributionPlots"]][["collection"]]

  plotName <- plots[["distributionPlots_pdfPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "specified-pdf")

  plotName <- plots[["distributionPlots_cdfPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "specified-cdf")

  plotName <- plots[["distributionPlots_qfPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "specified-qf")
})

testthat::test_that("The distribution table can be based on manually specified quantiles", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution             <- "Normal"
  options$parametrization          <- "sigma"
  options$parameters               <- normalParameters
  options$distributionTable        <- TRUE
  options$distributionTableBasedOn <- "quantile"
  options$distributionTableType    <- "manual"
  # each row of a list needs its own key
  options$distributionTableQuantilePoints <- list(list(value = "#", point = "0"), list(value = "#2", point = "qnorm(0.975)"))
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  table <- results[["results"]][["distributionTable"]][["data"]]
  testthat::expect_equal(sapply(table, `[[`, "quantile"), c(0, qnorm(0.975)))
  testthat::expect_equal(sapply(table, `[[`, "cdf"),      c(0.5, 0.975))
  testthat::expect_equal(sapply(table, `[[`, "ccdf"),     c(0.5, 0.025))
})

testthat::test_that("The plot range can be set in quantiles or cumulative probabilities", {
  for (basedOn in c("quantile", "cdf")) {
    options <- jaspTools::analysisOptions("ContinuousDistribution")
    options$distribution                 <- "Normal"
    options$parametrization              <- "sigma"
    options$parameters                   <- normalParameters
    options$pdfPlot                      <- TRUE
    options$distributionPlotRangeBasedOn <- basedOn
    options$distributionPlotQuantileMin  <- -1
    options$distributionPlotQuantileMax  <- 4
    options$distributionPlotCdfMin       <- 0.2
    options$distributionPlotCdfMax       <- 0.999
    set.seed(1)
    results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

    plotName <- results[["results"]][["distributionPlots"]][["collection"]][["distributionPlots_pdfPlot"]][["data"]]
    plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
    jaspTools::expect_equal_plots(test = plot, name = paste0("range-", basedOn))
  }
})

testthat::test_that("A distribution without parameters is noted", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution <- "StandardNormal"
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  footnotes <- sapply(results[["results"]][["parameterTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_true("Distribution has no parameters." %in% footnotes)

  options$estimationVariable <- "contNormal"
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  footnotes <- sapply(results[["results"]][["parameterTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_true("Distribution has no parameters to estimate." %in% footnotes)
})

testthat::test_that("Parameters are estimated and the fit is assessed", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma2"
  options$parameters      <- list(
    list(value = "mu",     mu     = 0, fixed = FALSE),
    list(value = "sigma2", sigma2 = 1, fixed = FALSE)
  )
  options$estimationVariable   <- "contNormal"
  options$parameterUncertainty <- TRUE
  options$descriptivesTable    <- TRUE
  options$modelFitTable        <- TRUE
  options$goodnessOfFitTest    <- TRUE
  options$histogramPlot        <- TRUE
  options$ecdfPlot             <- TRUE
  options$qqPlot               <- TRUE
  options$qqPlotCi             <- TRUE
  options$ppPlot               <- TRUE
  options$ppPlotCi             <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "complete")

  # the bias-corrected estimates of the normal are the sample mean and variance
  descriptives   <- results[["results"]][["descriptivesTable"]][["data"]][[1]]
  parameterTable <- results[["results"]][["parameterTable"]]
  testthat::expect_equal(sapply(parameterTable[["data"]], `[[`, "estimate"), c(descriptives[["mean"]], descriptives[["sd"]]^2))
  testthat::expect_match(parameterTable[["footnotes"]][[1]][["text"]], "bias-corrected estimator", fixed = TRUE)
  snapshotTable <- do.call(rbind, parameterTable[["data"]])
  testthat::expect_snapshot(snapshotTable)

  statistics <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]]

  # AIC and BIC assume maximum likelihood estimates, which these are not
  modelFitTable <- statistics[["fitAssessment_statistics_modelFitTable"]]
  testthat::expect_identical(modelFitTable[["footnotes"]][[1]][["text"]], "AIC and BIC assume maximum likelihood estimates.")
  snapshotTable <- do.call(rbind, modelFitTable[["data"]])
  testthat::expect_snapshot(snapshotTable)

  snapshotTable <- do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
  testthat::expect_snapshot(snapshotTable)

  plots <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_plots"]][["collection"]]

  plotName <- plots[["fitAssessment_plots_histogramPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "fit-histogramplot")

  plotName <- plots[["fitAssessment_plots_ecdfPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "fit-ecdfplot")

  plotName <- plots[["fitAssessment_plots_qqPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "fit-qqplot")

  plotName <- plots[["fitAssessment_plots_ppPlot"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "fit-ppplot")
})

testthat::test_that("Fixed parameters are not estimated", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma"
  options$parameters      <- list(
    list(value = "mu",    mu    = 0, fixed = FALSE),
    list(value = "sigma", sigma = 2, fixed = TRUE)
  )
  options$estimationVariable <- "contNormal"
  options$descriptivesTable  <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  parameterTable <- results[["results"]][["parameterTable"]]
  testthat::expect_length(parameterTable[["data"]], 1L)
  testthat::expect_identical(parameterTable[["data"]][[1]][["name"]], "mean")
  testthat::expect_equal(parameterTable[["data"]][[1]][["estimate"]], results[["results"]][["descriptivesTable"]][["data"]][[1]][["mean"]])

  footnotes <- sapply(parameterTable[["footnotes"]], `[[`, "text")
  testthat::expect_true(any(startsWith(footnotes, "The following parameters were held constant:")))
})

testthat::test_that("Maximum likelihood with normal theory uncertainty works", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  for (space in c("unconstrained", "constrained")) {
    options <- jaspTools::analysisOptions("ContinuousDistribution")
    options$distribution    <- "Gamma"
    options$parametrization <- "theta"
    options$parameters      <- list(
      list(value = "alpha", alpha = 2, fixed = FALSE),
      list(value = "theta", theta = 1, fixed = FALSE)
    )
    options$estimationVariable                    <- "contGamma"
    options$parameterEstimator                    <- "maximumLikelihood"
    options$parameterUncertainty                  <- TRUE
    options$parameterUncertaintyMethod            <- "normalTheory"
    options$parameterUncertaintyNormalTheorySpace <- space
    set.seed(1)
    results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

    # maximum likelihood is the norm, so it is not noted
    parameterTable <- results[["results"]][["parameterTable"]]
    testthat::expect_length(parameterTable[["footnotes"]], 0L)
    snapshotTable <- do.call(rbind, parameterTable[["data"]])
    testthat::expect_snapshot(snapshotTable)
  }
})

testthat::test_that("The estimates can be optimized on the constrained parameter space", {
  estimates <- list()
  for (space in c("unconstrained", "constrained")) {
    options <- jaspTools::analysisOptions("ContinuousDistribution")
    options$distribution    <- "Gamma"
    options$parametrization <- "theta"
    options$parameters      <- list(
      list(value = "alpha", alpha = 2, fixed = FALSE),
      list(value = "theta", theta = 1, fixed = FALSE)
    )
    options$estimationVariable                  <- "contGamma"
    options$parameterEstimator                  <- "maximumLikelihood"
    options$parameterEstimatorOptimizationSpace <- space
    set.seed(1)
    results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

    estimates[[space]] <- sapply(results[["results"]][["parameterTable"]][["data"]], `[[`, "estimate")
  }

  testthat::expect_equal(estimates[["unconstrained"]], estimates[["constrained"]], tolerance = 1e-3)
})

testthat::test_that("Shifted distributions are estimated with maximum spacing", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution <- "ShiftedLogNormal"
  options$parameters   <- list(
    list(value = "mu",    mu    = 0, fixed = FALSE),
    list(value = "sigma", sigma = 1, fixed = FALSE),
    list(value = "shift", shift = 0, fixed = FALSE)
  )
  options$estimationVariable <- "contGamma"
  options$descriptivesTable  <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "complete")

  parameterTable <- results[["results"]][["parameterTable"]]
  testthat::expect_identical(parameterTable[["footnotes"]][[1]][["text"]], "Parameters estimated using the maximum spacing estimator.")

  # the shift is below the smallest observation
  shift <- parameterTable[["data"]][[3]][["estimate"]]
  testthat::expect_lt(shift, results[["results"]][["descriptivesTable"]][["data"]][[1]][["min"]])
})

testthat::test_that("Bootstrap uncertainty works", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Exponential"
  options$parametrization <- "lambda"
  options$parameters      <- list(list(value = "lambda", lambda = 1, fixed = FALSE))
  options$estimationVariable                   <- "Exp100(rate=1)"
  options$parameterUncertainty                 <- TRUE
  options$parameterUncertaintyMethod           <- "bootstrap"
  options$parameterUncertaintyBootstrapSamples <- 100
  options$setSeed                              <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "Distributions.csv", options)

  parameterTable <- results[["results"]][["parameterTable"]]
  row <- parameterTable[["data"]][[1]]
  testthat::expect_true(row[["lower"]] < row[["estimate"]] && row[["estimate"]] < row[["upper"]])

  footnotes <- sapply(parameterTable[["footnotes"]], `[[`, "text")
  testthat::expect_true(any(endsWith(footnotes, "valid parametric bootstrap samples, with percentile confidence intervals.")))

  # depends on bootstrapping - small differences possible
  testthat::skip_on_os(c("windows", "linux"))
  snapshotTable <- do.call(rbind, parameterTable[["data"]])
  testthat::expect_snapshot(snapshotTable)
})

testthat::test_that("The fit can be assessed on a different variable", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution          <- "Normal"
  options$parametrization       <- "sigma"
  options$parameters            <- normalParameters
  options$estimationVariable    <- "contNormal"
  options$fitAssessmentVariable <- "contGamma"
  options$descriptivesTable     <- TRUE
  options$modelFitTable         <- TRUE
  options$goodnessOfFitTest     <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  descriptives <- results[["results"]][["descriptivesTable"]][["data"]]
  testthat::expect_identical(sapply(descriptives, `[[`, "variable"), c("contNormal", "contGamma"))
  testthat::expect_identical(sapply(descriptives, `[[`, "role"),     c("Estimation", "Assessment"))

  statistics <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]]

  # out of sample: only the (predictive) log-likelihood
  modelFit <- statistics[["fitAssessment_statistics_modelFitTable"]][["data"]][[1]]
  testthat::expect_false(any(c("aic", "bic") %in% names(modelFit)))

  # the parameters were not estimated on the assessed variable, so the tests are for a simple null hypothesis
  snapshotTable <- do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
  testthat::expect_snapshot(snapshotTable)
})

testthat::test_that("The fit of a fully specified distribution can be assessed", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma"
  options$parameters      <- list(
    list(value = "mu",    mu    = 0, fixed = TRUE),
    list(value = "sigma", sigma = 1, fixed = TRUE)
  )
  options$estimationVariable <- "contNormal"
  options$modelFitTable      <- TRUE
  options$goodnessOfFitTest  <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  footnotes <- sapply(results[["results"]][["parameterTable"]][["footnotes"]], `[[`, "text")
  testthat::expect_true("Distribution has no parameters to estimate." %in% footnotes)

  statistics <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]]
  testthat::expect_equal(statistics[["fitAssessment_statistics_modelFitTable"]][["data"]][[1]][["n_par"]], 0)
  snapshotTable <- do.call(rbind, statistics[["fitAssessment_statistics_goodnessOfFitTest"]][["data"]])
  testthat::expect_snapshot(snapshotTable)
})

testthat::test_that("Goodness-of-fit p-values can be bootstrapped", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Exponential"
  options$parametrization <- "lambda"
  options$parameters      <- list(list(value = "lambda", lambda = 1, fixed = FALSE))
  options$estimationVariable                <- "Exp100(rate=1)"
  options$goodnessOfFitTest                 <- TRUE
  options$goodnessOfFitTestPValue           <- "bootstrap"
  options$goodnessOfFitTestBootstrapSamples <- 100
  options$setSeed                           <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "Distributions.csv", options)

  table <- results[["results"]][["fitAssessment"]][["collection"]][["fitAssessment_statistics"]][["collection"]][["fitAssessment_statistics_goodnessOfFitTest"]]
  testthat::expect_match(table[["footnotes"]][[1]][["text"]], "valid parametric bootstrap samples.", fixed = TRUE)

  # depends on bootstrapping - small differences possible
  testthat::skip_on_os(c("windows", "linux"))
  snapshotTable <- do.call(rbind, table[["data"]])
  testthat::expect_snapshot(snapshotTable)
})

testthat::test_that("Missing values are removed", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution       <- "Normal"
  options$parametrization    <- "sigma"
  options$parameters         <- normalParameters
  options$estimationVariable <- "debMiss30"
  options$descriptivesTable  <- TRUE
  set.seed(1)
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "complete")
  testthat::expect_equal(results[["results"]][["descriptivesTable"]][["data"]][[1]][["valid"]], 70)
})

testthat::test_that("Invalid table and plot settings give errors", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution    <- "Normal"
  options$parametrization <- "sigma"
  options$parameters      <- normalParameters

  # the range of the distribution table is reversed
  tableOptions <- options
  tableOptions$distributionTable       <- TRUE
  tableOptions$distributionTableCdfMin <- 0.9
  tableOptions$distributionTableCdfMax <- 0.1
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", tableOptions)
  table   <- results[["results"]][["distributionTable"]]
  testthat::expect_identical(table[["status"]], "error")
  testthat::expect_identical(table[["error"]][["errorMessage"]], "The start of the range must be smaller than its end.")

  # a cumulative probability outside [0, 1]
  tableOptions <- options
  tableOptions$distributionTable          <- TRUE
  tableOptions$distributionTableType      <- "manual"
  tableOptions$distributionTableCdfPoints <- list(list(value = "#", point = "1.5"))
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", tableOptions)
  testthat::expect_identical(results[["results"]][["distributionTable"]][["error"]][["errorMessage"]],
                             "Cumulative probabilities must be between 0 and 1.")

  # a highlighted probability with its limits reversed
  plotOptions <- options
  plotOptions$pdfPlot <- TRUE
  plotOptions$distributionPlotHighlightProbability <- list(list(value = "#", min = "1", max = "0", color = ""))
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", plotOptions)
  plot    <- results[["results"]][["distributionPlots"]][["collection"]][["distributionPlots_pdfPlot"]]
  testthat::expect_identical(plot[["status"]], "error")
  testthat::expect_identical(plot[["error"]][["errorMessage"]],
                             "The lower limit of each highlighted probability must not be larger than its upper limit.")

  # the range of the plots is reversed
  plotOptions <- options
  plotOptions$pdfPlot                      <- TRUE
  plotOptions$distributionPlotRangeBasedOn <- "quantile"
  plotOptions$distributionPlotQuantileMin  <- 2
  plotOptions$distributionPlotQuantileMax  <- -2
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", plotOptions)
  testthat::expect_identical(results[["results"]][["distributionPlots"]][["collection"]][["distributionPlots_pdfPlot"]][["error"]][["errorMessage"]],
                             "The start of the plot range must be smaller than its end.")
})

testthat::test_that("Invalid parameter values stop the analysis", {
  # the form allows any skew above -1, the distribution only up to 1
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution <- "SkewedGeneralizedT"
  options$parameters   <- list(
    list(value = "mu",     mu     = 0, fixed = FALSE),
    list(value = "sigma",  sigma  = 1, fixed = FALSE),
    list(value = "lambda", lambda = 2, fixed = FALSE),
    list(value = "p",      p      = 2, fixed = FALSE),
    list(value = "q",      q      = 2, fixed = FALSE)
  )
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "validationError")
  testthat::expect_match(results[["results"]][["errorMessage"]], "Could not create distribution SkewedGeneralizedT", fixed = TRUE)
})

testthat::test_that("Data outside the support stop the analysis", {
  options <- jaspTools::analysisOptions("ContinuousDistribution")
  options$distribution <- "Beta"
  options$parameters   <- list(
    list(value = "alpha", alpha = 2, fixed = FALSE),
    list(value = "beta",  beta  = 2, fixed = FALSE)
  )
  options$estimationVariable <- "contNormal"
  results <- jaspTools::runAnalysis("ContinuousDistribution", "test.csv", options)

  testthat::expect_identical(results[["status"]], "validationError")
  testthat::expect_match(results[["results"]][["errorMessage"]], "Could not fit distribution Beta", fixed = TRUE)
})
