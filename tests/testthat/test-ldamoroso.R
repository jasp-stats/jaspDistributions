context("Discover Distributions - Amoroso")

options <- jaspTools::analysisOptions("LDamoroso")
options[["alpha"]] <- 3
options$andersonDarling <- TRUE
options$ciInterval <- TRUE
options$ciIntervalInterval <- 0.95
options$cramerVonMisses <- TRUE
options$estCDF <- TRUE
options$estPDF <- TRUE
options$highlightDensity <- TRUE
options$highlightProbability <- TRUE
options$histogram <- FALSE
options$kolmogorovSmirnov <- TRUE
options$methodMLE <- TRUE
options$newVariableName <- ""
options$outputEstimates <- TRUE
options$outputSE <- TRUE
options$parsSupportMoments <- TRUE
options$plotCDF <- TRUE
options$plotQF <- TRUE
options$ppplot <- TRUE
options$qqplot <- TRUE
options$qqPlotCi <- FALSE
options$qqPlotCiLevel <- 0.95
options$ppPlotCi <- FALSE
options$ppPlotCiLevel <- 0.95
options$variable <- "amoroso"
set.seed(1)
dataset <- data.frame(amoroso = jaspDistributions:::ramoroso(n = 100, a = options[["a"]], theta = options[["theta"]],
                                                           alpha = options[["alpha"]], beta = options[["beta"]]))
results <- jaspTools::runAnalysis("LDamoroso", dataset, options)

test_that("Descriptives table results match", {
  table <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_summary"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Estimated Parameters table results match", {
  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_estParametersTable"]]
  expectWaldIntervals(table, options[["ciIntervalInterval"]])
  # The endpoint allowance propagates the estimate and SE tolerances through the fixed interval formula.
  jaspTools::expect_snapshot_table(
    table, "estimated-parameters",
    columns = list(estimate = list(rtol = 3.6e-7),
                   lower = list(atol = 3.1e-6),
                   se = list(rtol = 9e-7),
                   upper = list(atol = 3.1e-6))
  )
})

test_that("Empirical vs. Theoretical CDF plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estCDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "empirical-vs-theoretical-cdf", dir="LDamoroso")
})

test_that("Histogram vs. Theoretical PDF plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estPDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-vs-theoretical-pdf", dir="LDamoroso")
})

test_that("Fit Statistics table results match", {
  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_fitStatisticsTable"]]
  estimates <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_estParametersTable"]][["data"]]
  par <- vapply(estimates, `[[`, numeric(1L), "estimate")
  fittedCdf <- function(x) pgamma(((x - par[1L]) / par[2L])^par[4L], shape = par[3L])
  ks <- stats::ks.test(dataset$amoroso, fittedCdf)
  statistic <- vapply(table[["data"]], `[[`, numeric(1L), "statistic")
  expect_equal(statistic[1L], unname(ks$statistic), tolerance = 1e-12)
  # Braun's adjustment uses ten equal-sized groups for this 100-observation fixture.
  p <- c(ks$p.value, 1 - goftest::pCvM(statistic[2L], n = 10L)^10L,
         1 - goftest::pAD(statistic[3L], n = 10L)^10L)
  expect_equal(vapply(table[["data"]], `[[`, numeric(1L), "p.value"), p, tolerance = 1e-12)
  jaspTools::expect_snapshot_table(
    table, "fit-statistics",
    columns = list(statistic = list(rtol = 2.8e-7), p.value = list(rtol = 2.1e-7))
  )
})

test_that("P-P plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_ppplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "p-p-plot", dir="LDamoroso")
})

test_that("Q-Q plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_qqplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "q-q-plot", dir="LDamoroso")
})

test_that("Cumulative Probability Plot matches", {
  plotName <- results[["results"]][["plotCDF"]][["collection"]][["plotCDF_cdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "cumulative-probability-plot", dir="LDamoroso")
})

test_that("Density Plot matches", {
  plotName <- results[["results"]][["plotPDF"]][["collection"]][["plotPDF_pdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "density-plot", dir="LDamoroso")
})

test_that("Quantile Plot matches", {
  plotName <- results[["results"]][["plotQF"]][["collection"]][["plotQF_qfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "quantile-plot", dir="LDamoroso")
})
