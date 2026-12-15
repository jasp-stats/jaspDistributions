context("Discover Distributions - Normal")

options <- jaspTools::analysisOptions("LDgaussianunivariate")
options$.meta <- list(newVariableName = list(containsColumn = TRUE), variable = list(
  containsColumn = TRUE))
options$biasCorrected <- TRUE
options$andersonDarling <- TRUE
options$lillienfors <- TRUE
options$ciInterval <- TRUE
options$ciIntervalInterval <- 0.95
options$cramerVonMisses <- TRUE
options$ecdf <- TRUE
options$estCDF <- TRUE
options$estPDF <- TRUE
options$explanatoryText <- TRUE
options$highlightDensity <- TRUE
options$highlightProbability <- TRUE
options$histogram <- TRUE
options$kolmogorovSmirnov <- TRUE
options$methodMLE <- TRUE
options$moments <- TRUE
options$momentsUpTo <- 10
options$newVariableName <- ""
options$outputEstimates <- TRUE
options$outputSE <- TRUE
options$parsSupportMoments <- TRUE
options$plotCDF <- TRUE
options$plotQF <- TRUE
options$ppplot <- TRUE
options$qqplot <- TRUE
options$shapiroWilk <- TRUE
options$shapiroFrancia <- TRUE
options$qqPlotCi <- TRUE
options$qqPlotCiLevel <- 0.95
options$ppPlotCi <- TRUE
options$ppPlotCiLevel <- 0.95
options$summary <- TRUE
options$parametrization <- "sigma2"
options$variable <- "Normal100(mu=0,sigma=1)"
set.seed(1)
results <- jaspTools::runAnalysis("LDgaussianunivariate", "Distributions.csv", options)


test_that("Empirical Cumulative Distribution plot matches", {
  plotName <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_ecdf"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "empirical-cumulative-distribution")
})

test_that("Histogram plot matches", {
  plotName <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram")
})

test_that("Observed Moments table results match", {
  table <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_moments"]]
  jaspTools::expect_snapshot_table(table, "observed-moments")
})

test_that("Descriptives table results match", {
  table <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_summary"]]
  jaspTools::expect_snapshot_table(table, "descriptives")
})

test_that("Estimated Parameters table results match", {
  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_estParametersTable"]]
  jaspTools::expect_snapshot_table(table, "estimated-parameters")
})

test_that("Empirical vs. Theoretical CDF plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estCDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "empirical-vs-theoretical-cdf")
})

test_that("Histogram vs. Theoretical PDF plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estPDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "histogram-vs-theoretical-pdf")
})

test_that("Fit Statistics table results match", {
  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_fitStatisticsTable"]]
  jaspTools::expect_snapshot_table(table, "fit-statistics")
})

test_that("P-P plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_ppplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "p-p-plot")
})

test_that("Q-Q plot matches", {
  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_qqplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "q-q-plot")
})

test_that("Cumulative Probability Plot matches", {
  plotName <- results[["results"]][["plotCDF"]][["collection"]][["plotCDF_cdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "cumulative-probability-plot")
})

test_that("Density Plot matches", {
  plotName <- results[["results"]][["plotPDF"]][["collection"]][["plotPDF_pdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "density-plot")
})

test_that("Quantile Plot matches", {
  plotName <- results[["results"]][["plotQF"]][["collection"]][["plotQF_qfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "quantile-plot")
})




test_that("Shapiro tests are skipped with a footnote when there are more than 5000 observations", {
  options <- jaspTools::analysisOptions("LDgaussianunivariate")
  options$.meta <- list(newVariableName = list(containsColumn = TRUE), variable = list(
    containsColumn = TRUE))
  options$biasCorrected <- TRUE
  options$andersonDarling <- TRUE
  options$lillienfors <- TRUE
  options$ciInterval <- TRUE
  options$ciIntervalInterval <- 0.95
  options$cramerVonMisses <- TRUE
  options$ecdf <- TRUE
  options$estCDF <- TRUE
  options$estPDF <- TRUE
  options$explanatoryText <- TRUE
  options$highlightDensity <- TRUE
  options$highlightProbability <- TRUE
  options$histogram <- TRUE
  options$kolmogorovSmirnov <- TRUE
  options$methodMLE <- TRUE
  options$moments <- TRUE
  options$momentsUpTo <- 10
  options$newVariableName <- ""
  options$outputEstimates <- TRUE
  options$outputSE <- TRUE
  options$parsSupportMoments <- TRUE
  options$plotCDF <- TRUE
  options$plotQF <- TRUE
  options$ppplot <- TRUE
  options$qqplot <- TRUE
  options$shapiroWilk <- TRUE
  options$shapiroFrancia <- TRUE
  options$qqPlotCi <- TRUE
  options$qqPlotCiLevel <- 0.95
  options$ppPlotCi <- TRUE
  options$ppPlotCiLevel <- 0.95
  options$summary <- TRUE
  options$parametrization <- "sigma2"
  options$variable <- "x"
  set.seed(1)
  results <- jaspTools::runAnalysis("LDgaussianunivariate", data.frame(x = rnorm(5001)), options)

  jaspTools::expect_equal_tables(
    results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_fitStatisticsTable"]],
    list("FALSE", "Julian Faraway, George Marsaglia, John Marsaglia and Adrian Baddeley (2017). goftest: Classical Goodness-of-Fit Tests for Univariate Distributions. R package version 1.1-1. https://CRAN.R-project.org/package=goftest",
	 0.813040483757877, 0.00899634190923732, "Kolmogorov-Smirnov",
	 0.443248134079255, 0.054780510960245, "Cram<unicode>r-von Mises",
	 0.468647711038442, 0.351644080447841, "Anderson-Darling", 0.421453480151086,
	 0.00899634190923748, "Lilliefors", 0, "", "", "Shapiro-Wilk",
	 0, "", "", "Shapiro-Francia", "statistic", 31, "shapiroWilk",
	 0, "Test not computed: the variable has more than 5000 observations (n = 5001).",
	 "mleContainer_mleFitAssessment_fitStatisticsTable", "FALSE",
	 "test", "Test", "string", "sf:4;dp:3", "statistic", "Statistic",
	 "number", "dp:3;p:.001", "p.value", "p", "pvalue", "complete",
	 "Fit Statistics")
  )
})
