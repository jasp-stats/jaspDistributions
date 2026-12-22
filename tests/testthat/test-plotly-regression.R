context("Interactive plotly plot conversion regressions")

test_that("LDbinomial estCDF and discrete plots convert to plotly JSON without errors", {
  options <- jaspTools::analysisOptions("LDbinomial")
  options$.meta <- list(newVariableName = list(containsColumn = TRUE), variable = list(containsColumn = TRUE))
  options$ecdf <- TRUE
  options$estCDF <- TRUE
  options$estPMF <- TRUE
  options$histogram <- TRUE
  options$methodMLE <- TRUE
  options$plotCMF <- TRUE
  options$ppplot <- TRUE
  options$qqplot <- TRUE
  options$variable <- "Binom10(p=0.5,n=10)"
  set.seed(1)
  results <- jaspTools::runAnalysis("LDbinomial", "Distributions.csv", options)
  expect_equal(results[["status"]], "complete")

  figs <- results[["state"]][["figures"]]
  expect_true(length(figs) > 0)
  for (nm in names(figs)) {
    json <- jaspGraphs:::convertGgplotToPlotly(figs[[nm]][["obj"]], returnJSON = TRUE)
    expect_false(inherits(json, "try-error"), info = paste("Failed plotly conversion for", nm))
  }
})

test_that("LDgaussianunivariate plots including ppplot CI convert to plotly JSON without errors", {
  options <- jaspTools::analysisOptions("LDgaussianunivariate")
  options$.meta <- list(newVariableName = list(containsColumn = TRUE), variable = list(containsColumn = TRUE))
  options$ecdf <- TRUE
  options$estCDF <- TRUE
  options$estPDF <- TRUE
  options$histogram <- TRUE
  options$highlightDensity <- TRUE
  options$highlightProbability <- TRUE
  options$methodMLE <- TRUE
  options$plotCDF <- TRUE
  options$plotPDF <- TRUE
  options$plotQF <- TRUE
  options$ppPlotCi <- TRUE
  options$ppPlotCiLevel <- 0.95
  options$ppplot <- TRUE
  options$qqPlotCi <- TRUE
  options$qqPlotCiLevel <- 0.95
  options$qqplot <- TRUE
  options$variable <- "Normal100(mu=0,sigma=1)"
  set.seed(1)
  results <- jaspTools::runAnalysis("LDgaussianunivariate", "Distributions.csv", options)
  expect_equal(results[["status"]], "complete")

  figs <- results[["state"]][["figures"]]
  expect_true(length(figs) > 0)
  for (nm in names(figs)) {
    json <- jaspGraphs:::convertGgplotToPlotly(figs[[nm]][["obj"]], returnJSON = TRUE)
    expect_false(inherits(json, "try-error"), info = paste("Failed plotly conversion for", nm))
  }
})

test_that("estPDF plotly curve preserves fitted parameters instead of defaulting to N(0, 1)", {
  x <- c(10, 12, 14, 16, 18)
  estParams <- list(mean = 14, sd = 2)
  pdfPlot <- new.env(parent = emptyenv())
  jaspDistributions:::.ldFillEstPDFPlot(pdfPlot, estParams, list(pdfFun = stats::dnorm, variable = "x"), x)
  pl <- jaspGraphs:::convertGgplotToPlotly(pdfPlot$plotObject, returnJSON = FALSE)
  expect_false(inherits(pl, "try-error"))
  # Histogram is trace 1, fitted PDF line is trace 2
  expect_equal(max(pl$x$data[[2]]$y), stats::dnorm(14, mean = 14, sd = 2), tolerance = 1e-4)
})
