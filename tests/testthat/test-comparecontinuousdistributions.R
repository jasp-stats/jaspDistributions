testthat::context("Compare continuous distributions")

options <- jaspTools::analysisOptions("compareContinuousDistributions")
options$variable <- "contGamma"
options$distributions <- list(
  list(
    value           = "#",
    distribution    = "Normal",
    parametrization = "sigma",
    parameters      = list(
      list(value = "mu",    mu = 0,      fixed = FALSE),
      list(value = "sigma", sigma = 1.4, fixed = TRUE)
    )
  ),
  list(
    value           = "#2",
    distribution     = "Gamma",
    parametrization  = "theta",
    parameters = list(
      list(value = "alpha", alpha = 2, fixed = FALSE),
      list(value = "theta", theta = 1, fixed = FALSE)
    )
  ),
  list(
    value = "#3", distribution = "StandardNormal", parametrization = ""
  ),
  list(
    value           = "#4",
    distribution     = "Exponential",
    parametrization = "lambda",
    parameters = list(
      list(value = "lambda", lambda = 1, fixed = FALSE)
    )
  )
)
options$comparisonTableOrderBy <- "bic"
options$outputLimitTo <- 2
options$goodnessOfFit <- TRUE
options$goodnessOfFitBootstrap <- TRUE
options$goodnessOfFitBootstrapSamples <- 100L
options$empiricalPlots <- TRUE
options$empiricalPlotsCi <- TRUE
options$empiricalPlotsCiLevel <- 0.95
set.seed(1)
{
  withr::local_options(jaspLegacyKind = FALSE)
  results <- jaspTools::runAnalysis("compareContinuousDistributions", "test.csv", options)
}


testthat::test_that("Main comparison table works", {
  testthat::local_edition(3)
  withr::local_options(width = 200)
  table <- results[["results"]][["comparisonTable"]][["data"]]
  table <- do.call(rbind, table)
  testthat::expect_snapshot(table)
})

testthat::test_that("Per distribution output works", {
  testthat::local_edition(3)
  table <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_parameterEstimates"]][["data"]]
  expect_identical(lapply(table, `[`, c("key", "label", "name")),
                   list(list(key = "alpha", label = "\\(\\alpha\\)", name = "shape"),
                        list(key = "theta", label = "\\(\\theta\\)", name = "scale")))
  # Independent Gamma likelihood solution for contGamma in test.csv.
  expect_equal(vapply(table, `[[`, numeric(1L), "estimate"),
               c(1.901866272498606, 1.068929411918729), tolerance = 6e-7)

  plotName <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_empiricalPlots"]][["collection"]][["distributionResults1_empiricalPlots_hist"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "hist-plot")

  plotName <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_empiricalPlots"]][["collection"]][["distributionResults1_empiricalPlots_ecdf"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "ecdf-plot")

  plotName <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_empiricalPlots"]][["collection"]][["distributionResults1_empiricalPlots_pp"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  # DistributionS7 corrected the axis labels without changing its package version.
  upstreamPp <- DistributionS7::plot_pp(DistributionS7::Normal(mu = 0, sigma = 1), c(-1, 0, 1))
  upstreamLabels <- ggplot2::get_labs(upstreamPp)[c("x", "y")]
  expect_identical(ggplot2::get_labs(plot)[c("x", "y")], upstreamLabels)
  ppSnapshot <- if (identical(upstreamLabels$x, "Sample")) "pp-plot-sample-x" else "pp-plot"
  jaspTools::expect_equal_plots(test = plot, name = ppSnapshot)

  plotName <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_empiricalPlots"]][["collection"]][["distributionResults1_empiricalPlots_qq"]][["data"]]
  plot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(test = plot, name = "qq-plot")

  # depends on bootstrapping - small differences possible
  testthat::skip_on_os(c("windows", "linux"))
  table <- results[["results"]][["distributionResults1"]][["collection"]][["distributionResults1_goodnessOfFit"]][["data"]]
  testthat::expect_snapshot(table)
})

