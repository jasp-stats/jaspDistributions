context("Library: Normal distribution")

# This test file was auto-generated from a JASP example file.
# The JASP file is stored in the module's inst/examples/ folder.

test_that("LDgaussianunivariate results match", {

  # Run the R syntax of analysis 1 of the JASP example file on the data of the file
  jaspFile <- testthat::test_path("..", "..", "inst", "examples", "Normal distribution.jasp")
  set.seed(1)
  results <- jaspTools::runAnalysisSyntax(jaspFile = jaspFile, jaspDistributions::LDgaussianunivariate(
          data = NULL,
          version = "0.97.3",
          andersonDarling = TRUE,
          ciInterval = TRUE,
          cramerVonMisses = TRUE,
          ecdf = TRUE,
          estCDF = TRUE,
          estPDF = TRUE,
          highlightDensity = TRUE,
          highlightProbability = TRUE,
          histogram = TRUE,
          kolmogorovSmirnov = TRUE,
          methodMLE = TRUE,
          moments = TRUE,
          outputSE = TRUE,
          parsSupportMoments = TRUE,
          plotCDF = TRUE,
          plotQF = TRUE,
          ppplot = TRUE,
          qqplot = TRUE,
          shapiroWilk = TRUE,
          variable = ~ `Normal100(mu=0,sigma=1)`))

  plotName <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_ecdf"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-1_empirical-cumulative-distribution")

  plotName <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_histogram"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-2_histogram")

  table <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_moments"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.260724020272411, 1, -0.260724020272411, 0.0998071124931622,
     2, 0.167784127240172))

  table <- results[["results"]][["dataContainer"]][["collection"]][["dataContainer_summary"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(2.40161776050478, -0.260724020272411, -0.3041839236, -2.2146998871775,
     -0.3041839236, -0.3041839236, 1000, 0.316080716768164, 0.0999070195126765,
     "Normal100(mu=0,sigma=1)"))

  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_estParametersTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(-0.260724020272411, -0.280328500191074, "<unicode>", 0.00999035096946868,
     -0.241119540353748, 0.0998071124931638, 0.0916934297636449,
     "<unicode><unicode>", 0.00446350976345366, 0.109281729329883
    ))

  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estCDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-3_empirical-vs-theoretical-cdf")

  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_estPDF"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-4_histogram-vs-theoretical-pdf")

  table <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_fitStatisticsTable"]][["data"]]
  jaspTools::expect_equal_tables(table,
    list(3.51317555395312e-206, 0.486707898021307, "Kolmogorov-Smirnov",
     7.37e-10, 63.6892893495391, "Cram<unicode>r-von Mises", 3.7e-24,
     292.153920099185, "Anderson-Darling", 9.92804012141519e-51,
     0.34058561017033, "Shapiro-Wilk"))

  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_ppplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-5_p-p-plot")

  plotName <- results[["results"]][["mleContainer"]][["collection"]][["mleContainer_mleFitAssessment"]][["collection"]][["mleContainer_mleFitAssessment_qqplot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-6_q-q-plot")

  plotName <- results[["results"]][["plotCDF"]][["collection"]][["plotCDF_cdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-7_cumulative-probability-plot")

  plotName <- results[["results"]][["plotPDF"]][["collection"]][["plotPDF_pdfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-8_density-plot")

  plotName <- results[["results"]][["plotQF"]][["collection"]][["plotQF_qfPlot"]][["data"]]
  testPlot <- results[["state"]][["figures"]][[plotName]][["obj"]]
  jaspTools::expect_equal_plots(testPlot, "analysis-1_figure-9_quantile-plot")

})

