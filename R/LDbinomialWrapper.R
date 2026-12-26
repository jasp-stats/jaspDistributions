#
# Copyright (C) 2013-2025 University of Amsterdam
#
# This program is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 2 of the License, or
# (at your option) any later version.
#
# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

# This is a generated file. Don't change it!

#' Binomial
#'
#' Demonstration of the Binomial distribution.
#'
#' @param chiSquare, Displays the chi-square goodness of fit test
#'    Defaults to \code{FALSE}.
#' @param ecdf, Displays an empirical cumulative distribution plot of the selected variable.
#'    Defaults to \code{FALSE}.
#' @param estCDF, Displays an empirical cumulative distribution plot overlayed with the cumulative distribution function of the fitted distribution
#'    Defaults to \code{FALSE}.
#' @param estPMF, Displays a histogram of the selected variable overlayed with the probability density function of the fitted distribution
#'    Defaults to \code{FALSE}.
#' @param explanatoryText, Displays explanatory text
#'    Defaults to \code{FALSE}.
#' @param highlightDensity, Highlights the probability density on the probability density plot and cumulative distribution plot at specified values of x
#'    Defaults to \code{FALSE}.
#' @param highlightProbability, Highlights the probability in between the specified values of x in the density plot (area under the curve), and highlights the cumulative probability at the specified values in the cumulative distribution plot
#'    Defaults to \code{FALSE}.
#' @param histogram, Display a bar plot of the selected variable.
#'    Defaults to \code{FALSE}.
#' @param methodMLE, Estimates the parameters by the values in the domain at which the likelihood function is maximized. The likelihood function fixes the data argument (based on the selected variable) in the theoretical density function and views it as a function of the parameters. The optimization procedure is initialized with the values for the parameters entered under "Show Distribution".
#'    Defaults to \code{FALSE}.
#' @param min, Select the bounds of the ordered set to display: Density is highlighted at the lower and upper bounds, the probability is displayed for the specified interval.
#' @param min_x, Defines the limits of the x-axis of the probability density plot and cumulative distribution plot.
#' @param moments, Displays a table with the raw and central sample moments of the selected variable. Defaults to first 2 moments.
#'    Defaults to \code{FALSE}.
#' @param newVariableName, Specify the name of the variable. Once filled, creates a column with samples drawn from the specified distribution in the current data set.
#' @param parsSupportMoments, Displays the definition of parameters, the support of the random variable, and the moments of the theoretical distribution
#'    Defaults to \code{FALSE}.
#' @param plotCMF, Displays the cumulative distribution plot
#'    Defaults to \code{FALSE}.
#' @param plotPMF, Displays the probability mass plot
#'    Defaults to \code{TRUE}.
#' @param ppplot, Displays the probability-probability plot. The *x*-axis shows the theoretical value of the cumulative density function of the data points under the fitted distribution, the *y*-axis shows the empirical percentiles of the selected variable.
#'    Defaults to \code{FALSE}.
#' @param prob, probability of "success". This parameter can be freely estimated from the data.
#' @param qqplot, Displays the quantile-quantile plot. The *x*-axis shows the theoretical quantiles of the data points under the fitted distribution, the *y*-axis shows the empirical quantiles of the selected variable.
#'    Defaults to \code{FALSE}.
#' @param sampleSize, Specify the number of samples.
#' @param size, number of trials. This parameter is fixed when fitting the data.
#' @param summary, Displays a descriptive table of the selected variable.
#'    Defaults to \code{TRUE}.
#' @param ... options that are not an argument of this function: the options of an older version of the
#'   analysis, to be used together with `version`. They are upgraded to the options of this version.
#' @export
LDbinomial <- function(
          data = NULL,
          version = "1",
          biasCorrected = FALSE,
          chiSquare = FALSE,
          ciInterval = FALSE,
          ciIntervalInterval = 0.95,
          ecdf = FALSE,
          estCDF = FALSE,
          estPMF = FALSE,
          explanatoryText = FALSE,
          formulas = FALSE,
          highlightDensity = FALSE,
          highlightProbability = FALSE,
          histogram = FALSE,
          histogramBins = 30,
          max = 10,
          max_x = 10,
          methodMLE = FALSE,
          min = 0,
          min_x = 0,
          moments = FALSE,
          momentsUpTo = 2,
          newVariableName = "",
          outputEstimates = TRUE,
          outputSE = FALSE,
          parsSupportMoments = FALSE,
          plotCMF = FALSE,
          plotHeight = 320,
          plotPMF = TRUE,
          plotWidth = 480,
          ppPlotCi = FALSE,
          ppPlotCiLevel = 0.95,
          ppplot = FALSE,
          prob = 0.5,
          qqPlotCi = FALSE,
          qqPlotCiLevel = 0.95,
          qqplot = FALSE,
          sampleSize = 0,
          simulateNow = FALSE,
          size = 10,
          summary = TRUE,
          variable = list(types = list(), value = ""),
          ...) {

   options <- mget(setdiff(names(formals(sys.function())), "..."), envir = environment(), inherits = FALSE)
   options <- c(options, list(...))
   if (!all(nzchar(names(options))) || anyDuplicated(names(options)))
      stop("The extra options given to LDbinomial must be named, each name once.")
   if (...length() > 0L && missing(version))
      stop("LDbinomial has no option ", paste(names(list(...)), collapse = ", "), ". Options of an older version need the `version` they were written for.")
   options[["data"]] <- NULL
   options[["version"]] <- NULL


   if (!jaspBase::jaspResultsCalledFromJasp() && !is.null(data)) {
      jaspBase::storeDataSet(data)
   }

   optionsWithFormula <- c("variable")
   for (name in optionsWithFormula) {
      if ((name %in% optionsWithFormula) && inherits(options[[name]], "formula")) options[[name]] = jaspBase::jaspFormula(options[[name]], data)   }

   # Options not given in the call get their default from the form, which can depend on the other options.
   options <- options[names(options) %in% names(match.call())[-1L]]
   return(jaspBase::runWrappedAnalysis("jaspDistributions", "LDbinomial", "LDbinomial.qml", options, version, TRUE))
}