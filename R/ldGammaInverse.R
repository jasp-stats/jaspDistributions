#
# Copyright (C) 2013-2020 University of Amsterdam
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

LDgammaInverseInternal <- function(jaspResults, dataset, options, state=NULL){
  options <- .recodeOptionsLDgammaInverse(options)

  #### Show gammaInverse section ----
  .ldShowDistribution(jaspResults = jaspResults, options = options, name = gettext("inverse gamma distribution"),
                      parSupportMoments = .ldGammaInverseParsSupportMoments,
                      formulaPDF        = .ldFormulaGammaInversePDF,
                      formulaCDF        = .ldFormulaGammaInverseCDF,
                      formulaQF         = .ldFormulaGammaInverseQF)

  #### Generate and Display data section ----
  # simulate and read data
  .simulateData(jaspResults, options)

  ready <- options[['variable']] != ""
  errors <- FALSE
  if(ready){
    variable <- dataset[[options[['variable']]]]
    variable <- variable[!is.na(variable)]
    errors <- .hasErrors(dataset, type = c("observations", "variance", "infinity", "limits"),
                         observations.amount = "<2",
                         limits.min = options$support$min, limits.max = options$support$max,
                         exitAnalysisIfErrors = FALSE)
  }

  # overview of the data
  .ldDescriptives(jaspResults, variable, options, ready, errors, "continuous")

  #### Fit data and assess fit ----
  .ldMLE(jaspResults, variable, options, ready, errors, .ldFillGammaInverseEstimatesTable)

  return()
}

### options ----
.recodeOptionsLDgammaInverse <- function(options){
  if(options$parametrization == "scale"){
    options$rate <- 1/options$par2
  } else if(options$parametrization == "mean"){
    options$rate <- options$shape / options$par2
  } else {
    options$rate <- options$par2
  }

  options[['parValNames']] <- c("shape", "par2")

  options[['pars']]   <- list(shape = options[['shape']], rate = options[['rate']])
  options[['pdfFun']] <- dinvgamma
  options[['cdfFun']] <- pinvgamma
  options[['qFun']]   <- qinvgamma
  options[['rFun']]   <- rinvgamma

  options[['distNameInR']] <- "invgamma"

  options <- .ldOptionsDeterminePlotLimits(options)

  options$support <- list(min = 0, max = Inf)
  options$lowerBound <- c(0, 0)
  options$upperBound <- c(Inf, Inf)

  options$transformations <- c(shape = "shape", scale = "1/rate",  rate = "rate", mean = "shape/rate")

  options
}

### text fill functions -----
.ldGammaInverseParsSupportMoments <- function(jaspResults, options){
  if(options$parsSupportMoments && is.null(jaspResults[['parsSupportMoments']])){
    pars <- list()
    pars[[1]] <- switch(options[['parametrization']],
                        scale = gettextf("shape: %s", "k \u2208 \u211D<sup>+</sup>"),
                        mean  = gettextf("shape: %s", "k \u2208 \u211D<sup>+</sup>"),
                                gettextf("shape: %s", "&alpha; \u2208 \u211D<sup>+</sup>"))
    pars[[2]] <- switch(options[['parametrization']],
                        scale = gettextf("scale of reciprocal variable: %s", "&theta; \u2208 \u211D<sup>+</sup>"),
                        mean  = gettextf("mean of reciprocal variable: %s",  "&mu; \u2208 \u211D<sup>+</sup>"),
                                gettextf("rate of reciprocal variable: %s",  "&beta; \u2208 \u211D<sup>+</sup>"))

    support <- "x \u2208 \u211D<sup>+</sup>"

    moments <- .ldGammaInverseMoments(options)

    jaspResults[['parsSupportMoments']] <- .ldParsSupportMoments(pars, support, moments, dependencies = "shape")
  }
}

# Parameters in this form describe Y = 1/X ~ Gamma(shape, rate).
.ldGammaInverseMoments <- function(options) {
  expectation <- if (options[["shape"]] <= 1) {
    "&infin;"
  } else {
    switch(options[["parametrization"]],
           scale = "1 / [(k-1) &middot; &theta;]",
           mean  = "k / [(k-1) &middot; &mu;]",
                   "&beta; / (&alpha;-1)")
  }
  variance <- if (options[["shape"]] <= 1) {
    gettext("undefined")
  } else if (options[["shape"]] <= 2) {
    "&infin;"
  } else {
    switch(options[["parametrization"]],
           scale = "1 / [(k-1)<sup>2</sup> &middot; (k-2) &middot; &theta;<sup>2</sup>]",
           mean  = "k<sup>2</sup> / [(k-1)<sup>2</sup> &middot; (k-2) &middot; &mu;<sup>2</sup>]",
                   "&beta;<sup>2</sup> / [(&alpha;-1)<sup>2</sup> &middot; (&alpha;-2)]")
  }
  return(list(expectation = expectation, variance = variance))
}

.ldGammaInverseFormulaParameters <- function(options) {
  shape <- if (options[["parametrization"]] == "rate") "&alpha;" else "k"
  rate <- switch(options[["parametrization"]],
                 scale = "1/&theta;",
                 mean  = "k/&mu;",
                         "&beta;")
  return(list(shape = shape, rate = rate))
}

.ldFormulaGammaInversePDF <- function(options) {
  parameters <- .ldGammaInverseFormulaParameters(options)
  return(sprintf(paste0("<MATH>f(x) = (%1$s)<sup>%2$s</sup> / &Gamma;(%2$s) &times; ",
                        "x<sup>-%2$s-1</sup> &times; exp[-(%1$s)/x], x &gt; 0</MATH>"),
                 parameters[["rate"]], parameters[["shape"]]))
}

.ldFormulaGammaInverseCDF <- function(options) {
  parameters <- .ldGammaInverseFormulaParameters(options)
  return(sprintf("<MATH>F(x) = &Gamma;(%2$s, (%1$s)/x) / &Gamma;(%2$s), x &gt; 0</MATH>",
                 parameters[["rate"]], parameters[["shape"]]))
}

.ldFormulaGammaInverseQF <- function(options) {
  parameters <- .ldGammaInverseFormulaParameters(options)
  return(sprintf("<MATH>Q(p) = 1 / Q<sub>&Gamma;</sub>(1-p; %2$s, %1$s)</MATH>",
                 parameters[["rate"]], parameters[["shape"]]))
}

#### Table functions ----

.ldFillGammaInverseEstimatesTable <- function(table, results, options, ready){
  if(!ready) return()
  if(is.null(results)) return()
  if(is.null(table)) return()

  par1 <- c(shape = c(scale = "k", rate = "\u03B1", mean = "k")[[options$parametrization]])
  par2 <- c(scale = "\u03B8", rate = "\u03B2", mean = "\u03BC")[options$parametrization]
  res <- results$structured
  res <- res[res$par %in% names(c(par1, par2)),]
  res$parName <- c(par1, par2)

  if(results$fitdist$convergence != 0){
    table$addFootnote(gettext("The optimization did not converge, try adjusting the parameter values."), symbol = gettext("<i>Warning.</i>"))
  }
  if(!is.null(results$fitdist$optim.message)){
    table$addFootnote(results$fitdist$message, symbol = gettext("<i>Warning.</i>"))
  }

  table$setData(res)

  return()
}

#### Distribution functions ----
dinvgamma <- function(x, shape, rate = 1, scale = 1/rate, log = FALSE) {
  if (missing(rate) && !missing(scale))
    rate <- 1/scale

  xx <- 1/x
  out <- ifelse(is.infinite(xx), -Inf, dgamma(1/x, shape, rate, log = TRUE) - 2 * log(x))
  if (log)
    return(out)
  exp(out)
}

pinvgamma <- function (q, shape, rate = 1, scale = 1/rate, lower.tail = TRUE, log.p = FALSE) {
  if (missing(rate) && !missing(scale))
    rate <- 1/scale
  pgamma(1/q, shape, rate, lower.tail = !lower.tail, log.p = log.p)
}

qinvgamma <- function (p, shape, rate = 1, scale = 1/rate, lower.tail = TRUE, log.p = FALSE) {
  if (missing(rate) && !missing(scale))
    rate <- 1/scale
  1/qgamma(p, shape, rate, lower.tail = !lower.tail, log.p = log.p)
}

rinvgamma <- function (n, shape, rate = 1, scale = 1/rate) {
  if (missing(rate) && !missing(scale))
    rate <- 1/scale
  1/rgamma(n, shape = shape, rate = rate)
}
