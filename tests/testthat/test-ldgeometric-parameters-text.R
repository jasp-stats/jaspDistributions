context("Discover Distributions - Geometric, parameters, support and moments text")

options <- jaspTools::analysisOptions("LDgeometric")
options$parsSupportMoments <- TRUE
options$plotPMF <- FALSE
options$variable <- "geometric"

results <- jaspTools::runAnalysis("LDgeometric",
                                  data.frame(geometric = c(0, 1, 2, 0, 3, 1)),
                                  options)

text <- results[["results"]][["parsSupportMoments"]][["text"]]

test_that("Geometric parameters, support and moments text describes the geometric distribution", {
  expect_match(text, "probability of success: p ∈ ℝ: 0 < p ≤ 1", fixed = TRUE)
  expect_match(text, "x ∈ {0, 1, 2, ...}", fixed = TRUE)
  expect_match(text, "E(X) = (1-p)/p", fixed = TRUE)
  expect_match(text, "Var(X) = (1-p)/p<sup>2</sup>", fixed = TRUE)
})

test_that("Geometric parameters, support and moments text no longer shows the hypergeometric text", {
  expect_no_match(text, "K/N", fixed = TRUE)
  expect_no_match(text, "population", fixed = TRUE)
  expect_no_match(text, "draws", fixed = TRUE)
})

test_that("Geometric moments in the text are those of stats::dgeom (failures before the first success)", {
  # worked out from dgeom itself: sum over x = 0, 1, ..., 2000 for p = 0.25
  p <- 0.25
  x <- 0:2000
  mean <- sum(x * dgeom(x, p))
  variance <- sum((x - mean)^2 * dgeom(x, p))
  expect_equal(mean, (1 - p) / p)         # 3
  expect_equal(variance, (1 - p) / p^2)   # 12
})
