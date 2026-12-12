expectWaldIntervals <- function(table, level) {
  rows <- table[["data"]]
  estimate <- vapply(rows, `[[`, numeric(1L), "estimate")
  se <- vapply(rows, `[[`, numeric(1L), "se")
  expect_true(all(is.finite(se) & se > 0))
  halfWidth <- qnorm((1 + level) / 2) * se
  expect_equal(vapply(rows, `[[`, numeric(1L), "lower"), estimate - halfWidth, tolerance = 1e-12)
  expect_equal(vapply(rows, `[[`, numeric(1L), "upper"), estimate + halfWidth, tolerance = 1e-12)
}
