test_that("the wedge density and CDF agree with the linear distribution", {
  x = c(0, 0.25, 0.75, 1)
  expect_equal(dwedge(x = x, a = 0), rep(1, length(x)))
  expect_equal(pwedge(q = x, a = 0), x)

  expect_equal(dwedge(x, a = 2), 2 * x)
  expect_equal(pwedge(x, a = 2), x^2)
  expect_equal(pwedge(x, a = -2), 1 - (1 - x)^2)
  expect_equal(dwedge(x, a = 2, log = TRUE), log(2 * x))
  expect_equal(pwedge(x, a = 2, TRUE), log(x^2))
  expect_equal(pwedge(x, a = 2, lower.tail = FALSE), 1 - x^2)
})

test_that("wedge quantiles invert probabilities across the slope range", {
  p = rep(c(0, 0.25, 0.75, 1), 5)
  a = rep(c(-2, -1, 0, 1, 2), each = 4)
  expect_equal(qwedge(p, a = 0), p)
  expect_equal(pwedge(qwedge(p, a), a), p)

  upper = qwedge(log(p), a, lower.tail = FALSE, log.p = TRUE)
  expect_equal(pwedge(upper, a, lower.tail = FALSE), p)

  draws = withr::with_seed(23, rwedge(5, a = 0))
  expect_equal(draws, withr::with_seed(23, stats::runif(5)))
})
