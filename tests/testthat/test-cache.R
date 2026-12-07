test_that("the cache entry points share keys for the same expression", {
  cache = withr::local_tempdir()

  wrapper = cached(1 + 1, .cache = cache)
  standalone = .cached(1 + 1, .cache = cache)
  different = cached(2 + 2, .cache = cache)

  expect_identical(wrapper, standalone)
  expect_identical(as.numeric(wrapper), 2)
  expect_identical(as.numeric(different), 4)
  expect_length(list.files(cache), 2L)
})

test_that("cache hits skip evaluation through either entry point", {
  cache = withr::local_tempdir()
  calls = 0L
  compute = function() {
    calls <<- calls + 1L
    calls
  }

  first = cached(compute(), .cache = cache)
  expect_identical(.cached(compute(), .cache = cache), first)
  expect_identical(cached(compute(), .cache = cache), first)
  expect_identical(calls, 1L)

  refreshed = .cached(compute(), .cache = cache, .nocache = TRUE)
  expect_identical(as.integer(refreshed), 2L)
  expect_identical(cached(compute(), .cache = cache), refreshed)
  expect_identical(calls, 2L)
})

test_that("cache misses evaluate in the caller's environment", {
  cache = withr::local_tempdir()
  caller_value = 3
  wrapper = cached(caller_value + 1, caller_value, .cache = cache)
  standalone = .cached(caller_value + 2, caller_value, .cache = cache)

  expect_identical(as.numeric(wrapper), 4)
  expect_identical(as.numeric(standalone), 5)
})
