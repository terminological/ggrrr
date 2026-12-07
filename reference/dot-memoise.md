# Memoise a function with an in memory cache

Options to control:

- options(".memoise.disabled"): no new functions are memoised. existing
  memoised functions will recalculate the values

- options(".memoise.recalculate"):

## Usage

``` r
.memoise(fn, .cache_errors = FALSE, .debug = FALSE)
```

## Arguments

- fn:

  a self contained function. This should not reference anything outside
  of its own parameters, and should be deterministic.

## Value

a function that takes the

## Unit tests



    lmmem = .memoise(stats::lm)
    lmmem2 = .memoise(stats::lm)
    testthat::expect_identical(lmmem, lmmem2)

    result1 = lmmem(Petal.Width ~ Petal.Length, iris)
    result2 = lmmem2(Petal.Width ~ Petal.Length, iris)

    # attr(result1,"cache")
    # attr(result2,"cache")

    testthat::expect_identical(result1,result2)

    # memoise a purrr style lambda:
    plus = .memoise(~ .x + .y)
    testthat::expect_equal(plus(2,2),4)


    tmp = .memoise(function(x,y) {z})
    testthat::expect_error(tmp(1,2))
