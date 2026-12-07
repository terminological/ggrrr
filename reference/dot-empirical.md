# Fit a piecewise logit transformed linear model to cumulative data

This fits a CDF and quantile function to data in a transformed space. X
value transformation is specified in `trans_fn` and `inv_fn` and is
either something like log / exp, logit / expit etc or can also be
specified as a cdf / quantile function pair if `link_cdf` is true. The
distribution is a piecewise linear fit in transformed X and logit Y
space. The end points are linearly interpolated in this space to the
`tail_p`th quantile. The function can either be used to fit samples as a
vector of `x`, or fit quantiles specified as `x, P(X<=x)` pairs.

## Usage

``` r
.empirical(
  x,
  probs = NULL,
  trans_fn = ~.x,
  inv_fn = ~.x,
  link_cdf = FALSE,
  knots = length(x),
  tail_p = 1e-05,
  weights = rep(1, length(x))
)
```

## Arguments

- x:

  either a vector of samples from a distribution `X` or cut-offs for
  cumulative probabilities when combined with `probs`

- probs:

  (optional) If present a vector the same length as x giving
  `P(X <= x)`. (default `` `NULL` ``)

- trans_fn:

  A function which maps `X` to +/- Infinity, or if `link_cdf` is true
  the to 0-1 (i.e. a CDF) (default `` `~.x` ``)

- inv_fn:

  A function which maps +/- Infinity to the support of `X`, or if
  `link_cdf` is true them maps 0-1 to the support of `X` (i.e. a
  quantile function) (default `` `~.x` ``)

- link_cdf:

  Should the link function be treated as a CDF/QF pair? This supports
  the use of a prior to define the support of the empirical function,
  and is designed to prevent tail truncation. Support for the updated
  quantile function will be the same as the provided prior. (default
  `` `FALSE` ``)

- knots:

  for distributions from data how many points do we use to model the
  cdf? (default `` `length(x)` ``)

- tail_p:

  what is the minimum tail probability modelled. (default `` `1e-05` ``)

- weights:

  if the distribution is from data then an importance weighting for each
  point can be supplied here. This will be normalised, so it is a
  relative importance with respect to the mean. (default
  `` `rep(1, length(x))` ``)

## Value

a list of 3 functions `p()` for CDF,
[`q()`](https://rdrr.io/r/base/quit.html) for quantile, and `r()` for a
RNG. There is no density function as it is not stable around the knot
points.

## Details

This function imputes tails of distributions. Given perfect data as
samples or as quantiles it should recover

## Unit tests




    #from cdf:
    xs = c(2,3,6,9)
    ps = c(0.1,0.4,0.6,0.95)
    e = .empirical(xs, ps, trans_fn = log, inv_fn = exp)

    testthat::expect_equal(e$p(xs), ps)
    testthat::expect_equal(e$q(ps), xs)

    # from samples:
    withr::with_seed(123,{
     e2 = .empirical(stats::rnorm(10000),knots = 20)
     testthat::expect_equal(e2$p(-5:5), stats::pnorm(-5:5), tolerance=0.01)
     testthat::expect_equal(e2$q(seq(0,1,0.1)), stats::qnorm(seq(0,1,0.1)), tolerance=0.025)
    })

    p2 = seq(0,1,0.1)
    testthat::expect_equal( e2$p(e2$q(p2)), p2)

    # quantiles:
    p = c(0.025,0.05,0.10,0.25,0.5,0.75,0.9,0.95,0.975)
    q = stats::qgamma(p, shape=2)
    gemp = .empirical(q,p,trans_fn = ~ stats::pgamma(.x,2), inv_fn = ~ stats::qgamma(.x,2), link_cdf= TRUE)
    withr::with_seed(123, {
      testthat::expect_equal(mean(gemp$r(100000)),2, tolerance=0.01)
      testthat::expect_equal(stats::sd(gemp$r(100000)), sqrt(2), tolerance=0.01)
    })

    # With perfect input can recover the underlying distribution including tails:
    tmp = .empirical(x=seq(0.01,0.99,0.01),trans_fn = ~ stats::punif(.x,0,1), inv_fn = ~ stats::qunif(.x,0,1),link_cdf = TRUE, knots = 100)
    testthat::expect_equal(
      tmp$q(c(0.01, 0.1, 0.25, 0.75, 0.9, 0.99)),
      c(0.01, 0.1, 0.25, 0.75, 0.9, 0.99)
    )
