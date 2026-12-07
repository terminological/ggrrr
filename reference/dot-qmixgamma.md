# A quantile function for a mixture of gamma distributions

A quantile function for a mixture of gamma distributions

## Usage

``` r
.qmixgamma(
  p,
  shapes,
  rates,
  weights = 1,
  na.rm = FALSE,
  method = c("exact", "samples", "moments"),
  ...
)
```

## Arguments

- p:

  vector of probabilities.

- shapes:

  a vector of gamma distribution shapes

- rates:

  a vector of gamma distribution rates

- weights:

  a vector of weights (default `` `1` ``)

- na.rm:

  remove distributions with NA values for mean or sd (default
  `` `FALSE` ``)

- method:

  one of `exact` (solve with uniroot), `samples` (random resampling),
  `moments` (Cornish Fisher approximation) (default
  `` `c("exact", "samples", "moments")` ``)

- ...:

  passed on to internal function, `seed=XXX` to fix random seed

## Value

the value of the `p`th quantile

## Unit tests



    .qmixgamma(p=c(0.025,0.5,0.975), shapes=c(10,13,14), rates=c(1,1,2), method="moments")
    .qmixgamma(p=c(0.025,0.5,0.975), shapes=c(10,13,14), rates=c(1,1,2), method="exact")
