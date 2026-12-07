# The cumulative density function of a mixture of normal distributions

The cumulative density function of a mixture of normal distributions

## Usage

``` r
.pmixnorm(q, means, sds, weights = 1, na.rm = FALSE)
```

## Arguments

- q:

  vector of quantiles.

- means:

  a vector of normal distribution means

- sds:

  a vector of normal distribution sds

- weights:

  a vector of weights (default `` `1` ``)

- na.rm:

  remove distributions which have NA for mean or sd (default
  `` `FALSE` ``)

## Value

the pdf of the mixture distribution.

## Unit tests



    .pmixnorm(q=c(2,20), means=c(10,13,14), sds=c(1,1,2), weights=c(2,2,3))
