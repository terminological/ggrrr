# Mixture of normal distribution PDFs

**\[deprecated\]**

## Usage

``` r
pmixnorm(q, means, sds, weights = 1, na.rm = FALSE)
```

## Arguments

- q:

  vector of quantiles.

- means:

  a vector of normal distribution means

- sds:

  a vector of normal distribution sds

- weights:

  a vector of weights

- na.rm:

  remove distributions which have NA for mean or sd

## Value

the pdf of the mixture distribution.

## Examples

``` r
pmixnorm(q=c(2,20), means=c(10,13,14), sds=c(1,1,2), weights=c(2,2,3))
#> [1] 3.288628e-10 9.995500e-01
```
