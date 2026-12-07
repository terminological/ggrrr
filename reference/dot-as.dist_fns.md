# S3 object wrapper for statistical distributions

S3 object wrapper for statistical distributions

## Usage

``` r
.as.dist_fns(distr, ...)
```

## Arguments

- distr:

  a name of or function from a statistical distribution family. e.g.
  `"norm"` or `rnorm`

- ...:

  parameters to the distribution.

## Value

a list of the `p`, `q` and `r` functions of this distribution with the
supplied parameters.
