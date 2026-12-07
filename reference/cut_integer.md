# Cut and label an integer valued quantity

Deals with some annoying issues classifying integer data sets, such as
ages, into groups. where you want to specify just the change over points
as integers and clearly label the resulting ordered factor.

## Usage

``` r
cut_integer(
  x,
  cut_points,
  glue = "{label}",
  lower_limit = -Inf,
  upper_limit = Inf,
  ordered = TRUE,
  ...
)
```

## Arguments

- x:

  a vector of integer valued numbers, e.g. ages, counts

- cut_points:

  a vector of integer valued cut points which define the lower
  boundaries of conditions

- glue:

  a glue spec that may be used to generate a label. It can use {low},
  {high}, {next_low}, or {label} as values. (default `` `"{label}"` ``)

- lower_limit:

  the minimum value we should include (this is inclusive for the bottom
  category) (default -Inf)

- upper_limit:

  the maximum value we should include (this is also inclusive for the
  top category) (default Inf)

- ordered:

  should the result be an ordered factor? default is TRUE (default
  `` `TRUE` ``)

- ...:

  not used

## Value

an ordered factor of the integer

## Examples

``` r
cut_integer(stats::rbinom(20, 20, 0.5), c(5, 10, 15))
#>  [1] 5‒9   10‒14 10‒14 5‒9   5‒9   10‒14 10‒14 5‒9   10‒14 10‒14 10‒14 5‒9  
#> [13] 5‒9   5‒9   5‒9   5‒9   5‒9   5‒9   5‒9   10‒14
#> Levels: <5 < 5‒9 < 10‒14 < ≥15
cut_integer(
  floor(stats::runif(100, -10, 10)),
  cut_points = c(2, 3, 4, 6),
  lower_limit = 0,
  upper_limit = 10
)
#>   [1] <NA> 3    4‒5  <NA> 6‒10 4‒5  <NA> 0‒1  3    3    <NA> <NA> <NA> 2    <NA>
#>  [16] <NA> 4‒5  6‒10 <NA> <NA> 3    <NA> 2    3    <NA> 4‒5  4‒5  6‒10 6‒10 <NA>
#>  [31] <NA> <NA> <NA> 0‒1  <NA> 4‒5  <NA> 4‒5  <NA> <NA> 6‒10 <NA> 0‒1  <NA> 0‒1 
#>  [46] <NA> 6‒10 0‒1  0‒1  <NA> <NA> <NA> <NA> <NA> <NA> <NA> <NA> 0‒1  6‒10 <NA>
#>  [61] 0‒1  2    <NA> <NA> <NA> 6‒10 <NA> <NA> 3    <NA> 6‒10 <NA> 0‒1  6‒10 4‒5 
#>  [76] <NA> 0‒1  6‒10 <NA> <NA> 6‒10 6‒10 <NA> <NA> <NA> 3    0‒1  3    0‒1  6‒10
#>  [91] 4‒5  6‒10 <NA> 6‒10 6‒10 0‒1  <NA> 4‒5  0‒1  2   
#> Levels: 0‒1 < 2 < 3 < 4‒5 < 6‒10
```
