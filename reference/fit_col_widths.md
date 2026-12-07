# Estimate column content widths

Widths are based on dataframe or huxtable content ignoring rowspans and
potential for wrapping.

## Usage

``` r
fit_col_widths(table)
```

## Arguments

- table:

  a table to get column content widths for.

## Value

a vector of column widths

## Examples

``` r
library(tidyverse)
iris %>% fit_col_widths()
#> [1] 9.820312 9.000000 9.353516 8.533203 7.320312
```
