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
#> [1] 9.171875 8.304687 8.875000 8.007812 6.875000
```
