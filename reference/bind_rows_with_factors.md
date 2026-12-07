# Bind rows for colums with factors

Bind_rows works until there are factors with a set of different levels
then it throws a wobbly. This handles that particular situation by
combining factor levels.

## Usage

``` r
bind_rows_with_factors(...)
```

## Arguments

- ...:

  a list of dataframes

## Value

the union of those dataframes. Factor levels are combined with a
superset of all levels

## Examples

``` r
library(tidyverse)
#> ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
#> ✔ dplyr     1.2.1     ✔ readr     2.2.0
#> ✔ forcats   1.0.1     ✔ stringr   1.6.0
#> ✔ ggplot2   4.0.5     ✔ tibble    3.3.1
#> ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
#> ✔ purrr     1.2.2     
#> ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
#> ✖ dplyr::filter() masks stats::filter()
#> ✖ dplyr::lag()    masks stats::lag()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
bind_rows_with_factors(
  iris,
  ggplot2::diamonds %>% dplyr::rename(Species = cut)
) %>%
  dplyr::pull(Species) %>%
  levels()
#> [1] "setosa"     "versicolor" "virginica"  "Fair"       "Good"      
#> [6] "Very Good"  "Premium"    "Ideal"     
```
