# Tidy data helpers

## Label integer bands

Use
[`cut_integer()`](https://terminological.github.io/ggrrr/reference/cut_integer.md)
for counts or whole-number ages. Each cut point is the first value in a
new band. The result is an ordered factor with labels that show the
integers included in each band.

``` r

counts <- tibble::tibble(
  site = c("North", "North", "South", "South"),
  visits = c(2L, 6L, 4L, 12L)
)
counts <- dplyr::mutate(counts, band = ggrrr::cut_integer(visits, c(5, 10)))
counts
#> # A tibble: 4 × 3
#>   site  visits band 
#>   <chr>  <int> <ord>
#> 1 North      2 <5   
#> 2 North      6 5‒9  
#> 3 South      4 <5   
#> 4 South     12 ≥10
```

## Preserve levels and add totals

[`bind_rows_with_factors()`](https://terminological.github.io/ggrrr/reference/bind_rows_with_factors.md)
keeps the combined levels when you bind tables whose factors were
defined separately. In the grouped summary below,
[`summarise_with_totals()`](https://terminological.github.io/ggrrr/reference/summarise_with_totals.md)
adds a row for each site by repeating the same summary after removing
the last grouping variable, `band`.

``` r

north <- dplyr::filter(counts, site == "North") |> droplevels()
south <- dplyr::filter(counts, site == "South") |> droplevels()
combined <- ggrrr::bind_rows_with_factors(north, south)
levels(combined$band)
#> [1] "<5"  "5‒9" "≥10"

combined |>
  dplyr::group_by(site, band) |>
  ggrrr::summarise_with_totals(visits = sum(visits), .groups = "drop")
#> # A tibble: 6 × 3
#>   site  band  visits
#>   <chr> <fct>  <int>
#> 1 North <5         2
#> 2 North 5‒9        6
#> 3 South <5         4
#> 4 South ≥10       12
#> 5 North Total      8
#> 6 South Total     16
```

## Work with overlapping groups and individual rows

Each formula in
[`intersecting_group_by()`](https://terminological.github.io/ggrrr/reference/intersecting_group_by.md)
defines a group. A row that meets both conditions appears twice, once
under each label.

``` r

counts |>
  ggrrr::intersecting_group_by(
    visits >= 5 ~ "At least five visits",
    site == "South" ~ "South sites",
    .colname = "subset"
  )
#> # A tibble: 4 × 4
#> # Groups:   subset [2]
#>   site  visits band  subset              
#>   <chr>  <int> <ord> <chr>               
#> 1 North      6 5‒9   At least five visits
#> 2 South     12 ≥10   At least five visits
#> 3 South      4 <5    South sites         
#> 4 South     12 ≥10   South sites
```

Use
[`rowwise_mutate()`](https://terminological.github.io/ggrrr/reference/rowwise_mutate.md)
when an expression needs to run separately for each row, such as a
calculation over a list column of measurements.
[`get_value_sets()`](https://terminological.github.io/ggrrr/reference/get_value_sets.md)
provides a quick summary of the resulting columns.

``` r

samples <- tibble::tibble(site = c("North", "South"), values = list(c(2, 4), c(3, 6)))
summary <- ggrrr::rowwise_mutate(samples, average = mean(values))
summary
#> # A tibble: 2 × 3
#>   site  values    average
#>   <chr> <list>      <dbl>
#> 1 North <dbl [2]>     3  
#> 2 South <dbl [2]>     4.5
ggrrr::get_value_sets(summary)$average
#> $min
#> [1] 3
#> 
#> $max
#> [1] 4.5
#> 
#> $mean
#> [1] 3.75
#> 
#> attr(,"class")
#> [1] "checked_list" "list"
```

## Use the standalones

``` r

pkgtools::use_standalone("terminological/ggrrr", "tidy-utils")
```

This also imports `standalone-data-utils.R`, which supplies
[`cut_integer()`](https://terminological.github.io/ggrrr/reference/cut_integer.md).
If you only need integer bands, import `data-utils` on its own. The
package functions used in the examples have the same names in the copied
files.
