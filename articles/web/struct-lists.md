# Structured lists

A `struct` keeps related values together as one observation. A
`struct_list` holds observations of the same class and can be used as a
data-frame column. This example keeps a hazard ratio, interval and
p-value together.

## Constructor

Use a constructor to give each observation a class and the same fields.
[`struct()`](https://terminological.github.io/ggrrr/reference/struct.md)
returns a one-element `struct_list` that can be combined with other
observations of the same class.

``` r


new_HR = function(mid, lower, upper, p.value) {
  return(ggrrr::struct(
    mid = mid,
    lower = lower,
    upper = upper,
    p.value = p.value,
    .class = "HR"))
}

format.HR = function(x, ...) {
  sprintf("%1.2f [%1.2f \u2014 %1.2f] (P:%s)",x$mid,x$lower,x$upper,scales::pvalue(x$p.value))
}

new_HR(1.2,0.8,1.6,0.8534)
#> HR(mid, lower, upper, p.value)
#> 1.20 [0.80 — 1.60] (P:0.853)
```

## Keep structures in a tibble

A class-specific [`format()`](https://rdrr.io/r/base/format.html) method
controls how the value appears in a tibble or a knitted table. The
individual fields remain available for calculations.

``` r

ratios <- tibble::tibble(
  group = c("A", "B"),
  HR = c(new_HR(1.2, 0.8, 1.6, 0.85), new_HR(1.5, 1.1, 1.9, 0.03))
)

knitr::kable(ratios)
```

| group | HR                             |
|:------|:-------------------------------|
| A     | 1.20 \[0.80 — 1.60\] (P:0.850) |
| B     | 1.50 \[1.10 — 1.90\] (P:0.030) |

``` r

ratios$HR$mid
#> [1] 1.2 1.5
```

## Transform the structures

Use
[`map_struct()`](https://terminological.github.io/ggrrr/reference/map_struct.md)
when the function returns structures. In this example each item is
rebuilt with the same class and an adjusted estimate.

``` r

adjusted <- ggrrr::map_struct(ratios$HR, function(x) {
  new_HR(x$mid * 1.1, x$lower * 1.1, x$upper * 1.1, x$p.value)
})
adjusted$mid
#> [1] 1.32 1.65
```

[`map2_struct()`](https://terminological.github.io/ggrrr/reference/map2_struct.md)
pairs each structure with a second input, such as an adjustment factor.
[`pmap_struct()`](https://terminological.github.io/ggrrr/reference/pmap_struct.md)
passes the fields of each structure as arguments to a function.

## Use the standalone

``` r

pkgtools::use_standalone("terminological/ggrrr", "struct-list")
```

The copied file supplies
[`struct()`](https://terminological.github.io/ggrrr/reference/struct.md),
[`as.struct_list()`](https://terminological.github.io/ggrrr/reference/as.struct_list.md)
and the mapping functions under the same names.
