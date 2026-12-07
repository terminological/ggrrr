# Map over multiple input simultaneously (in "parallel")

These functions are variants of
[`map()`](https://purrr.tidyverse.org/reference/map.html) that iterate
over multiple arguments simultaneously. They are parallel in the sense
that each input is processed in parallel with the others, not in the
sense of multicore computing, i.e. they share the same notion of
"parallel" as [`base::pmax()`](https://rdrr.io/r/base/Extremes.html) and
[`base::pmin()`](https://rdrr.io/r/base/Extremes.html).

## Usage

``` r
pmap_struct(.l, .f, ..., .progress = FALSE)
```

## Arguments

- .l:

  A `struct_list`.

- .f:

  a function to apply to each `.l` item

- ...:

  additional parameters to `.f` but anonymous function preferred

- .progress:

  display a progress bar (logical or string name) (default
  `` `FALSE` ``)

## Value

a `struct_list`
