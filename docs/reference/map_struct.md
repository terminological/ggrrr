# Apply a function to each element of a vector

The map functions transform their input by applying a function to each
element of a list or atomic vector and returning an object of the same
length as the input.

- [`map()`](https://purrr.tidyverse.org/reference/map.html) always
  returns a list. See the
  [`modify()`](https://purrr.tidyverse.org/reference/modify.html) family
  for versions that return an object of the same type as the input.

- [`map_lgl()`](https://purrr.tidyverse.org/reference/map.html),
  [`map_int()`](https://purrr.tidyverse.org/reference/map.html),
  [`map_dbl()`](https://purrr.tidyverse.org/reference/map.html) and
  [`map_chr()`](https://purrr.tidyverse.org/reference/map.html) return
  an atomic vector of the indicated type (or die trying). For these
  functions, `.f` must return a length-1 vector of the appropriate type.

- [`map_vec()`](https://purrr.tidyverse.org/reference/map.html)
  simplifies to the common type of the output. It works with most types
  of simple vectors like Date, POSIXct, factors, etc.

- [`walk()`](https://purrr.tidyverse.org/reference/map.html) calls `.f`
  for its side-effect and returns the input `.x`.

## Usage

``` r
map_struct(.x, .f, ..., .progress = FALSE)
```

## Arguments

- .x:

  a `struct_list`

- .f:

  a function to apply to each structure

- ...:

  additional parameters to `.f` but anonymous function preferred

- .progress:

  display a progress bar (logical or string name) (default
  `` `FALSE` ``)

## Value

a `struct_list`

## See also

[`purrr::map()`](https://purrr.tidyverse.org/reference/map.html)
