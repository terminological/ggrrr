# Ensure `struct_list` is a flat list of `structs`

Unlike
[`purrr::list_flatten`](https://purrr.tidyverse.org/reference/list_flatten.html)
this is recursive for one reason which is that a `struct_list` must only
contain `structs`.

## Usage

``` r
struct_flatten(x)
```

## Arguments

- x:

  a potentially nested list of `struct_lists`.

## Value

a flat `struct_list` of `structs`
