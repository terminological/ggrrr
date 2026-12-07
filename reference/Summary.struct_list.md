# Summary operations

all, any, sum, prod, min, max, range

## Usage

``` r
# S3 method for class 'struct_list'
Summary(..., na.rm = FALSE)
```

## Examples

``` r

sum.test = function(..., na.rm = TRUE) {
  # must use rlang::list2
  l = rlang::list2(...)
  return(purrr::reduce(l, `+.test`))
}

map_struct(1:10, ~ struct(a = .x, b = 2, c = 1:3, .class = "test"))
#> test(a, b, c)
#> 1, 2, 1, 2, 3 2, 2, 1, 2, 3 3, 2, 1, 2, 3 4, 2, 1, 2, 3 5, 2, 1, 2, 3 6, 2, 1, 2, 3 7, 2, 1, 2, 3 8, 2, 1, 2, 3 9, 2, 1, 2, 3 10, 2, 1, 2, 3

min.test = function(..., na.rm = TRUE) {
  l = rlang::list2(...)
}

# class(sum(z$b))
# sum(z$b, z$b)
```
