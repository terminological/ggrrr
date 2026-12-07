# Cast to a list of structures

TODO: testing this empty input (must specify .class) struct_list -
identity simple struct - wrapped list of struct_lists is flattened list
of structs is wrapped nested plain lists / struct_lists are flattened

## Usage

``` r
as.struct_list(x, .class = NULL)
```

## Arguments

- x:

  a list

- .class:

  the type of structures in the list (default `` `NULL` ``)

## Value

a structured list
