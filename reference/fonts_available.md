# Which fonts are available on this system without hitting webfonts.

Which fonts are available on this system without hitting webfonts.

## Usage

``` r
fonts_available(family)
```

## Arguments

- family:

  a font family name or names

## Value

the font family name if it can be located or an empty list otherwise

## Examples

``` r
fonts_available(c("Arial","sdfdsfsd"))
#> character(0)
```
