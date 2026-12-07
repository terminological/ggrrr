# A sprintf alternative that handles NA values gracefully (ish)

A sprintf alternative that handles NA values gracefully (ish)

## Usage

``` r
hux_sprintf(fmt, ..., na.text = "—")
```

## Arguments

- fmt:

  sprintf format string

- ...:

  sprintf inputs

- na.text:

  an string to replace NA values with. (default `` `"—"` ``)

## Value

a string value
