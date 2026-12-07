# Replaces decimal points in sprintf output.

`sprintf` will respect decimal point conventions only if you switch
locale. This is unwieldy and not in line with `format`. This wrapper
around `sprintf` replaces decimal points with a `sep` character of your
choice, sensible choices for which are `,` or `UTF8+00B7`. It will not
try and replace things that are not syntactially numbers.

## Usage

``` r
.sprintf_dp(fmt, ..., sep = getOption("OutDec", "."))
```

## Arguments

- fmt:

  a sprintf format string

- sep:

  a character to use a decimal point. (default
  `` `getOption("OutDec", ".")` ``)

- ...:

  Additional named arguments passed on to
  [`base::sprintf`](https://rdrr.io/r/base/sprintf.html)

  `trim,domain`

  :   see gettext.

## Value

the formatted string with decimal points as specified

## Unit tests



    testthat::expect_equal(
      .sprintf_dp("%1.2f", 1:3 / 3, sep = "\u00B7"),
      c("0·33", "0·67", "1·00")
    )

    testthat::expect_equal(
      .sprintf_dp("%1.2f-%1.2f", 1:3 / 3, 1:3, sep = "\u00B7"),
      c("0·33-1·00", "0·67-2·00", "1·00-3·00")
    )

    testthat::expect_equal(
      .sprintf_dp("%s %1.2f-%1.2f", "A.1.2", 1:3 / 3, 1:3, sep = "\u00B7"),
      c("A.1.2 0·33-1·00", "A.1.2 0·67-2·00", "A.1.2 1·00-3·00")
    )
