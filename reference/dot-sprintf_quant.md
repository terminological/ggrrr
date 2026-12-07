# A formatted confidence interval from data

Can be used in a summarise with grouped data or in a mutate with nested
data

## Usage

``` r
.sprintf_quant(
  x,
  ...,
  fmt = "%1.*f [%1.*f – %1.*f]",
  ci = 0.95,
  na.rm = FALSE,
  dp = 2
)
```

## Arguments

- x:

  a vector of data to summarise or a list column of data.

- fmt:

  a sprintf format string expecting exactly 3 numbers (default
  `` `"%1.*f [%1.*f – %1.*f]"` ``)

- ci:

  the confidence interval width (default `` `0.95` ``)

- na.rm:

  remove NAs? (default `` `FALSE` ``)

- dp:

  number of decimal places (default `` `2` ``)

- ...:

  Additional named arguments passed on to
  [`.sprintf_data`](https://terminological.github.io/ggrrr/reference/dot-sprintf_data.md)

  `params`

  :   the inputs as a list or a dataframe (rather than an enumeration of
      individual numbers)

  `na.replace`

  :   a value to replace NA values with.

  `...`

  :   Additional named arguments passed on to
      [`.sprintf_dp`](https://terminological.github.io/ggrrr/reference/dot-sprintf_dp.md)

      `sep`

      :   a character to use a decimal point.

      `...`

      :   Additional named arguments passed on to
          [`base::sprintf`](https://rdrr.io/r/base/sprintf.html)

          `trim,domain`

          :   see gettext.

## Value

a formatted CI string, or a set of formatted strings ig a list was
supplied

## Unit tests



    testthat::expect_equal(
      .sprintf_quant(iris$Petal.Length),
      "4.35 [1.27 – 6.46]"
    )

    # decimal point
    testthat::expect_equal(
      .sprintf_quant(iris$Petal.Length, dp = 4),
      "4.3500 [1.2725 – 6.4550]"
    )

    # works for list columns:
    testthat::expect_equal(
      .sprintf_quant(lapply(1:5, seq, length.out = 50)),
      c(
        "25.50 [2.23 – 48.77]",
        "26.50 [3.23 – 49.77]",
        "27.50 [4.23 – 50.77]",
        "28.50 [5.23 – 51.77]",
        "29.50 [6.23 – 52.77]"
      )
    )

    testthat::expect_equal(
      iris %>% dplyr::group_by(Species) %>% .sprintf_quant() %>% dplyr::pull(Sepal.Length),
      c("5.00 [4.40 – 5.70]", "5.90 [5.00 – 6.88]", "6.50 [5.62 – 7.70]")
    )
