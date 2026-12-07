# `sprintf` with a list(ish) input

A variant of sprintf that work well with inputs that are in the format
of a list or a dataframe. Examples of which are the quantile functions.
This falls in between `sprintf` and
[`glue::glue_data`](https://glue.tidyverse.org/reference/glue.html) in
complexity.

## Usage

``` r
.sprintf_data(fmt, params, ..., na.replace = "―")
```

## Arguments

- fmt:

  a sprintf format string

- params:

  the inputs as a list or a dataframe (rather than an enumeration of
  individual numbers)

- na.replace:

  a value to replace NA values with. (default `` `"―"` ``)

- ...:

  Additional named arguments passed on to
  [`.sprintf_dp`](https://terminological.github.io/ggrrr/reference/dot-sprintf_dp.md)

  `sep`

  :   a character to use a decimal point.

  `...`

  :   Additional named arguments passed on to
      [`base::sprintf`](https://rdrr.io/r/base/sprintf.html)

      `trim,domain`

      :   see gettext.

## Value

the formatted string

## Unit tests



    # generate an IQR from data
    # N.B. see `.sprintf_quant()` for a better version of this:

    iris %>%
      dplyr::group_by(Species) %>%
      dplyr::summarise(
        q.Sepal.Width = .sprintf_data(
          "%1.2f [%1.2f\u2013%1.2f]",
          stats::quantile(Sepal.Width, probs = c(0.5,0.25,0.75))
        )
      )

    # dataframe, lists or vectors should work. dataframe columns are interpreted
    # in the order they are given.

    testthat::expect_equal(
      .sprintf_data(
        "%1.2f - %1.2f",
        tibble::tibble(low = c(1, 2, NA, 4, 5), high = c(5, 4, 3, 2, NA)),
        sep = ","
      ),
      c("1,00 - 5,00", "2,00 - 4,00", "―", "4,00 - 2,00", "―")
    )

    testthat::expect_equal(
      .sprintf_data("%1.2f - %1.2f", list(low = 1, high = 5)),
      "1.00 - 5.00"
    )

    testthat::expect_equal(
      .sprintf_data("%1.2f - %1.2f", c(1, 5)),
      "1.00 - 5.00"
    )
    # this is the sprintf syntax of enumerated items
    testthat::expect_warning(.sprintf_data("%1.2f - %1.2f", c(1,2), 5))
