# Table functions

## Lay out and annotate a table

[`hux_default_layout()`](https://terminological.github.io/ggrrr/reference/hux_default_layout.md)
accepts a data frame or an existing huxtable. It applies a compact
layout with horizontal rules and wrapped cells. Use the caption and
footer helpers to add context and explain units.

``` r

stock <- data.frame(Type = c("Apples", "Pears", "Bananas"), Quantity = c(21, 34, 15))

stock |>
  ggrrr::hux_default_layout(defaultFont = "sans") |>
  ggrrr::hux_set_caption("Stock on hand") |>
  ggrrr::hux_set_footer("Quantities are counts of individual items.")
#> Warning: The requested font(s): [sans], are not present on the system. Alternatives will be used.
#> This warning is displayed once per session.
```

| Stock on hand                              |          |
|--------------------------------------------|---------:|
| Type                                       | Quantity |
| Apples                                     |      21  |
| Pears                                      |      34  |
| Bananas                                    |      15  |
| Quantities are counts of individual items. |          |

[`hux_set_font()`](https://terminological.github.io/ggrrr/reference/hux_set_font.md)
changes the typeface and size of an existing table.
[`hux_insert_start()`](https://terminological.github.io/ggrrr/reference/hux_insert_start.md)
inserts a row at the top, and
[`hux_bind_rows()`](https://terminological.github.io/ggrrr/reference/hux_bind_rows.md)
stacks tables with compatible columns.

## Arrange a grouped summary

Pass one summary row per combination of row and column groups to
[`hux_tidy()`](https://terminological.github.io/ggrrr/reference/hux_tidy.md).
The row variables label the left margin, and the column variables form
spanning headers across the top. Summarise observations before calling
[`hux_tidy()`](https://terminological.github.io/ggrrr/reference/hux_tidy.md)
if a combination occurs more than once.

``` r

visits <- tibble::tribble(
  ~site,   ~quarter, ~count, ~rate,
  "North", "Q1",     12,     "30%",
  "North", "Q2",     18,     "45%",
  "South", "Q1",     10,     "25%",
  "South", "Q2",     13,     "32%"
)

ggrrr::hux_tidy(
  visits,
  rowGroupVars = "site",
  colGroupVars = "quarter",
  defaultFont = "sans"
)
```

|       | Q1    |      | Q2    |      |
|-------|-------|------|-------|------|
| site  | count | rate | count | rate |
| North | 12    | 30%  | 18    | 45%  |
| South | 10    | 25%  | 13    | 32%  |

Use
[`hux_nest_group()`](https://terminological.github.io/ggrrr/reference/hux_nest_group.md)
to move a spanning row label onto a heading row. For file output, see
[Other table
formats](https://terminological.github.io/ggrrr/articles/web/other-table-formats.md).

## Use the standalone

``` r

pkgtools::use_standalone("terminological/ggrrr", "huxtable-utils")
```

The copied functions have a leading dot, for example
[`.hux_default_layout()`](https://terminological.github.io/ggrrr/reference/dot-hux_default_layout.md),
[`.hux_set_caption()`](https://terminological.github.io/ggrrr/reference/dot-hux_set_caption.md)
and
[`.hux_tidy()`](https://terminological.github.io/ggrrr/reference/dot-hux_tidy.md).
