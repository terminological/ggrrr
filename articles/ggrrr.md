# Getting started

You can use the exported functions from `ggrrr` to try the examples
below. To reuse a group of utilities in an analysis or package, copy the
corresponding standalone with
[`pkgtools::use_standalone()`](https://rdrr.io/pkg/pkgtools/man/use_standalone.html).
The copied code runs in your project with its declared dependencies.

## Save a figure

Choose a directory for the output and a size in inches from `std_size`.
The path returned by
[`outputter()`](https://terminological.github.io/ggrrr/reference/outputter.md)
can be reused for other outputs in the same project.

``` r

out <- ggrrr::outputter(tempfile("figures-"), datedFile = FALSE)
#> directing output to: /tmp/RtmphirxGO/figures-453248e0b1db
plot <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
  ggplot2::geom_point() +
  ggrrr::gg_tiny_theme(font = "sans")
#> Warning: The requested font(s): [sans], are not present on the system. Alternatives will be used.
#> This warning is displayed once per session.

files <- ggrrr::gg_save_as(
  plot, out("fuel-economy"),
  size = ggrrr::std_size$third,
  formats = c("png", "pdf")
)
basename(c(files$png, files$pdf))
#> [1] "fuel-economy.png" "fuel-economy.pdf"
```

Evaluate `plot` to display it in the current graphics device.

## Import the corresponding files

``` r

pkgtools::use_standalone("terminological/ggrrr", "ggplot-utils")
pkgtools::use_standalone("terminological/ggrrr", "file-output-utils")
```

In the copied files, use
[`.gg_tiny_theme()`](https://terminological.github.io/ggrrr/reference/dot-gg_tiny_theme.md),
[`.gg_save_as()`](https://terminological.github.io/ggrrr/reference/dot-gg_save_as.md)
and
[`.outputter()`](https://terminological.github.io/ggrrr/reference/dot-outputter.md)
in place of the package calls. Importing `file-output-utils` also
imports `directory-utils`.

## Examples by task

| Task | Article |
|----|----|
| Resolve inputs and generate versioned output paths | [Project files and output paths](https://terminological.github.io/ggrrr/articles/web/project-files.md) |
| Style plots, format scales and place tables alongside figures | [Figure functions](https://terminological.github.io/ggrrr/articles/web/figure-functions.md) |
| Lay out grouped tables or export them to files | [Table functions](https://terminological.github.io/ggrrr/articles/web/table-functions.md), [Other table formats](https://terminological.github.io/ggrrr/articles/web/other-table-formats.md) |
| Add subtotal rows, preserve factor levels or label integer bands | [Tidy data helpers](https://terminological.github.io/ggrrr/articles/web/tidy-data.md) |
| Keep an estimate and its bounds together in a data-frame column | [Structured lists](https://terminological.github.io/ggrrr/articles/web/struct-lists.md) |
| Save a calculation or download for reuse | [Caching functions](https://terminological.github.io/ggrrr/articles/web/cache-functions.md) |
| Work with reparameterised distributions or normal mixtures | [Distributions and normal mixtures](https://terminological.github.io/ggrrr/articles/web/distributions.md) |
