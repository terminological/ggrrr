# Figure functions

``` r

# Setting the dev to ragg_png is important

knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  dev = "ragg_png"
)

library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.5     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r

library(patchwork)
library(ggrrr)

out = outputter(normalizePath(tempdir(), mustWork = FALSE),datedFile = FALSE,datedSubdirectory = FALSE)
```

    ## directing output to: /tmp/RtmpgH2JRe

## Opinionated defaults for figures

`ggrrr` sets a default theme and overrides default line sizes and text
sizes to base figures around 8pt sans serif labels.

``` r


ggrrr::gg_pedantic()
#> Warning: The requested font(s): [Roboto], are not present on the system. Alternatives will be used.
#> This warning is displayed once per session.
plot = ggplot2::ggplot(
    diamonds, 
    ggplot2::aes(x=carat,y=price,color = color)
  )+
  ggplot2::geom_point()+
  ggplot2::annotate("label",x=2,y=10000,label="Hello \u2014 world", family="Kings")+
  ggplot2::labs(tag = "A")+
  ggplot2::xlab("Carat\u2082")+
  ggplot2::ylab("price\u2265")
plot
```

![](figure-functions_files/figure-html/unnamed-chunk-1-1.png)

There are utility functions to switch off various bits of the plot

``` r

plot+
  ggrrr::gg_hide_X_axis()+
  ggrrr::gg_hide_Y_axis()+
  ggrrr::gg_hide_legend()
```

![](figure-functions_files/figure-html/unnamed-chunk-2-1.png)

to control the legend size, arrange the plot to fit a narrower space and
put a watermark in the plot

``` r

plot+
  ggrrr::gg_narrow()+
  ggrrr::gg_resize_legend(spaceLegend = 1,pointSize = 4,textSize = 12)+
  ggrrr::gg_watermark("PRELIM")
```

![](figure-functions_files/figure-html/unnamed-chunk-3-1.png)

### Tabular data in ggplots

A simple table as a ggplot grob makes it easier to combine plots and
tables. This simple table has very little control on the output.

``` r

tableExample = diamonds %>% 
  dplyr::mutate(size = cut(carat, breaks=c(-Inf,stats::quantile(carat, probs = c(0.25,0.75)),Inf), labels=c("small","medium","large")) %>% as.factor()) %>%
  dplyr::group_by(size,cut) %>%
  dplyr::summarise(
    N = dplyr::n(),
    depth = ggrrr::sprintf_list("%1.2f (IQR %1.2f \u2014 %1.2f)", stats::quantile(depth,c(0.5,0.25,0.75))),
    price = ggrrr::sprintf_list("%1.0f (IQR %1.0f \u2014 %1.0f)", stats::quantile(price,c(0.5,0.25,0.75)))
  )
#> `summarise()` has regrouped the output.
#> ℹ Summaries were computed grouped by size and cut.
#> ℹ Output is grouped by size.
#> ℹ Use `summarise(.groups = "drop_last")` to silence this message.
#> ℹ Use `summarise(.by = c(size, cut))` for per-operation grouping
#>   (`?dplyr::dplyr_by`) instead.
  

tbl = tableExample %>% ggrrr::gg_simple_table(font = "Roboto")
p2 = plot+tbl+
  ggplot2::labs(tag = "B")+
  patchwork::plot_layout(ncol=1)
p2
```

![](figure-functions_files/figure-html/unnamed-chunk-4-1.png)

### Fixed sizes for save

Use
[`gg_save_as()`](https://terminological.github.io/ggrrr/reference/gg_save_as.md)
to render a plot at its intended publication size. It writes SVG, PNG
and PDF by default. Save the plot separately with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html) if you want to adjust
it later.

``` r

files <- ggrrr::gg_save_as(p2, out("figure1"), size = ggrrr::std_size$two_third)
basename(c(files$svg, files$png, files$pdf))
#> [1] "figure1.svg" "figure1.png" "figure1.pdf"
```

In general journals don’t like this mixture of figures and tables
however simple tables are also good to add as annotations to a plot. For
this annotating an unwrapped grob is needed e.g.:

``` r

tableExample2 = diamonds %>% 
  dplyr::mutate(size = cut(carat, breaks=c(-Inf,stats::quantile(carat, probs = c(0.25,0.75)),Inf), labels=c("small","medium","large")) %>% as.factor()) %>%
  dplyr::group_by(size) %>%
  dplyr::summarise(
    N = dplyr::n(),
    depth = ggrrr::sprintf_list("%1.2f (IQR %1.2f \u2014 %1.2f)", stats::quantile(depth,c(0.5,0.25,0.75))),
    price = ggrrr::sprintf_list("%1.0f (IQR %1.0f \u2014 %1.0f)", stats::quantile(price,c(0.5,0.25,0.75)))
  )

tbl2 = tableExample2 %>% ggrrr::gg_simple_table(font = "Roboto",unwrapped = TRUE)
plot+ggplot2::annotation_custom(tbl2)
```

![](figure-functions_files/figure-html/unnamed-chunk-6-1.png)

laying these tables out is tricky, and is worth looking at the `ggpp`
package for assistance.

## Scaling tables to fit

A more complex tabular layout can be achieved which auto scales text to
fit the specific dimensions provided. This produces a ggplot object that
will render at the right scale for the target width - it doesn’t enforce
that width though so the ggplot must be rendered to the correct width.

``` r


formatted <- ggrrr::gg_formatted_table(
  tableExample, tableWidthInches = 4, font = "Roboto", fontSize = 8
)
files <- ggrrr::gg_save_as(formatted, out("formatted-table"), formats = "png")
basename(files$png)
#> [1] "formatted-table.png"
```

### Format probability and count axes

The percentage scales display proportions as percentages without
rescaling the data. For a probability axis with more room near zero and
one, use a logit scale on values strictly between zero and one. Use a
log-one-plus scale for non-negative counts that can include zero.

``` r

rates <- data.frame(group = c("A", "B", "C"), rate = c(0.04, 0.25, 0.8))
ggplot2::ggplot(rates, ggplot2::aes(group, rate)) +
  ggplot2::geom_col() +
  ggrrr::scale_y_percent()
```

![](figure-functions_files/figure-html/unnamed-chunk-8-1.png)

[`scale_colour_consistent()`](https://terminological.github.io/ggrrr/reference/scale_colour_consistent.md)
and
[`scale_fill_consistent()`](https://terminological.github.io/ggrrr/reference/scale_fill_consistent.md)
reuse a discrete palette from a reference plot. Use them when comparing
panels that contain different subsets of the same categories.

### Use the standalone

``` r

pkgtools::use_standalone("terminological/ggrrr", "ggplot-utils")
```

The copied file supplies helpers such as
[`.gg_pedantic()`](https://terminological.github.io/ggrrr/reference/dot-gg_pedantic.md),
[`.gg_hide_legend()`](https://terminological.github.io/ggrrr/reference/dot-gg_hide_legend.md),
[`.gg_layer()`](https://terminological.github.io/ggrrr/reference/dot-gg_layer.md)
and
[`.gg_scale_y_percent()`](https://terminological.github.io/ggrrr/reference/dot-gg_scale_y_percent.md).
[`gg_simple_table()`](https://terminological.github.io/ggrrr/reference/gg_simple_table.md),
[`gg_formatted_table()`](https://terminological.github.io/ggrrr/reference/gg_formatted_table.md)
and
[`gg_watermark()`](https://terminological.github.io/ggrrr/reference/gg_watermark.md)
are provided by the package. For figure export from copied files, see
[Project files and output
paths](https://terminological.github.io/ggrrr/articles/web/project-files.md).
