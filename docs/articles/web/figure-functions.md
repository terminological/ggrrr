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
    ## ✔ ggplot2   4.0.4     ✔ tibble    3.3.1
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

    ## directing output to: /tmp/RtmpfhMude

## Opinionated defaults for figures

`ggrrr` sets a default theme and overrides default line sizes and text
sizes to base figures around 8pt sans serif labels.

``` r

ggrrr::gg_pedantic()
plot = ggplot(diamonds, aes(x=carat,y=price,color = color))+
  geom_point()+annotate("label",x=2,y=10000,label="Hello \u2014 world", family="Kings")+labs(tag = "A")+xlab("Carat\u2082")+ylab("price\u2265")
plot
```

![](figure-functions_files/figure-html/unnamed-chunk-1-1.png)

There are utility functions to switch off various bits of the plot

``` r
plot+gg_hide_X_axis()+gg_hide_Y_axis()+gg_hide_legend()
```

![](figure-functions_files/figure-html/unnamed-chunk-2-1.png)

to control the legend size, arrange the plot to fit a narrower space and
put a watermark in the plot

``` r
plot+gg_narrow()+gg_resize_legend(spaceLegend = 1,pointSize = 4,textSize = 12)+gg_watermark("PRELIM")
```

![](figure-functions_files/figure-html/unnamed-chunk-3-1.png)

### Tabular data in ggplots

A simple table as a ggplot grob makes it easier to combine plots and
tables. This simple table has very little control on the output.

``` r
tableExample = diamonds %>% 
  mutate(size = cut(carat, breaks=c(-Inf,quantile(carat, probs = c(0.25,0.75)),Inf), labels=c("small","medium","large")) %>% as.factor()) %>%
  group_by(size,cut) %>%
  summarise(
    N = n(),
    depth = sprintf_list("%1.2f (IQR %1.2f \u2014 %1.2f)", quantile(depth,c(0.5,0.25,0.75))),
    price = sprintf_list("%1.0f (IQR %1.0f \u2014 %1.0f)", quantile(price,c(0.5,0.25,0.75)))
  )
#> `summarise()` has regrouped the output.
#> ℹ Summaries were computed grouped by size and cut.
#> ℹ Output is grouped by size.
#> ℹ Use `summarise(.groups = "drop_last")` to silence this message.
#> ℹ Use `summarise(.by = c(size, cut))` for per-operation grouping
#>   (`?dplyr::dplyr_by`) instead.
  

tbl = tableExample %>% gg_simple_table(font = "Roboto")
p2 = plot+tbl+labs(tag = "B")+patchwork::plot_layout(ncol=1)
p2
```

![](figure-functions_files/figure-html/unnamed-chunk-4-1.png)

### Fixed sizes for save

Previewing ggplots in RStudio resizes the plot to fit the windows,
scaling the labels independently of the plot. This is annoying when you
are designing a plot for publication and the label sizes change with the
size of the overall image. `ggrrr` can force ggplot to render it at the
size it will be printed at. In doing so it produces both a PNG and PDF
output which will be (very nearly) identical. It also by default saves
an .Rdata of the ggplot object allowing later adjustment.

``` r
f = out("figure1")
tmp = p2 %>% gg_save_as(out("figure1"),size = std_size$two_third)
```

``` r
as.character(tmp)
#> [1] "a ggplot with 3 outputs:"         "svg: /tmp/RtmpfhMude/figure1.svg"
#> [3] "pdf: /tmp/RtmpfhMude/figure1.pdf" "png: /tmp/RtmpfhMude/figure1.png"
```

In general journals don’t like this mixture of figures and tables
however simple tables are also good to add as annotations to a plot. For
this annotating an unwrapped grob is needed e.g.:

``` r
tableExample2 = diamonds %>% 
  mutate(size = cut(carat, breaks=c(-Inf,quantile(carat, probs = c(0.25,0.75)),Inf), labels=c("small","medium","large")) %>% as.factor()) %>%
  group_by(size) %>%
  summarise(
    N = n(),
    depth = sprintf_list("%1.2f (IQR %1.2f \u2014 %1.2f)", quantile(depth,c(0.5,0.25,0.75))),
    price = sprintf_list("%1.0f (IQR %1.0f \u2014 %1.0f)", quantile(price,c(0.5,0.25,0.75)))
  )

tbl2 = tableExample2 %>% gg_simple_table(font = "Roboto",unwrapped = TRUE)
plot+annotation_custom(tbl2)
```

![](figure-functions_files/figure-html/unnamed-chunk-7-1.png)

laying these tables out is tricky, and is worth looking at the `ggpp`
package for assistance.

## Scaling tables to fit

A more complex tabular layout can be achieved which auto scales text to
fit the specific dimensions provided.

``` r

gg_formatted_table(tableExample, tableWidthInches = 4, font = "Roboto", fontSize = 8)
```

![](figure-functions_files/figure-html/unnamed-chunk-8-1.png)
