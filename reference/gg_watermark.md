# Add in a watermark to plots

Add in a watermark to plots

## Usage

``` r
gg_watermark(
  lab = "DRAFT",
  disable = getOption("ggrrr.disable.watermark", default = FALSE)
)
```

## Arguments

- lab:

  the watermark label (DRAFT) (default `` `"DRAFT"` ``)

- disable:

  - global option to disable all watermarks
    options("ggrrr.disable.watermark"=TRUE)

  (default
  `` `getOption("ggrrr.disable.watermark", default = FALSE)` ``)

## Value

a watermark layer
