# Find webfonts for a ggplot

Resolves any missing fonts in a ggplot and tries to resolve them against
webfont providers (Brick and Google Fonts) locally caching them. This
function is the default for `gg_save_as`

## Usage

``` r
gg_find_webfonts(plot)
```

## Arguments

- plot:

  a ggplot

## Value

a list of css webfont specifications
