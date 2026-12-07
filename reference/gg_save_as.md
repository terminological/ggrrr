# Save a plot to multiple formats

Saves a ggplot object to disk at a set physical size. Allows specific
maximum dimensions with an optional target aspect ratio to fit into
specific configurations for publication. e.g. a half page plot or a
third of a 2 column page. Allows output in pdf for journal publication
or png for inclusion in documents, and makes sure that the outputs are
near identical.

## Usage

``` r
gg_save_as(...)
```

## Arguments

- ...:

  Additional named arguments passed on to
  [`.gg_save_as`](https://terminological.github.io/ggrrr/reference/dot-gg_save_as.md)

  `plot`

  :   a ggplot

  `filename`

  :   base of target filename (excluding extension).

  `size`

  :   a standard size see `std_size`

  `maxWidth`

  :   maximum width in inches

  `maxHeight`

  :   maximum height in inches

  `aspectRatio`

  :   defaults to maxWidth/maxHeight

  `formats`

  :   some of svg, png, pdf, Rdata, eps, ...

  `...`

  :   Additional named arguments passed on to
      [`svglite::svglite`](https://svglite.r-lib.org/reference/svglite.html)

      `pointsize`

      :   Default point size.

      `standalone`

      :   Produce a standalone svg file? If FALSE, omits xml header and
          default namespace.

      `id`

      :   A character vector of ids to assign to the generated SVG's. If
          creating more SVG files than supplied ids the exceeding SVG's
          will not have an id tag and a warning will be thrown.

      `fix_text_size`

      :   Should the width of strings be fixed so that it doesn't change
          between svg renderers depending on their font rendering?
          Defaults to TRUE. If TRUE each string will have the textLength
          CSS property set to the width calculated by systemfonts and
          lengthAdjust='spacingAndGlyphs'. Setting this to FALSE can be
          beneficial for heavy post-processing that may change content
          or style of strings, but may lead to inconsistencies between
          strings and graphic elements that depend on the dimensions of
          the string (e.g. label borders and background).

      `scaling`

      :   A scaling factor to apply to the rendered line width and text
          size. Useful for getting the right sizing at the dimension
          that you need.

      `always_valid`

      :   Should the svgfile be a valid svg file while it is being
          written to? Setting this to TRUE will incur a considerable
          performance hit (\>50 if the file is being parsed while it is
          still being written to.

      `file`

      :   Identical to filename. Provided for backward compatibility.

## Value

A rendered plot containing the original plot, its dimensions and paths
to the requested files. When `"Rdata"` is requested, `rds` is the path
to the saved plot object, which can be read with
[`readRDS()`](https://rdrr.io/r/base/readRDS.html).

## Details

For maximum cross platform reproducibility we are using the combination
of `systemfonts` for font management, `svglite` to render the canonical
output `rsvg` to convert that to pdf, and `ragg` for bitmap formats. In
some situations `rsvg` fails in which case we fall back to rendering in
a headless chrome instance. This rather complicated pipeline ensures
modern webfont support, and editable SVG or PDF.
