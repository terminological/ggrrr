# Save a table to a variety of formats

depending on the context return the correct format for a document. The
basic output here is to use HTML as an output if possible and convert it
to an image or a PDF that can then be included into a latex document for
example.

## Usage

``` r
hux_save_as(...)
```

## Arguments

- ...:

  Additional named arguments passed on to
  [`.hux_save_as`](https://terminological.github.io/ggrrr/reference/dot-hux_save_as.md)

  `hux`

  :   the huxtable to save

  `filename`

  :   the filename, which may omit the extension

  `size`

  :   a `std_size` list entry

  `maxWidth`

  :   or the maximum width in inches

  `maxHeight`

  :   and either the maximum height in inches

  `aspectRatio`

  :   or the minimum allowed aspect ratio

  `formats`

  :   if the extension is omitted, all the formats described here will
      be saved. Currently supported outputs are
      "html","png","pdf","docx","xlsx"

  `defaultFontSize`

  :   the default font size

  `sheetname`

  :   if saving as an xlsx file.

## Value

the output depends on if the function is called in a knitr session. It
maybe the HTML or a link to the pdf output for example.
