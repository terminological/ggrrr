# Create a function list that allows for supplementary tables (as huxtables) to be added to a XLSX output file.

This function encapsulates a excel output file as a destination for data
tables. With the output of this function you can add extra data to the
supplement as a new sheet, or you can write the spreadsheet to disk.
When each data table is written either the table can be written silently
or returned so that it is included in a knitr document. This is
controlled by `option("hide.supplementary.tables"=TRUE)`.

## Usage

``` r
data_supplement(
  ...,
  filename = "supplementary-material.xlsx",
  out = ggrrr::outputter(...),
  nameGlue = "Supplementary Table {index}"
)
```

## Arguments

- filename:

  the xlsx filename (default `` `"supplementary-material.xlsx"` ``)

- out:

  an outputter (defaults to a default outputter )

- nameGlue:

  What will the tables be named (default
  `` `"Supplementary Table {index}"` ``)

- ...:

  Additional named arguments passed on to
  [`.outputter`](https://terminological.github.io/ggrrr/reference/dot-outputter.md)

  `directory`

  :   the root of the output

  `...`

  :   not used must be empty

  `datedFile`

  :   do you want the filename to have the date appended?

  `datedSubdirectory`

  :   do you want the files to be placed in a dated subdirectory?

## Value

a list of 2 functions. \$add_table(hux, caption, footnote, index), which
takes a huxtable, caption, and index a writes the huxtable into a
supplementary. \$write() which writes the collection of tables to the
excel file.
