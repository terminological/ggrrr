# Other table formats

## Save a single table

Use
[`hux_save_as()`](https://terminological.github.io/ggrrr/reference/hux_save_as.md)
to save a huxtable in one or more formats. Set `formats` when you pass a
filename without an extension, or use a supported extension to choose
one format.

``` r

out <- ggrrr::outputter(tempfile("tables-"), datedFile = FALSE)
#> directing output to: /tmp/RtmpcN7kD1/tables-4707331e365a
stock <- data.frame(Type = c("Apples", "Pears"), Quantity = c(21, 34))
table <- ggrrr::hux_default_layout(stock, defaultFont = "sans")
#> Warning: The requested font(s): [sans], are not present on the system. Alternatives will be used.
#> This warning is displayed once per session.

files <- ggrrr::hux_save_as(
  table, out("stock"),
  size = ggrrr::std_size$third,
  formats = c("html", "docx", "xlsx")
)
basename(c(files$html, files$docx, files$xlsx))
#> [1] "stock.html" "stock.docx" "stock.xlsx"
```

For a paginated table, request `"pdf"` and `"png"`. The PNG result
contains one path per page. PDF generation uses a supported HTML-to-PDF
backend, such as headless Chrome.

``` r

pages <- ggrrr::hux_save_as(
  table, out("stock-pages"),
  size = ggrrr::std_size$full,
  formats = c("pdf", "png")
)
pages$png
```

## Assemble a supplementary workbook

[`data_supplement()`](https://terminological.github.io/ggrrr/reference/data_supplement.md)
collects tables as worksheets in one workbook and adds a contents sheet
when you write it.

``` r

supplement <- ggrrr::data_supplement(out = out, filename = "supplement.xlsx")
supplement$add_table(table, caption = "Stock on hand")
workbook <- supplement$write()
#> Warning: The requested font(s): [Roboto], are not present on the system. Alternatives will be used.
#> This warning is displayed once per session.
openxlsx::getSheetNames(workbook)
#> [1] "Contents"              "Supplementary Table 1"
```

The copied `file-output-utils` standalone supplies
[`.hux_save_as()`](https://terminological.github.io/ggrrr/reference/dot-hux_save_as.md)
and `std_size`. The supplementary workbook helper is available through
the package. See [Project files and output
paths](https://terminological.github.io/ggrrr/articles/web/project-files.md)
for the import command.
