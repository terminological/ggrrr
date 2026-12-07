# Project files and output paths

Use
[`ggrrr::here()`](https://terminological.github.io/ggrrr/reference/here.md)
to build paths from a project root. Pass `projRoot` if the root is
already known. Otherwise,
[`ggrrr::.locate_project()`](https://terminological.github.io/ggrrr/reference/dot-locate_project.md)
searches upwards from the current script or document for project markers
such as an `.Rproj` file or a package `DESCRIPTION`. Use
[`ggrrr::.this_script()`](https://terminological.github.io/ggrrr/reference/dot-this_script.md)
when you need the path of the script or document itself.

## Read project inputs

``` r

project <- tempfile("project-")
dir.create(project)
invisible(file.create(file.path(project, "example.Rproj")))

input <- ggrrr::here("input", projRoot = project)
dir.create(input)
writeLines(c("site,count", "North,12"), file.path(input, "counts.csv"))

files <- ggrrr::.inputter(input)
#> finding input from: /tmp/RtmpEFdrOp/project-47486c50a9b3/input
read.csv(files("counts.csv"))
#>    site count
#> 1 North    12
basename(files(glob = "*.csv"))
#> [1] "counts.csv"
```

Calling the input function with a filename finds that file or reports
that it is missing. Calling it without a filename lists matching files
recursively.

## Version output paths

[`outputter()`](https://terminological.github.io/ggrrr/reference/outputter.md)
creates the output directory and returns a function that constructs file
paths. By default it adds the current date to each filename. Use
`datedSubdirectory = TRUE` to put that date in the directory name
instead, or `datedFile = FALSE` for stable filenames.

``` r

output <- ggrrr::here("output", projRoot = project)
dated <- ggrrr::outputter(output, datedSubdirectory = TRUE)
#> directing output to: /tmp/RtmpEFdrOp/project-47486c50a9b3/output
stable <- ggrrr::outputter(output, datedFile = FALSE)
#> directing output to: /tmp/RtmpEFdrOp/project-47486c50a9b3/output

fs::path_rel(dated("summary.csv"), start = project)
#> output/2026-12-07/summary.csv
write.csv(data.frame(total = 12), stable("summary.csv"), row.names = FALSE)
basename(stable("summary.csv"))
#> [1] "summary.csv"
```

The same path function can be passed to a plot, table or workbook
export. See [Figure
functions](https://terminological.github.io/ggrrr/articles/web/figure-functions.md)
and [Other table
formats](https://terminological.github.io/ggrrr/articles/web/other-table-formats.md)
for examples.

## Use the standalones

Import `directory-utils` for path helpers, or `file-output-utils` for
the plot and table writers as well.

``` r

pkgtools::use_standalone("terminological/ggrrr", "directory-utils")
pkgtools::use_standalone("terminological/ggrrr", "file-output-utils")
```

The directory standalone supplies
[`.here()`](https://terminological.github.io/ggrrr/reference/dot-here.md),
[`.outputter()`](https://terminological.github.io/ggrrr/reference/dot-outputter.md),
[`.inputter()`](https://terminological.github.io/ggrrr/reference/dot-inputter.md),
[`.locate_project()`](https://terminological.github.io/ggrrr/reference/dot-locate_project.md)
and
[`.this_script()`](https://terminological.github.io/ggrrr/reference/dot-this_script.md).
Importing the file-output standalone also brings in the directory
utilities. Its writers are
[`.gg_save_as()`](https://terminological.github.io/ggrrr/reference/dot-gg_save_as.md)
and
[`.hux_save_as()`](https://terminological.github.io/ggrrr/reference/dot-hux_save_as.md),
and its size presets are available as `std_size`. The package writers
supply their own font lookup and HTML-to-PDF conversion.
