# Get the file path of the current script

Finds the input document during knitting, the active saved RStudio
document, or the current sourced or command-line script.

## Usage

``` r
.this_script()
```

## Value

The absolute input path. When outside a script, warns and returns the
working directory.

## Unit tests



    script = tempfile(fileext = ".R")
    writeLines("script_path = .this_script()", script)
    script_env = new.env()
    source(script, local = script_env)
    testthat::expect_identical(script_env$script_path, fs::path_abs(script))
