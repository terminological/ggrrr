# Display a code snippet

Pulls out a code snippet based on a vector of start and end lines.

## Usage

``` r
code_snip_by_line(type, filename, starts = 1, ends = Inf, sep = "\n...\n")
```

## Arguments

- type:

  The code type (as understood by the minted latex plugin)

- filename:

  The source code filename

- starts:

  a vector of start indices ( as line numbers ) (default `` `1` ``)

- ends:

  a vector of end indices ( as line numbers ) (default `` `Inf` ``)

- sep:

  a separator (default `` `"\n...\n"` ``)

## Value

a formatted string based on the file
