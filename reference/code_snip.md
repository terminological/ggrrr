# Display a code snippet

Pulls out a code snippet based on a start and end tags as comments
within the code

## Usage

``` r
code_snip(
  type,
  filename,
  startMatches = "START",
  endMatches = "END",
  includeStart = FALSE,
  includeEnd = FALSE,
  sep = "\n...\n"
)
```

## Arguments

- type:

  the code type

- filename:

  the source code file

- startMatches:

  a regex that matched start lines (default `` `"START"` ``)

- endMatches:

  a regex that matches end lines (default `` `"END"` ``)

- includeStart:

  is the regex inclusive of the start line or not (default
  `` `FALSE` ``)

- includeEnd:

  is the regex inclusive of the end line or not (default `` `FALSE` ``)

- sep:

  a seperator (default `` `"\n...\n"` ``)

## Value

a text string of the selected code
