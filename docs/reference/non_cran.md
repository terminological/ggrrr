# Make sure github packages are installed.

Use a locally checked out version if available. **\[deprecated\]**

## Usage

``` r
non_cran(name, github, force = FALSE, subdir = "", ...)
```

## Arguments

- name:

  the name of the package

- github:

  something like "github-repo/project-name"

- force:

  will only update a loaded package if TRUE (defaults to FALSE)

- subdir:

  if the package is in a subdirectory of the github repo (default
  `` `""` ``)

- ...:

  passed to devtools::install_github

## Value

nothing

## Examples

``` r
# non_cran("patchwork", "thomasp85/patchwork")
```
