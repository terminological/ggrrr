# Caching functions

Use
[`cached()`](https://terminological.github.io/ggrrr/reference/cached.md)
for a calculation worth saving between runs. The key combines the
expression and the values passed through `...`. Pass every input that
can change the result, including values read from the caller’s
environment.

## Cache a calculation

The examples use a temporary directory. In an analysis you can pass
`.cache` explicitly or set the package option `cache.dir` to a directory
that persists between sessions.

``` r

cache <- tempfile("analysis-cache-")
measurement <- c(4, 6, 9, 11)
threshold <- 7

result <- ggrrr::cached(
  mean(measurement > threshold),
  measurement, threshold,
  .cache = cache, .prefix = "summary"
)

again <- ggrrr::cached(
  mean(measurement > threshold),
  measurement, threshold,
  .cache = cache, .prefix = "summary"
)

as.numeric(result)
#> [1] 0.5
identical(result, again)
#> [1] TRUE
```

Changing the expression or an input creates a new key. Use
`.nocache = TRUE` to recompute an existing entry. Group related
calculations under a common `.prefix` so that you can clear them
together.

``` r

ggrrr::cache_clear(.cache = cache, .prefix = "summary", interactive = FALSE)
```

## Cache downloads

[`cache_download()`](https://terminological.github.io/ggrrr/reference/cache_download.md)
returns the local path and reuses an existing copy when possible. Give
it `.stale` to allow refreshing older files, or `.nocache = TRUE` to
fetch an immediate replacement.

``` r

csv <- ggrrr::cache_download(
  "https://raw.githubusercontent.com/vincentarelbundock/Rdatasets/master/csv/datasets/iris.csv",
  .cache = file.path(tempdir(), "downloads"),
  .stale = 1
)
read.csv(csv)
```

## Use the standalone

``` r

pkgtools::use_standalone("terminological/ggrrr", "cache")
```

The corresponding functions are
[`.cached()`](https://terminological.github.io/ggrrr/reference/dot-cached.md),
[`.cache_download()`](https://terminological.github.io/ggrrr/reference/dot-cache_download.md),
[`.cache_delete_stale()`](https://terminological.github.io/ggrrr/reference/dot-cache_delete_stale.md)
and
[`.cache_clear()`](https://terminological.github.io/ggrrr/reference/dot-cache_clear.md).
Set `cache.path` to change the standalone’s default directory or pass
`.cache` at the call site. Within the package,
[`cached()`](https://terminological.github.io/ggrrr/reference/cached.md)
and
[`.cached()`](https://terminological.github.io/ggrrr/reference/dot-cached.md)
share an entry when the expression, inputs, cache directory and prefix
match.
