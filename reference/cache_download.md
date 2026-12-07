# Download a file into a local cache.

This function copies a remote file to a local cache once and makes sure
it is reused.

## Usage

``` r
cache_download(
  url,
  ...,
  .nocache = getOption("cache.disable", default = FALSE),
  .cache = getOption("cache.download.dir", default =
    rappdirs::user_cache_dir("ggrrr-download")),
  .stale = getOption("cache.stale", default = Inf),
  .extn = NULL
)
```

## Arguments

- url:

  the url to download

- ...:

  inputs that the code in `.expr` depends on and changes in which
  require the code re-running.

- .nocache:

  an option to defeat the cacheing which can be set globally as
  `options("cache.disable"=TRUE)`

- .cache:

  the location of the cache as a directory. May get its value from
  `getOption("cache.path")` or the default value which is
  `rappdirs::user_cache_dir(<package_name>)`

- .stale:

  the length of time in days before considering cached data as stale.

- .extn:

  the file name extension

## Value

the path to the downloaded file
