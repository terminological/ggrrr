# Cache a post request

This function copies a remote file to a local cache once and makes sure
it is reused.

## Usage

``` r
.cache_post(
  url,
  body,
  as = c("text", "raw", "parsed", "httr"),
  ...,
  .nocache = getOption("cache.disable", default = FALSE),
  .cache = .cache_loc(),
  .stale = Inf
)
```

## Arguments

- url:

  the url to download

- body:

  a named list of POST data

- as:

  how the response is delivered? (default
  `` `c("text", "raw", "parsed", "httr")` ``)

- .nocache:

  an option to defeat the cacheing which can be set globally as
  `options("cache.disable"=TRUE)`

- .cache:

  the location of the cache as a directory. May get its value from
  `getOption("cache.path")` or the default value which is
  `rappdirs::user_cache_dir(<package_name>)`

- .stale:

  the length of time in days before considering cached data as stale.

- ...:

  Additional named arguments passed on to
  [`httr::POST`](https://httr.r-lib.org/reference/POST.html)

  `config`

  :   Additional configuration settings such as http authentication
      (authenticate()), additional headers (add_headers()), cookies
      (set_cookies()) etc. See config() for full details and list of
      helpers.

  `...`

  :   Further named parameters, such as query, path, etc, passed on to
      modify_url(). Unnamed parameters will be combined with config().

  `encode`

  :   If the body is a named list, how should it be encoded? Can be one
      of form (application/x-www-form-urlencoded), multipart,
      (multipart/form-data), or json (application/json).

      For "multipart", list elements can be strings or objects created
      by upload_file(). For "form", elements are coerced to strings and
      escaped, use I() to prevent double-escaping. For "json",
      parameters are automatically "unboxed" (i.e. length 1 vectors are
      converted to scalars). To preserve a length 1 vector as a vector,
      wrap in I(). For "raw", either a character or raw vector. You'll
      need to make sure to set the content_type() yourself.

  `handle`

  :   The handle to use with this request. If not supplied, will be
      retrieved and reused from the handle_pool() based on the scheme,
      hostname and port of the url. By default httr requests to the same
      scheme/host/port combo. This substantially reduces connection
      time, and ensures that cookies are maintained over multiple
      requests to the same host. See handle_pool() for more details.

## Value

the result of the query
