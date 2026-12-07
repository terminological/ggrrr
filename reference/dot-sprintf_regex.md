# Sprintf a value for regex

Usually this will be used with strings as

## Usage

``` r
.sprintf_regex(fmt, ...)
```

## Arguments

- fmt:

  a sprintf format that contains templated regex

- ...:

  sprintf inputs. Usually this will be string data

## Value

a regular expression (or set of) that match the fixed strings given and
any regex given in the fmt string.

## Unit tests




    literal_capture = "[[1]]"
    literal_extn = "..."
    regex = .sprintf_regex("(%s).*%s",literal_capture, literal_extn)

    testthat::expect_equal(regex, "(\[\[1\]\]).*\.\.\.")

    # should match all of:
    testthat::expect_equal(
      grepl(regex, c("[[1]]asdas...", "[[1]]...", "[[1]]$...")),
      c(TRUE, TRUE, TRUE)
    )
