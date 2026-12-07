# Checked list accessor

A checked list is a sub class of list access operator that throws an
error if you attempt to access a value that does not exist (rather than
returning NULL) the point of this is to throw errors early if the data
changes.

## Usage

``` r
# S3 method for class 'checked_list'
x$y
```

## Arguments

- x:

  the list

- y:

  the item

## Value

the value of the list item or an error if it does not exist
