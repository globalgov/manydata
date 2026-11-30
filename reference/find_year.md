# Creates Numerical IDs from Signature Dates

Agreements should have a unique identification number that is
meaningful, we condense their signature dates to produce this number.

## Usage

``` r
find_year(date)
```

## Arguments

- date:

  A date variable

## Value

A character vector with condensed dates

## Examples

``` r
find_year(c("2001-01-01", "1999-05-05:1999-06-06", "2010"))
#> [1] "2001" "1999" "2010"
```
