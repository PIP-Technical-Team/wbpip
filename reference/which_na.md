# find unique obs with specific characteristics

`which_na` finds out which observations are NA in a list of vectors.

## Usage

``` r
which_na(l)

which_negative(l)

which_not_ratio(l)
```

## Arguments

- l:

  list of vectors

## Value

numeric vector with index

## Details

`which_negative` finds out which observations are negative in a list of
vectors.

`which_not_ratio` finds out which observations are not between 0 and 1
in a list of vectors

## Functions

- `which_negative()`: finds out which observations are negative in a
  list of vectors

- `which_not_ratio()`: finds out which observations are not between 0
  and 1 in a list of vectors
