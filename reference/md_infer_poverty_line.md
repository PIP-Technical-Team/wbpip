# Infer poverty line

Infer poverty line for microdata.

## Usage

``` r
md_infer_poverty_line(welfare, weight, popshare = 0.5, include = FALSE)
```

## Arguments

- welfare:

  numeric: A vector of income or consumption values

- popshare:

  numeric: Share of population for which the corresponding quantile is
  desired. Default .5 (i.e., weighted median)

- include:

  logical: **TO BE DOCUMENTED**.

## Value

numeric

## Details

This function calculate percentiles corresponding to the specified share
of population (in percentages).

## Examples

``` r
wbpip:::md_infer_poverty_line(1:2000, weight = rep(1, 2000))
#> [1] 1000
wbpip:::md_infer_poverty_line(1:2000,
  weight = rep(1, 2000),
  popshare = .2
)
#> [1] 400
wbpip:::md_infer_poverty_line(1:2000,
  weight = rep(1, 2000),
  popshare = .6
)
#> [1] 1200
```
