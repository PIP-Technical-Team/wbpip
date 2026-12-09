# Wolfson polarization index

Compute the Wolfson polarization index for microdata.

## Usage

``` r
md_compute_polarization(welfare, weight, gini, mean, median)
```

## Arguments

- welfare:

  numeric: A vector of income or consumption values

- weight:

  numeric: A vector of population weights, optional, a vector of 1s if
  not specified.

- gini:

  numeric: Gini. Output of
  [`md_compute_gini()`](https://pip-technical-team.github.io/wbpip/reference/md_compute_gini.md).

- mean:

  numeric: A value with the mean. Optional.

- median:

  numeric: Median. Output of
  [`md_compute_median()`](https://pip-technical-team.github.io/wbpip/reference/md_compute_median.md).

## Value

numeric

## References

Ravallion, M., S. Chen. 1996. "[What Can New Survey Data Tell Us about
Recent Changes in Distribution and
Poverty?](http://documents1.worldbank.org/curated/en/202781468739531561/pdf/multi-page.pdf)".
Policy Research Working Paper 1694. World Bank, Washington, DC.

## Examples

``` r
wbpip:::md_compute_polarization(
  welfare = 1:2000,
  weight = rep(1, 2000),
  gini = 0.4,
  mean = 950,
  median = 1000
)
#> [1] 0.14
```
