# Compute quantiles for microdata with collapse

Compute quantiles for microdata with collapse

## Usage

``` r
md_compute_quantiles_c(
  welfare,
  weight = rep(1, length(welfare)),
  n_quantile = 10
)
```

## Arguments

- welfare:

  numeric: A vector of income or consumption values.

- weight:

  numeric: A vector of weights. Default is a vector of ones,

- n_quantiles:

  numeric: Number of quantiles for which share of total income is
  desired. Default is 10.

## Value

list
