# Compute quantiles share

Compute quantiles for microdata.

## Usage

``` r
md_compute_quantiles_share(
  welfare = NULL,
  weight = rep(1, length(welfare)),
  n_quantile = 10,
  lorenz = NULL
)
```

## Arguments

- welfare:

  numeric: A vector of income or consumption values.

- weight:

  numeric: A vector of weights. Default is a vector of ones

- n_quantile:

  numeric: Number of quantiles for which share of total income is
  desired. Default is 10.

- lorenz:

  numeric: Output from `md_compute_lorenz`

## Value

list

## Details

Calculate share of total welfare in each quantile from Lorenz curve
