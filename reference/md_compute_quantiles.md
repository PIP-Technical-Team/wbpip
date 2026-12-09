# Compute quantiles for microdata with lorenz function

Compute quantiles for microdata with lorenz function

## Usage

``` r
md_compute_quantiles(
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

  numeric: A vector of weights. Default is a vector of ones,

- lorenz:

  numeric: Output from `md_compute_lorenz`

- n_quantiles:

  numeric: Number of quantiles for which share of total income is
  desired. Default is 10.

## Value

list

## Examples

``` r
md_compute_quantiles(welfare = 1:2000, weight = rep(1, 2000))
#>  [1]  200  400  600  800 1000 1200 1400 1600 1800 2000
```
