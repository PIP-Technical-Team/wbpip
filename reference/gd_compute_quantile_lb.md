# Compute quantiles from Lorenz Quandratic fit

`gd_compute_quantile_lb()` computes quantiles from a Lorenz beta fit.

## Usage

``` r
gd_compute_quantile_lb(A, B, C, n_quantile = 10)
```

## Arguments

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

- n_quantile:

  numeric: Number of quantiles to return.

## Value

numeric
