# Computes poverty stats from Lorenz beta fit

Computes poverty stats from Lorenz beta fit

## Usage

``` r
gd_compute_poverty_stats_lb(mean, povline, A, B, C)
```

## Arguments

- mean:

  numeric: Welfare mean.

- povline:

  numeric: Poverty line.

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

## Value

list
