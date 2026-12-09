# Compute the headcount statistic from Lorenz Beta fit

Compute the headcount statistic from Lorenz Beta fit

## Usage

``` r
gd_compute_headcount_lb(mean, povline, A, B, C)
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

numeric
