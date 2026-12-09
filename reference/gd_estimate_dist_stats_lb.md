# Estimates distributional stats from beta Lorenz fit

Estimates distributional stats from beta Lorenz fit

## Usage

``` r
gd_estimate_dist_stats_lb(mean, p0, A, B, C)
```

## Arguments

- mean:

  numeric: Welfare mean.

- p0:

  numeric: **TO BE DOCUMENTED**.

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

## Value

list
