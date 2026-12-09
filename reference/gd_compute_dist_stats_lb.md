# Computes distributional stats from Lorenz beta fit

Computes distributional stats from Lorenz beta fit

## Usage

``` r
gd_compute_dist_stats_lb(mean, p0, A, B, C)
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
