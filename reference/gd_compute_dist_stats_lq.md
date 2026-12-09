# Computes distributional stats from Lorenz Quadratic fit

Computes distributional stats from Lorenz Quadratic fit

## Usage

``` r
gd_compute_dist_stats_lq(mean, p0, A, B, C, key_values = key_values)
```

## Arguments

- mean:

  numeric: Welfare mean.

- p0:

  numeric: **TO BE DOCUMENTED**.

- A:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[3]`.

- key_values:

  named list: key values for lq fit, calculated using A, B, C parameters
  using
  [gd_lq_key_values](https://pip-technical-team.github.io/wbpip/reference/gd_lq_key_values.md)

## Value

list
