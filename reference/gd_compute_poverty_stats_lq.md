# Computes poverty stats from Lorenz Quadratic fit

Computes poverty stats from Lorenz Quadratic fit

## Usage

``` r
gd_compute_poverty_stats_lq(mean, povline, A, B, C, key_values)
```

## Arguments

- mean:

  numeric: Welfare mean.

- povline:

  numeric: Poverty line.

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

- s1:

  numeric: **TO BE DOCUMENTED**.

- s2:

  numeric: **TO BE DOCUMENTED**.

## Value

list
