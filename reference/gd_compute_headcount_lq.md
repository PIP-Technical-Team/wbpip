# Compute poverty for Quadratic Lorenz

Compute poverty for Quadratic Lorenz

## Usage

``` r
gd_compute_headcount_lq(mean, povline, B, key_values)
```

## Arguments

- mean:

  numeric: Welfare mean.

- povline:

  numeric: Poverty line.

- B:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[2]`.

- key_values:

  named list: key values for lq fit, calculated using A, B, C parameters
  using
  [gd_lq_key_values](https://pip-technical-team.github.io/wbpip/reference/gd_lq_key_values.md)

## Value

poverty headcount
