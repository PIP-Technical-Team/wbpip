# Computes MLD from Lorenz Quadratic fit

`gd_compute_mld_lq()` computes the Mean Log deviation (MLD) from a
Lorenz Quadratic fit

## Usage

``` r
gd_compute_mld_lq(A, B, C, key_values)
```

## Arguments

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

numeric
