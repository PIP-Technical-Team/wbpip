# Estimates poverty and inequality stats from Quadratic Lorenz fit

Version used in production

## Usage

``` r
prod_gd_estimate_lq(mean, povline, p0, A, B, C)
```

## Arguments

- mean:

  numeric: Welfare mean.

- povline:

  numeric: Poverty line.

- p0:

  numeric: **TO BE DOCUMENTED**.

- A:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[3]`.

## Value

list
