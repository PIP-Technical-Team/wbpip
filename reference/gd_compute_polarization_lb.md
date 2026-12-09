# Computes polarization index from parametric Lorenz fit

Used for grouped data computations,

## Usage

``` r
gd_compute_polarization_lb(mean, p0, dcm, A, B, C)
```

## Arguments

- mean:

  numeric: Welfare mean.

- p0:

  numeric: **TO BE DOCUMENTED**.

- dcm:

  numeric: Distribution corrected mean

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

## Value

numeric
