# Computes the sum of squares of error Measures the fit of the model to the data for distributional statistics.

Computes the sum of squares of error Measures the fit of the model to
the data for distributional statistics.

## Usage

``` r
gd_compute_dist_fit_lb(welfare, population, A, B, C)
```

## Arguments

- welfare:

  numeric: Welfare vector (grouped).

- population:

  numeric: Population vector (grouped).

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

## Value

list
