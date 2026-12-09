# Algorithm to decide which Lorenz fit to use for distributional statistics

Algorithm to decide which Lorenz fit to use for distributional
statistics

## Usage

``` r
use_lq_for_distributional(lq, lb)
```

## Arguments

- lq:

  list: Results from Lorenz Quadratic functional form. output of
  [`gd_compute_pip_stats_lq()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lq.md).

- lb:

  list: Results from Lorenz Beta functional form. output of
  [`gd_compute_pip_stats_lb()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lb.md).

## Value

logical: returns TRUE for Lorenz Quadratic returns FALSE for Lorenz Beta
