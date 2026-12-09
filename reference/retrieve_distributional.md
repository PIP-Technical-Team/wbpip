# Algorithm to retrieve correct distributional statistics

Algorithm to retrieve correct distributional statistics

## Usage

``` r
retrieve_distributional(lq, lb, is_valid, use_lq_for_dist)
```

## Arguments

- lq:

  list: Results from Lorenz Quadratic functional form. output of
  [`gd_compute_pip_stats_lq()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lq.md).

- lb:

  list: Results from Lorenz Beta functional form. output of
  [`gd_compute_pip_stats_lb()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lb.md).

- is_valid:

  logical: Whether at least one of the Lorenz fit is valid

- is_lq_for_dist:

  logical: Whether to use LQ (TRUE) or Beta fit (FALSE)

## Value

list
