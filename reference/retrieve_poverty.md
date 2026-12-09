# Algorithm to retrieve correct poverty statistics

Algorithm to retrieve correct poverty statistics

## Usage

``` r
retrieve_poverty(
  lq,
  lb,
  is_normal,
  use_lq_for_pov,
  max_headcount = 0.9999999,
  max_poverty_gap = 0.9999998,
  max_poverty_severity = 0.9999997
)
```

## Arguments

- lq:

  list: Results from Lorenz Quadratic functional form. output of
  [`gd_compute_pip_stats_lq()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lq.md).

- lb:

  list: Results from Lorenz Beta functional form. output of
  [`gd_compute_pip_stats_lb()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lb.md).

- is_normal:

  logical: Whether at least one of the Lorenz fit is normal

- is_lq_for_pov:

  logical: Whether to use LQ (TRUE) or Beta fit (FALSE)

## Value

list
