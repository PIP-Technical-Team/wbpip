# Select best Lorenz fit

Select best Lorenz fit and adjust the returned statistics if needed.

## Usage

``` r
gd_select_lorenz(lq, lb)
```

## Arguments

- lq:

  list: Results from Lorenz Quadratic functional form. output of
  [`gd_compute_pip_stats_lq()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lq.md).

- lb:

  list: Results from Lorenz Beta functional form. output of
  [`gd_compute_pip_stats_lb()`](https://pip-technical-team.github.io/wbpip/reference/gd_compute_pip_stats_lb.md).

## Value

list

## Examples

``` r
# Estimate Quadratic Lorenz
lq <- wbpip:::gd_compute_pip_stats_lq(
    welfare = grouped_data_ex2$welfare,
    population = grouped_data_ex2$weight,
    requested_mean = 80,
    povline = 1.9,
    default_ppp = 1)

# Estimate Lorenz Beta
lb <- wbpip:::gd_compute_pip_stats_lb(
  welfare = grouped_data_ex2$welfare,
  population = grouped_data_ex2$weight,
  requested_mean = 50,
  povline = 1.9,
  default_ppp = 1)

# Select Lorenz
res <- wbpip:::gd_select_lorenz(lq, lb)
```
