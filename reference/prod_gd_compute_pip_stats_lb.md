# Computes poverty statistics (Lorenz beta)

Version used in production.

## Usage

``` r
prod_gd_compute_pip_stats_lb(
  welfare,
  povline,
  population,
  requested_mean,
  popshare = NULL,
  default_ppp,
  ppp = NULL,
  p0 = 0.5
)
```

## Arguments

- welfare:

  numeric: Cumulative proportion of welfare held by that proportion of
  the population (Lorenz Curve).

- povline:

  numeric: Poverty line.

- population:

  numeric: Cumulative proportion of population.

- requested_mean:

  numeric: Welfare mean.

- popshare:

  numeric: Share of population living below the poverty line. Optional.

- default_ppp:

  numeric: Default purchasing power parity.

- ppp:

  numeric: PPP request by user.

- p0:

  numeric: **TO BE DOCUMENTED**.

## Value

list

## Details

Compute poverty statistics for grouped data using the beta functional
form of the Lorenz qurve.
