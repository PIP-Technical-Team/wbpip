# Computes distributional statistics (grouped)

Compute distributional statistics for grouped data by selecting the best
functional fit for the Lorenz curve (either beta or quadratic).

## Usage

``` r
gd_compute_dist_stats(welfare, population, mean, p0 = 0.5)
```

## Arguments

- welfare:

  numeric: Cumulative proportion of welfare held by that proportion of
  the population (Lorenz Curve).

- population:

  numeric: Cumulative proportion of population.

- mean:

  numeric: Welfare mean.

- p0:

  numeric: **TO BE DOCUMENTED**.

## Value

list

## Examples

``` r
# Compute distributional statistics
res <- wbpip:::gd_compute_dist_stats(
 welfare = grouped_data_ex2$welfare,
 population = grouped_data_ex2$weight,
 mean = 50)
```
