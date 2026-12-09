# Compute poverty line in Local Currency Unit (LCU)

Compute the LCU poverty line for microdata.

## Usage

``` r
md_compute_povline_lcu(
  welfare,
  povline,
  weight,
  popshare,
  requested_mean,
  data_mean
)
```

## Arguments

- welfare:

  numeric: A vector of income or consumption values

- povline:

  numeric: Poverty line in international dollars

- popshare:

  numeric: Share of population for which the corresponding quantile is
  desired. Default .5 (i.e., weighted median)

- requested_mean:

  numeric: Welfare mean in international dollars

- data_mean:

  numeric: Data mean.

## Value

list

## Examples

``` r

# Load and clean example data
data("md_ABC_2000_income")
df <- wbpip:::md_clean_data(
  md_ABC_2000_income,
  welfare = 'welfare',
  weight = 'weight')$data
#> ℹ Data has been sorted by variable "welfare"

# Compute LCU poverty line
res <-  wbpip:::md_compute_povline_lcu(
  df$welfare, df$weight,
  popshare = NULL,
  requested_mean = 5000,
  data_mean = 4000)
str(res)
#> List of 2
#>  $ povline_lcu: num [1:2000] 52.8 223.2 144 84 29.6 ...
#>  $ povline    : num [1:2000] 66 279 180 105 37 ...
```
