# Poverty and inequality methods in R

wbpip · Estimation

Compute PIP poverty and distributional statistics and see how the
methods differ for survey microdata and grouped distributions.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/wbpip/reference/index.md)

## Start here

Start with a synthetic survey bundled with the package. The survey
weights determine each observation’s contribution to the Gini
coefficient.

``` r

library(wbpip)
get_gini(md_ABC_2000_income, welfare, weight)
```

## Guides and reference

### [Microdata workflow](https://pip-technical-team.github.io/wbpip/articles/microdata_workflow.md)

Prepare survey observations and sampling weights.

### [Grouped distributions](https://pip-technical-team.github.io/wbpip/articles/review_gd_compute_pip_stats.md)

Estimate indicators from grouped welfare distributions.

### [Interpolation](https://pip-technical-team.github.io/wbpip/articles/interpolation.md)

Work with years between two survey observations.

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
