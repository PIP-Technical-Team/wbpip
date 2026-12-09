# Poverty and inequality methods in R

wbpip · Estimation

Compute PIP poverty and distributional statistics and see how the
methods differ for survey microdata and grouped distributions.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/wbpip/reference/index.md)

Use wbpip to compute poverty and inequality statistics from survey
observations or distribution summaries. Start with the weighted Gini
example for microdata. The guides cover grouped data and interpolation
when individual records or exact survey years are unavailable.

## Installation

The bundled sample datasets let you try the statistical methods without
access to the PIP data store.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/wbpip@PROD", dependencies = NA)
library(wbpip)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

wbpip implements the estimation methods behind the platform. pipapi uses
its computations, and pipster wraps some of its grouped-data methods in
focused R functions.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
