<div class="pip-hero"><p class="pip-kicker">wbpip · Estimation</p><h1>Poverty and inequality methods in R</h1><p class="pip-intro">Compute PIP poverty and distributional statistics and see how the methods differ for survey microdata and grouped distributions.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

## Start here

Start with a synthetic survey bundled with the package. The survey weights determine each observation’s contribution to the Gini coefficient.

```r
library(wbpip)
get_gini(md_ABC_2000_income, welfare, weight)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="articles/microdata_workflow.html">Microdata workflow</a></h3><p>Prepare survey observations and sampling weights.</p></div>
<div class="pip-card"><h3><a href="articles/review_gd_compute_pip_stats.html">Grouped distributions</a></h3><p>Estimate indicators from grouped welfare distributions.</p></div>
<div class="pip-card"><h3><a href="articles/interpolation.html">Interpolation</a></h3><p>Work with years between two survey observations.</p></div>
</div>

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
