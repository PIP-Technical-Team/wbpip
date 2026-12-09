<div class="pip-hero"><p class="pip-kicker">wbpip · Estimation</p><h1>Poverty and inequality methods in R</h1><p class="pip-intro">Compute PIP poverty and distributional statistics and see how the methods differ for survey microdata and grouped distributions.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Use wbpip to compute poverty and inequality statistics from survey observations or distribution summaries. Start with the weighted Gini example for microdata. The guides cover grouped data and interpolation when individual records or exact survey years are unavailable.

## Installation

The bundled sample datasets let you try the statistical methods without access to the PIP data store.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/wbpip@PROD", dependencies = NA)
library(wbpip)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

wbpip implements the estimation methods behind the platform. pipapi uses its computations, and pipster wraps some of its grouped-data methods in focused R functions.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/" aria-current="page">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
