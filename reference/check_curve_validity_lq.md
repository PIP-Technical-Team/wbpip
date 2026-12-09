# Check validity of Lorenz Quadratic fit

`check_curve_validity_lq()` checks the validity of the Lorenz Quadratic
fit

## Usage

``` r
check_curve_validity_lq(A, B, C, key_values)
```

## Arguments

- A:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres_lq()$coef[3]`.

- key_values:

  named list: key values for lq fit, calculated using A, B, C parameters
  using
  [gd_lq_key_values](https://pip-technical-team.github.io/wbpip/reference/gd_lq_key_values.md)

## Value

list

## Details

e numeric: e = -(A + B + C + 1): condition for the curve to go through
(1, 1).

m numeric: m = (B^2) - (4 \* A). m \< 0: condition for the curve to be
an ellipse (m is called alpha in paper).

n numeric: n = (2 \* B \* e) - (4 \* C). n is called Beta in paper r r =
(n^2) - (4 \* m \* e^2). r is called K in paper.

## References

Datt, G. 1998. "[Computational Tools For Poverty Measurement And
Analysis](https://www.ifpri.org/cdmref/p15738coll2/id/125673)". FCND
Discussion Paper 50. World Bank, Washington, DC.

Krause, M. 2013. "[Corrigendum to Elliptical Lorenz
curves](https://doi.org/10.1016/j.jeconom.2013.01.001)". *Journal of
Econometrics 174* (1): 44.

Villasenor, J., B. C. Arnold. 1989. "[Elliptical Lorenz
curves](https://EconPapers.repec.org/RePEc:eee:econom:v:40:y:1989:i:2:p:327-338)".
*Journal of Econometrics 40* (2): 327-338.
