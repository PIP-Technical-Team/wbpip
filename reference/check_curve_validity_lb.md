# Check validity of Lorenz beta fit

`check_curve_validity_lb()` checks the validity of the Lorenz beta fit

## Usage

``` r
check_curve_validity_lb(headcount, A, B, C)
```

## Arguments

- headcount:

  numeric: Headcount index.

- A:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[1]`.

- B:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[2]`.

- C:

  numeric: Lorenz curve coefficient. Output of `regres()$coef[3]`.

## Value

list

## References

Datt, G. 1998. "[Computational Tools For Poverty Measurement And
Analysis](https://ageconsearch.umn.edu/record/94862/)". FCND Discussion
Paper 50. World Bank, Washington, DC.

Kakwani, N. 1980. "[On a Class of Poverty
Measures](https://EconPapers.repec.org/RePEc:ecm:emetrp:v:48:y:1980:i:2:p:437-46)".
*Econometrica 48* (2): 437-46.
