# bspm_bfttest

This function calculates a Bayes-Factor version of the SPMt-test for
1-dimensional data (two-sample or paired sample t-test) as described in
Serrien et al. (2019).

## Usage

``` r
bspm_bfttest(
  bspm1dData,
  bspm1dHypothesis,
  FDR_control = c("H0", "H1"),
  FDR_alpha = 0.05
)
```

## Arguments

- bspm1dData:

  S4 object of class `bspm1dData` as created with `bspm_data`. The type
  of t-test is derived from the `paired` slot of the `bspm1dData`
  object.

- bspm1dHypothesis:

  S4 object of class `bspm1dHypothesis` as created with `bspm_hyp`

- FDR_control:

  Which hypothesis to control the false discovery rate for. Either "H0"
  or "H1". Defaults to "H1".

- FDR_alpha:

  The significance level for the false discovery rate control. Defaults
  to 0.05.

## References

Serrien, B., Goossens, M., & Baeyens, J. P. (2019). Statistical
parametric mapping of biomechanical one-dimensional data with Bayesian
inference. International Biomechanics, vol. 6 (1), 9-18
