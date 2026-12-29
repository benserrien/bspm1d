# bspm_bfttest

This function calculates a Bayes-Factor version of the SPMt-test for
1-dimensional data (two-sample or paired sample t-test) as described in
Serrien et al. (2019).

## Usage

``` r
bspm_bfttest(bspm1dData, bspm1dHypothesis)
```

## Arguments

- bspm1dData:

  S4 object of class `bspm1dData` as created with `bspm_data`

- bspm1dHypothesis:

  S4 object of class `bspm1dHypothesis` as created with `bspm_hyp`

## References

Serrien, B., Goossens, M., & Baeyens, J. P. (2019). Statistical
parametric mapping of biomechanical one-dimensional data with Bayesian
inference. International Biomechanics, vol. 6 (1), 9-18
