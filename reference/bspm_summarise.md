# bspm_summarise

This function calculates a mean +/- error cloud for the 1-dimensional
dataset.

## Usage

``` r
bspm_summarise(object, err = "sd", level = 0.95)
```

## Arguments

- object:

  An S4 object of class bspm1dData, result from a call to bspm_data().

- err:

  String, specifying the type of error-cloud to calculate (required).
  Should be either `sd`, `se` or `ci`. In case of `ci`, a level of
  confidence should be defined.

- level:

  Numeric, level of confidence for the confidence interval (default
  .95).

## Value

Tibble containing summary statistics of the outcome variable at each
point in the 1-dimensional domain (stratified per grouping factor). For
an outcome variable called `Y`, the summary statistics are called `Y_m`
(mean), `Y_sd` (standard deviation of the data), `Y_se` (standard error
of the mean), `Y_cil, Y_ciu` (lower and upper limits of the confidence
interval).
