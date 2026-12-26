# bspm_hyp

Function to define null and alternative hypotheses to be tested

## Usage

``` r
bspm_hyp(prior_rscale, nullInterval = NULL)
```

## Arguments

- rscale:

  see
  [`?BayesFactor::ttestBF`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html),
  defaults to 1 if not specified (wide default setting in BayesFactor
  package)

- nullIntervale:

  see
  [`?BayesFactor::ttestBF`](https://rdrr.io/pkg/BayesFactor/man/ttestBF.html),
  can be either empty (defaults to testing the point-null hypothesis), a
  single value which will be interpreted as testing a symmetric
  nullInterval (e.g. 0.2) or a vector of size two optionally asymmetric
  (eg. c(-0.1, 0.2))
