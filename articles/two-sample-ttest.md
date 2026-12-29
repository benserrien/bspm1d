# Two-sample t-test

In this vignette, we will demonstrate how to use the `bspm1d` package to
perform a two-sample t-test on 1-dimensional data. We will use the
built-in dataset `simulated_two_local_max` for this demonstration. First
we convert the data into a `bspm1dData` object using the function
[`bspm_data()`](https://benserrien.github.io/bspm1d/reference/bspm_data.md),
which is the required format for analysis.

``` r

library(bspm1d)

data("simulated_two_local_max")
time <- 0:100

bspm_simdata <- bspm_data(
    data      = simulated_two_local_max, 
    dimension =  time, 
    outcome   = "simulated_data", 
    id        = "rep", 
    paired    = FALSE, 
    group     = "group"
)
```

Next we specify the prior distribution for the Bayesian t-test and the
hypothesis. In this example, we will use a Cauchy distribution with a
scale parameter of 0.707, which is a common choice for the prior in
Bayesian t-tests. We will use a classical point-null hypothesis, which
states that the means of the two groups are exactly equal.

``` r

pr_hyp <- bspm_hyp(prior_rscale = sqrt(2)/2)
```

The function
[`bspm_bfttest()`](https://benserrien.github.io/bspm1d/reference/bspm_bfttest.md)
performs the Bayesian t-test on the data and returns an object of class
`bspm1d_BFttest`.

``` r

simdata_ttest <- bspm_bfttest(bspm_simdata, pr_hyp)
plot(simdata_ttest@ttest, type = "l")
```

![](two-sample-ttest_files/figure-html/unnamed-chunk-3-1.png)
