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

simdata_ttest <- bspm_bfttest(
  bspm_simdata, pr_hyp, 
  FDR_control = "H1", FDR_alpha = 0.05
)
bspm_plot(simdata_ttest)
```

    Warning: Removed 94 rows containing missing values or values outside the scale range
    (`geom_ribbon()`).

![](two-sample-ttest_files/figure-html/unnamed-chunk-3-1.png)

The default plot shows the posterior probability of the alternative
hypothesis $`P(H_1|\text{data})`$ across the 1-dimensional domain. The
user can however choose to make any graph he/she wants using the
`ggplot2` package because all data are stored in the `bspm1d_BFttest`
object. For example, we can plot the Bayes Factor $`BF_{10}`$ across the
1-dimensional domain using the following code:

``` r

head(simdata_ttest@ttest)
```

    # A tibble: 6 × 6
       time  BF10   PH0   PH1   qH1 sig
      <int> <dbl> <dbl> <dbl> <dbl> <lgl>
    1     0 0.543 0.648 0.352 0.412 FALSE
    2     1 0.546 0.647 0.353 0.408 FALSE
    3     2 0.542 0.649 0.351 0.415 FALSE
    4     3 0.530 0.654 0.346 0.432 FALSE
    5     4 0.514 0.660 0.340 0.438 FALSE
    6     5 0.498 0.668 0.332 0.461 FALSE

``` r

library(ggplot2)

simdata_ttest@ttest |>
  ggplot(aes(x = time, y = BF10, color = sig, group = 1)) +
  geom_line() +
  scale_y_log10()
```

![](two-sample-ttest_files/figure-html/unnamed-chunk-4-1.png)
