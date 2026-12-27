# Setting the prior

``` r

library(bspm1d)
```

The prior distribution is a key component of Bayesian inference. In this
vignette, we will demonstrate how to set the prior distribution for a
Bayesian t-test using the `bspm1d` package.

The prior distribution is specified using the
[`bspm_hyp()`](https://benserrien.github.io/bspm1d/reference/bspm_hyp.md)
function, which allows you to set the prior scale and the null interval
(optional). The prior scale determines the spread of the prior
distribution, while the null interval defines the range of values that
are considered to be equivalent to the null hypothesis (one can leave
this argument blank to set a point null hypothesis).

``` math
\begin{aligned}
\mathcal{H}_0&: \delta \in [-0.5, 0.5] \\
\mathcal{H}_1&: \delta \notin [-0.5, 0.5]
\end{aligned}
```

We will start by creating a hypothesis object with a prior scale of 1
and a null interval of -0.5 to 0.5. The function `bspm_plot` can be used
to visualize the prior distribution.

``` r

hyp <- bspm_hyp(prior_rscale = 1, nullInterval = c(-0.5, 0.5))
bspm_plot(hyp)
```

![](setting-the-prior_files/figure-html/unnamed-chunk-2-1.png)
