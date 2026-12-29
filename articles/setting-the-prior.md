# Setting the prior

The prior distribution is a key component of Bayesian inference. In this
vignette, we will demonstrate how to set the prior distribution for a
Bayesian t-test using the `bspm1d` package.

``` r

library(bspm1d)
```

For a Bayesian t-test, the prior distribution is a Jeffreys-Zellner-Siow
(JZS) prior, which is a Cauchy distribution centered at zero. The prior
is formulated on the standardized effect size $`\delta`$, which is the
difference between the means of the two groups divided by the pooled
standard deviation.

``` math
\delta = \frac{\mu_1 - \mu_2}{\sigma_p}
```

The scale of the prior can be adjusted to reflect the expected effect
size. A smaller scale indicates that we expect smaller effect sizes,
while a larger scale indicates that we expect larger effect sizes.

The prior distribution is specified using the
[`bspm_hyp()`](https://benserrien.github.io/bspm1d/reference/bspm_hyp.md)
function, which allows you to set the prior scale and the null interval
(optional). The prior scale determines the spread of the prior
distribution, while the null interval defines the range of values that
are considered to be equivalent to the null hypothesis (region of
practical equivalence, one can leave this argument blank to set a point
null hypothesis).

We will start by creating a hypothesis object with a prior scale of 1
and a null interval of -0.5 to 0.5 which corresponds to the following
hypotheses:

``` math
\begin{aligned}
\mathcal{H}_0&: \delta \in [-0.5, 0.5] \\
\mathcal{H}_1&: \delta \notin [-0.5, 0.5]
\end{aligned}
```

The function `bspm_plot` can be used to visualize the prior
distribution.

``` r

hyp <- bspm_hyp(prior_rscale = 1, nullInterval = c(-0.5, 0.5))
bspm_plot(hyp)
```

![](setting-the-prior_files/figure-html/unnamed-chunk-2-1.png)

Example of a point-null hypothesis:

``` r

bspm_hyp(prior_rscale = .5) |>
  bspm_plot()
```

![](setting-the-prior_files/figure-html/unnamed-chunk-3-1.png)

For now, the prior distribution is taken constant over the whole
1-dimensional domain. In the future, we may implement a more flexible
prior distribution that can vary over the 1-dimensional domain.
