# Descriptive statistics

This vignette shows how to use the `bspm1d` package to compute
descriptive statistics for 1-dimensional data. The package contains
three built-in datasets that can be used to demonstrate the functions.

``` r

library(bspm1d)

# import the 3 built-in datasets
data("simulated_two_local_max")
data("gait_symmetry")
data("plantar_arch_angle")
```

## Raw 1-dimensional data

We will first demonstrate the functions with the dataset
`simulated_two_local_max`. This dataset contains 12 simulated
1-dimensional curves (101 data points per curve). The first 6 rows are
just white noise while the second 6 rows contain white noise plus two
gaussian bursts at positions 25 and 75. Printing the object to the
console reveals it is a nested tibble containing 3 columns: `rep`
(replicate identifier: 1-12), `group` (grouping factor: 1-2) and
`simulated_data` (tibbles of size 1 $`\times`$ 101).

``` r

print(simulated_two_local_max)
```

    # A tibble: 12 × 3
       rep    group   simulated_data
       <chr>  <chr>   <list>
     1 REP_01 group 1 <tibble [1 × 101]>
     2 REP_02 group 1 <tibble [1 × 101]>
     3 REP_03 group 1 <tibble [1 × 101]>
     4 REP_04 group 1 <tibble [1 × 101]>
     5 REP_05 group 1 <tibble [1 × 101]>
     6 REP_06 group 1 <tibble [1 × 101]>
     7 REP_07 group 2 <tibble [1 × 101]>
     8 REP_08 group 2 <tibble [1 × 101]>
     9 REP_09 group 2 <tibble [1 × 101]>
    10 REP_10 group 2 <tibble [1 × 101]>
    11 REP_11 group 2 <tibble [1 × 101]>
    12 REP_12 group 2 <tibble [1 × 101]>

The 1-dimensional data are nested inside the inner tibbles. You can use
the function
[`bspm_data()`](https://benserrien.github.io/bspm1d/reference/bspm_data.md)
to convert the nested tibble into the required format. Note that the
nested structure is required as input. The function `bspm_plot()` can
then be used to visualize the raw data.

``` r

# declare a vector called time as the dimension
time <- 0:100

# convert to required format
bspm_simdata <- bspm_data(
    data      = simulated_two_local_max, 
    dimension =  time, 
    outcome   = "simulated_data", 
    id        = "rep", 
    paired    = FALSE, 
    group     = "group"
)

# print the converted data to the console
print(bspm_simdata)
```

    ################## bspm1dData object ##################
    time: 0, 1, 2, 3, 4, 5, .... [length: 101, units: NA]
    groups: K = 2 (paired: FALSE)
    observations:
    # A tibble: 2 × 2
      group       N
      <chr>   <int>
    1 group 1     6
    2 group 2     6
    #######################################################

``` r

# plot raw 1-dimensional data
bspm_plot(bspm_simdata)
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-3-1.png)

The output of `bspm_plot()` is a ggplot object that can be further
modified using the `ggplot2` package, for example:

``` r

library(ggplot2)
bspm_plot(bspm_simdata) +
  geom_hline(yintercept = 0, lty = 2) +
  theme_minimal() +
  labs(x = "Time (%)", y = "simulated data",
  title = "Simulated data with two local maxima") +
  theme(
    legend.position = "bottom"
  )
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-4-1.png)

The argument `dimension` can also be an object of class `units` from the
`units` package. For example, if the dimension is time in absolute
units, it can be declared as a vector of class `units` with the unit
“seconds”. The following code shows how to do this.

``` r

library(units)
```

    udunits database from /usr/share/xml/udunits/udunits2.xml

``` r

# declare a vector called time as the dimension
time <- set_units(0:100, "seconds")

# convert to required format
bspm_simdata <- bspm_data(
    data      = simulated_two_local_max, 
    dimension =  time, 
    outcome   = "simulated_data", 
    id        = "rep", 
    paired    = FALSE, 
    group     = "group"
)

# plot raw 1-dimensional data
bspm_plot(bspm_simdata)
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-5-1.png)

## Summary statistics

The function
[`bspm_summarise()`](https://benserrien.github.io/bspm1d/reference/bspm_summarise.md)
can be used to compute summary statistics for the 1-dimensional data.
The `err` argument can be used to specify the type of error to compute.
For example, `"sd"` for standard deviation, `"se"` for standard error,
or `"ci"` for confidence interval. The function `bspm_plot()` can then
be used to visualize the summary statistics. The pipe operator can be
used to chain the two functions together.

``` r

# mean +/- SD:
bspm_simdata_summary <- bspm_summarise(bspm_simdata, err = "sd")
bspm_plot(bspm_simdata_summary)
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-6-1.png)

``` r

# mean +/- SE (without saving the summary data):
bspm_simdata |>
  bspm_summarise(err = "se") |>
  bspm_plot()
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-6-2.png)

``` r

# mean +/- 95% CI:
bspm_simdata |>
  bspm_summarise(err = "ci", level = .95) |>
  bspm_plot() +
  theme_minimal() +
  labs(y = "Mean +/- 95% CI",
  title = "Simulated data with two local maxima")
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-6-3.png)

## Other datasets

The other two datasets are shown below. Both datasets contain paired
1-dimensional data in wide format and need to be converted to long
format before they can be passed to the
[`bspm_data()`](https://benserrien.github.io/bspm1d/reference/bspm_data.md)
function. The `tidyr` package can be used to convert the data from wide
to long format.

### Plantar arch angle data (paired data in two conditions)

Use the help function
[`?plantar_arch_angle`](https://benserrien.github.io/bspm1d/reference/plantar_arch_angle.md)
to see the description of the dataset.

``` r

print(plantar_arch_angle)
```

    # A tibble: 10 × 3
       person  `condition 1`      `condition 2`
       <chr>   <list>             <list>
     1 SUBJ_01 <tibble [1 × 101]> <tibble [1 × 101]>
     2 SUBJ_02 <tibble [1 × 101]> <tibble [1 × 101]>
     3 SUBJ_03 <tibble [1 × 101]> <tibble [1 × 101]>
     4 SUBJ_04 <tibble [1 × 101]> <tibble [1 × 101]>
     5 SUBJ_05 <tibble [1 × 101]> <tibble [1 × 101]>
     6 SUBJ_06 <tibble [1 × 101]> <tibble [1 × 101]>
     7 SUBJ_07 <tibble [1 × 101]> <tibble [1 × 101]>
     8 SUBJ_08 <tibble [1 × 101]> <tibble [1 × 101]>
     9 SUBJ_09 <tibble [1 × 101]> <tibble [1 × 101]>
    10 SUBJ_10 <tibble [1 × 101]> <tibble [1 × 101]>

``` r

time <- 0:100

plantar_arch_angle |>
  tidyr::pivot_longer(cols = c("condition 1", "condition 2"), names_to = "condition", values_to = "arch_angle") |>
  bspm_data(
    dimension = time,
    outcome   = "arch_angle",
    id        = "person",
    group     = "condition",
    paired    = TRUE
  ) |>
  bspm_plot() +
  geom_hline(yintercept = 0, lty = 2) +
  theme_minimal() +
  labs(x = "Time (%)", y = "Arch angle (°)", 
  title = "Plantar arch angle data (paired)")
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-7-1.png)

### Gait symmetry data (paired data of two legs)

Use the help function
[`?gait_symmetry`](https://benserrien.github.io/bspm1d/reference/gait_symmetry.md)
to see the description of the dataset.

``` r

print(gait_symmetry)
```

    # A tibble: 99 × 3
       gait_cycle right_leg          left_leg
            <int> <list>             <list>
     1          1 <tibble [1 × 101]> <tibble [1 × 101]>
     2          2 <tibble [1 × 101]> <tibble [1 × 101]>
     3          3 <tibble [1 × 101]> <tibble [1 × 101]>
     4          4 <tibble [1 × 101]> <tibble [1 × 101]>
     5          5 <tibble [1 × 101]> <tibble [1 × 101]>
     6          6 <tibble [1 × 101]> <tibble [1 × 101]>
     7          7 <tibble [1 × 101]> <tibble [1 × 101]>
     8          8 <tibble [1 × 101]> <tibble [1 × 101]>
     9          9 <tibble [1 × 101]> <tibble [1 × 101]>
    10         10 <tibble [1 × 101]> <tibble [1 × 101]>
    # ℹ 89 more rows

``` r

time <- 0:100

gait_symmetry |>
  tidyr::pivot_longer(cols = c("right_leg", "left_leg"), names_to = "leg", values_to = "knee_angle") |>
  bspm_data(
    dimension = time,
    outcome   = "knee_angle",
    id        = "gait_cycle",
    group     = "leg",
    paired    = TRUE
  ) |>
  bspm_plot() +
  geom_hline(yintercept = 0, lty = 2) +
  theme_minimal() +
  labs(x = "Time (%)", y = "Knee angle (°)",
  title = "Gait symmetry data (paired)")
```

![](descriptive-statistics_files/figure-html/unnamed-chunk-8-1.png)
