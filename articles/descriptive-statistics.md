# Descriptive statistics

This vignette describes how to calculate basic descriptive statistics of
the 1-dimensional data.

``` r

#suppressPackageStartupMessages(library(tidyverse))
library(bspm1d)

# import the 3 built-in datasets
data("simulated_two_local_max")
data("gait_symmetry")
data("plantar_arch_angle")
```

We will first demonstrate the functions with the dataset
`simulated_two_local_max`. This dataset contains 12 simulated
1-dimensional curves (101 data points per curve). The first 6 rows are
just white noise while the second 6 rows contain white noise plus two
gaussian bursts at positions 25 and 75. Printing the object to the
console reveals it is a nested tibble containing 3 columns: `ID`
(subject identifier: 1-12), `group` (grouping factor: 1-2) and `Y`
(tibbles of size 101 $`\times`$ 2).

``` r

#print(simulated_two_local_max)
```

The 1-dimensional data are nested inside the inner tibbles. Printing the
first 10 rows shows they contain two columns: `time` (normalized to
0-100%) and `Y` (the outcome variable).

``` r

#print(simulated_two_local_max$Y[[1]])
```

How the user wishes to store the data (`matrix`, `data.frame`, (nested)
`tibbles`, …) is not important. What matters is that the functions in
the package require the data be in long format. Below we demonstrate how
to do that for nested tibbles.

``` r

#data_long <- simulated_two_local_max %>%
  #unnest(Y)

# print the first rows
#print(data_long)
```
