# bspm_data

Function to initialize an S4 object of class bspm1dData.

## Usage

``` r
bspm_data(data, dimension, outcome, id, paired = FALSE, group = NA_character_)
```

## Arguments

- data:

  data.frame that contains the 1-dimensional data; the outcome vector
  mist be a list-column where each row contains a 1xD row vector (D
  elements in the 1-dimensional domain)

- dimension:

  1-dimensional domain in which the outcome is measured, can be a simple
  vector like 0:100 or can contain units like units::set_units(0:100,
  "%")

- outcome:

  character with name of the outcome variable

- id:

  ID-variable, must be able to identify paired data

- paired:

  logical, must be TRUE when 2 paired observations per `id` are present
  (1 in each level of `group`)

- group:

  optional vector that defines a grouping factor (2-levels)
