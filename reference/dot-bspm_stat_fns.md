# .bspm_stat_fns

Internal helper: returns the named list of summary functions to pass to
across(), based on the requested error type.

## Usage

``` r
.bspm_stat_fns(err, level)
```

## Arguments

- err:

  One of "sd", "se", or "ci".

- level:

  Confidence level (only used when err = "ci").

## Value

A named list of functions suitable for across(..., list(...)).
