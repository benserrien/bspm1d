# bspm1d-bfttest.R
# set of R functions to perform a Bayesian SPM{t}-test for 1-dimensional data



# -------------------------------------------------------------------------
# S4 class for bspm1dHypothesis -------------------------------------------

#' @title bspm1dHypothesis
#' @description An S4 class bspm1dHypothesis
#' @exportClass bspm1dHypothesis
setClass(
  "bspm1dHypothesis",
  slots = c(
    prior_rscale = "numeric",
    nullInterval = "vector"
  ),
  prototype = list(
    prior_rscale = 1,
    nullInterval = 0
  )
)

#' @title bspm_hyp
#' @description
#' Function to define null and alternative hypotheses to be tested
#' @param rscale see `?BayesFactor::ttestBF`, defaults to 1 if not specified (wide default setting in BayesFactor package)
#' @param nullIntervale see `?BayesFactor::ttestBF`, can be either empty (defaults to testing the point-null hypothesis), a single value which will be interpreted as testing a symmetric nullInterval (e.g. 0.2) or a vector of size two optionally asymmetric (eg. c(-0.1, 0.2))
#' @importFrom assertthat assert_that
#' @export
bspm_hyp <- function(prior_rscale, nullInterval = NULL) {
  assert_that(is.numeric(prior_rscale),
              msg = "argument prior_rscale should be numeric" )
  assert_that(length(prior_rscale) == 1,
              msg = "argument prior_rscale should be a single number")
  if (!is.null(nullInterval)) {
    assert_that(is.numeric(nullInterval),
                msg = "argument nullInterval should be numeric")
    assert_that(length(nullInterval) %in% c(1, 2),
                msg = "argument nullInterval should be of length 1 or 2 (or left unspecified)")
  }

  H0 <- switch(
    as.character(length(nullInterval)),
    "0" = 0, # point-null
    "1" = c(-abs(nullInterval), abs(nullInterval)),
    "2" = nullInterval
  )

  new("bspm1dHypothesis", prior_rscale = prior_rscale, nullInterval = H0)
}


# -------------------------------------------------------------------------
# S4 class for bspm1dBFttest ----------------------------------------------

#' @title bspm1dBFttest
#' @description An S4 class bspm1dBFttest
#' @exportClass bspm1dBFttest
setClass(
  "bspm1dBFttest",
  slots = c(
    ttest   = "data.frame",
    dimname = "character",
    outcome = "character",
    paired  = "logical",
    group   = "character"
  ),
  prototype = list(
    ttest   = NULL,
    dimname = NA_character_,
    outcome = NA_character_,
    paired  = NA,
    group   = NA_character_
  )
)


#' @title bspm_bfttest
#'
#' @description
#' This function calculates a Bayes-Factor version of the SPM{t}-test for 1-dimensional data (two-sample or paired sample t-test) as described in Serrien et al. (2019).
#'
#' @param bspm1dData S4 object of class `bspm1dData` as created with `bspm_data`
#' @param bspm1dHypothesis S4 object of class `bspm1dHypothesis` as created with `bspm_hyp`
#'
#' @importFrom dplyr mutate select
#' @importFrom magrittr `%>%`
#' @importFrom tidyr nest
#' @importFrom purrr map map_dbl map2
#' @importFrom BayesFactor extractBF ttestBF newPriorOdds as.BFprobability
#'
#' @references Serrien, B., Goossens, M., & Baeyens, J. P. (2019). Statistical parametric mapping of biomechanical one-dimensional data with Bayesian inference. International Biomechanics, vol. 6 (1), 9-18
#'
#' @export
bspm_bfttest <- function(bspm1dData, bspm1dHypothesis) {
  stopifnot(
    "bspm1dData should be an S4 object"                      = isS4(bspm1dData),
    "bspm1dData should be of class 'bspm1dData'"             = methods::is(bspm1dData, "bspm1dData"),
    "bspm1dHypothesis should be an S4 object"                = isS4(bspm1dHypothesis),
    "bspm1dHypothesis should be of class 'bspm1dHypothesis'" = methods::is(bspm1dHypothesis, "bspm1dHypothesis")
  )

  data    <- bspm1dData@data
  dimname <- bspm1dData@dimname
  outcome <- bspm1dData@outcome
  paired  <- bspm1dData@paired
  group   <- bspm1dData@group

  # point-null is stored as 0, ttestBF expects NULL in that case
  rscale   <- bspm1dHypothesis@prior_rscale
  interval <- if (length(bspm1dHypothesis@nullInterval) == 2) {
    bspm1dHypothesis@nullInterval
  }

  # identify type of t-test to be performed
  if (is.na(group)) {
    stop("one-sample t-test not yet implemented")
  }

  group_levels <- levels(droplevels(factor(bspm1dData@data[[group]])))
  stopifnot("group should have exactly 2 levels" = length(group_levels) == 2)

  # t-test at a single point of the 1-dimensional domain
  ttest_point <- function(d) {
    d1 <- d[d[[group]] == group_levels[1], ]
    d2 <- d[d[[group]] == group_levels[2], ]

    if (paired) {
      # match the second group to the first one by id
      stopifnot(
        "paired data need the same ids in both groups" =
          nrow(d1) == nrow(d2) && setequal(d1[[id]], d2[[id]]) &&
          !anyDuplicated(d1[[id]])
      )
      d2 <- d2[match(d1[[id]], d2[[id]]), ]
    }

    # as.numeric() drops units, if any
    ttestBF(x = as.numeric(d1[[outcome]]), y = as.numeric(d2[[outcome]]),
            paired = paired, rscale = rscale, nullInterval = interval)
  }

  # Bayes factor of alternative versus null hypothesis
  get_bf10 <- function(bf) {
    values <- extractBF(bf)$bf
    if (is.null(interval)) {
      values[1]
    } else {
      # ttestBF returns (inside interval, outside interval)
      values[2] / values[1]
    }
  }

  ttest <- bspm1dData@data %>%
    nest(.by = all_of(dimname)) %>%
    mutate(
      bf   = map(data, ttest_point),
      BF10 = map_dbl(bf, get_bf10),
      PH0  = (1 + BF10)^-1,
      PH1  = 1 - PH0
    ) %>%
    select(-c(bf, data))

  new("bspm1dBFttest", ttest = ttest,
      dimname = dimname, outcome = outcome,
      paired = paired, group = group)
}
