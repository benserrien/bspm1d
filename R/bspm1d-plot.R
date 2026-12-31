# bspm1d-plot.R
# several 1-dimensional plots

#' @include bspm1d-init.R
#' @include bspm1d-summarise.R
#' @include bspm1d-bfttest.R
#' @import ggplot2
#' @importFrom magrittr %>%
#' @export
setGeneric("bspm_plot", function(object) {
  standardGeneric("bspm_plot")
})


# -------------------------------------------------------------------------
# plot individual data ----------------------------------------------------

setMethod("bspm_plot", "bspm1dData", function(object) {
  plot_aes <- .bspm_build_aes1(object)
  object@data %>%
    ggplot(plot_aes) +
    geom_line()
})

#' .bspm_build_aes1
#'
#' @description
#' Internal helper: builds the ggplot aes(), optionally adding color/fill
#' when a grouping factor is supplied.
#' 
#' @return An aes() object.
.bspm_build_aes1 <- function(object) {
  base_aes <- aes(
    x     = .data[[object@dimname]],
    y     = .data[[object@outcome]],
    group = .data[[object@id]]
  )
  if (!is.na(object@group)) {
    base_aes <- modifyList(base_aes, aes(
      group = interaction(.data[[object@group]], .data[[object@id]]),
      color = .data[[object@group]]
    ))
  }
  base_aes
}



# -------------------------------------------------------------------------
# plot summary data -------------------------------------------------------

setMethod("bspm_plot", "bspm1dSummary", function(object) {
  plot_aes <- .bspm_build_aes2(object)
  ylabel <- paste0(object@outcome,": ", object@stats)
  object@summary %>%
    ggplot(plot_aes) +
    geom_line() +
    geom_ribbon(alpha = .2) +
    labs(y = ylabel)
})

#' .bspm_build_aes2
#'
#' @description
#' Internal helper: builds the ggplot aes(), optionally adding color/fill
#' when a grouping factor is supplied.
#' 
#' @return An aes() object.
.bspm_build_aes2 <- function(object) {
  base_aes <- aes(
    x     = .data[[object@dimname]],
    y     = .data[[paste0(object@outcome,"_m")]],
    ymin  = switch(
      object@stats,
      "mean, sd" = .data[[paste0(object@outcome,"_m")]] -
                     .data[[paste0(object@outcome,"_sd")]],
      "mean, se" = .data[[paste0(object@outcome,"_m")]] -
                     .data[[paste0(object@outcome,"_se")]],
      "mean, ci" = .data[[paste0(object@outcome,"_cil")]]),
    ymax  = switch(
      object@stats,
      "mean, sd" = .data[[paste0(object@outcome,"_m")]] +
                     .data[[paste0(object@outcome,"_sd")]],
      "mean, se" = .data[[paste0(object@outcome,"_m")]] +
                     .data[[paste0(object@outcome,"_se")]],
      "mean, ci" = .data[[paste0(object@outcome,"_ciu")]])
  )
  if (!is.na(object@group)) {
    base_aes <- modifyList(base_aes, aes(
      group = .data[[object@group]],
      color = .data[[object@group]],
      fill  = .data[[object@group]]
    ))
  }
  base_aes
}



# -------------------------------------------------------------------------
# plot hypothesis object --------------------------------------------------

setMethod("bspm_plot", "bspm1dHypothesis", function(object) {
  if (length(object@nullInterval) == 1) {
    plotH0 <- function() geom_vline(xintercept = 0, lty = 1)
  } else {
    plotH0 <- function()
      annotate("rect",
               xmin = object@nullInterval[1],
               xmax = object@nullInterval[2],
               ymin = 0, ymax = Inf, alpha = 0.2, fill = "grey50")
  }
  ggplot() +
    geom_function(fun = dcauchy,
                  args = list(location = 0, scale = object@prior_rscale)) +
    plotH0() +
    xlim(-3, 3) +
    ylim(c(0, NA)) +
    theme_minimal() +
    labs(x = expression(delta), y = "prior PDF",
         title = "prior & null hypothesis")
})


# -------------------------------------------------------------------------
# plot ttest object -------------------------------------------------------

setMethod("bspm_plot", "bspm1dBFttest", function(object) {
  ttest <- object@ttest
  x     <- object@dimname

  # which hypothesis was FDR-controlled? (bspm_bfttest adds qH0 or qH1)
  H   <- if ("qH0" %in% names(ttest)) "H0" else "H1"
  sig <- ttest$sig

  p <- ggplot(ttest, aes(x = .data[[x]], y = .data[["PH1"]])) +
    geom_line() +
    scale_y_continuous(limits = c(0, 1))

  if (!any(sig)) return(p)

  # critical posterior probability:
  # H1: significant points lie at or above it, H0: at or below it
  threshold <- if (H == "H1") min(ttest$PH1[sig]) else max(ttest$PH1[sig])

  # NA outside the significant points splits the ribbon into separate clusters
  ttest$ribbon_min <- ifelse(sig, threshold, NA_real_)
  ttest$ribbon_max <- ifelse(sig, ttest$PH1, NA_real_)

  p +
    geom_ribbon(data = ttest,
                aes(ymin = .data[["ribbon_min"]], ymax = .data[["ribbon_max"]]),
                alpha = .2) +
    # points keep isolated significant values visible
    geom_point(data = ttest[sig, ], size = .8) +
    geom_hline(yintercept = threshold, linetype = 2)
})
