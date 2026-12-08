#' Limits for drawing a series without letting outliers set the scale
#'
#' @noRd
#' @param x numeric values of one chart panel
#' @param k fence width in interquartile ranges; 3 marks only extreme values
#' @return `c(lower, upper)`; `c(-Inf, Inf)` (no clipping) when the IQR is
#'     zero or `x` has no values
outlier_limits <- function(x, k = 3) {
    q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
    iqr <- q[2] - q[1]
    if (is.na(iqr) || iqr == 0) return(c(-Inf, Inf))
    c(q[1] - k * iqr, q[2] + k * iqr)
}
