#' Pool pointwise estimates from qgcomp_fit
#'
#' qgcomp_pool_pointwise applies Rubin's rules to pool pointwise estimates
#' across fits in a [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object
#'
#' @return a data frame with one row per quantile (and per stratum if model was
#'   \code{agcomp.emm.*} and estimate, std.error, conf.low, and conf.high
#'   columns, which may be used for plotting
#'
#' @export
qgcomp_pool_pointwise = function(object) {
    .check_mira(object)
}

