#' Pool weights from qgcomp_fit
#'
#' qgcomp_pool_weights calculates the mean weight for each component across fits
#' in a [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object returned by [qgcomp_fit] where \code{fn}
#'   was a \code{qqgcomp.*.noboot} function (\code{object$analyses} fits must
#'   include \code{pos.weights} and \code{neg.weights})
#'
#' @return a data frame with one row per component (and per stratum if model was
#'   \code{agcomp.emm.*} and mean weight across fits
#'
#' @export
qgcomp_pool_weights = function(object) {
    weights = qgcomp_check_weights_tidy(object)

    by = list(component = weights$component)
    if ("emmval" %in% names(weights)) {
        by$emmval = weights$emmval
    }

    stats::aggregate(list(mean_weight = weights$weight), by = by, FUN = mean)
}
