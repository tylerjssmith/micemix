#' Pool weights from qgcomp_fit
#'
#' qgcomp_pool_weights calculates the mean weight for each component across fits
#' in a [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object (object$analyses must include pos.weights
#'   and neg.weights)
#'
#' @returns a data frame with one row per component and component and
#'   mean_weight columns
#' @export
qgcomp_pool_weights = function(object) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    weights = qgcomp_check_weights_tidy(object)
    stats::aggregate(list(mean_weight = weights$weight),
        by = list(component = weights$component), FUN = mean)
}
