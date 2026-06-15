#' Plot pooled weights from qgcomp_fit
#'
#' qgcomp_pool_weights plots the mean weight for each component across fits in a
#' [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object
#'
#' @returns a \code{ggplot2} plot
#' @export
qgcomp_plot_weights = function(object) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    qgcomp_check_weights_tidy(object) |>
        ggplot(aes(x = component, y = weight)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_bar(stat = 'identity') +
        labs(
            x = 'Component',
            y = 'Weight'
        ) +
        theme_bw()
}
