#' Plot pointwise estimates from qgcomp_fit
#'
#' qgcomp_plot_pointwise plots pointwise estimates pooled across fits in a
#' [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object
#'
#' @returns a [ggplot2::ggplot] object
#'
#' @import ggplot2
#' @export
qgcomp_plot_pointwise = function(object) {
    .check_mira(object)
}

#' Plot pooled weights from qgcomp_fit
#'
#' qgcomp_plot_weights plots the mean weight for each component pooled across
#' fits in a [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object
#'
#' @returns a [ggplot2::ggplot] object
#'
#' @import ggplot2
#' @export
qgcomp_plot_weights = function(object) {
    df = qgcomp_pool_weights(object)
    has_emmval = 'emmval' %in% colnames(df)

    p = ggplot(df, aes(x = component, y = mean_weight)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_bar(stat = 'identity',
            position = if (has_emmval) position_dodge() else 'stack') +
        labs(
            x = 'Component',
            y = 'Mean Weight'
        ) +
        theme_bw()

    if(has_emmval) {
        p = p + aes(fill = factor(emmval)) + labs(fill = 'emmval')
    }

    p
}
