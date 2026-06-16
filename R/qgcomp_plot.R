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
    df = qgcomp_pool_pointwise(object)
    has_emmval = 'emm_level' %in% colnames(df)
    emm_dodge = if (has_emmval) position_dodge(width = 0.25) else 'stack'

    p = ggplot(df, aes(x = quantile, y = mean.diff, ymin = ll.diff,
            ymax = ul.diff)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_errorbar(width = 0, position = emm_dodge) +
        geom_point(position = emm_dodge) +
        labs(
            x = 'Quantile',
            y = 'Estimate\n(95% Confidence Interval)') +
        theme_bw()

    if(has_emmval) {
        p = p + aes(color = factor(emm_level)) + labs(color = 'emmval')
    }

    p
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
    emm_dodge = if (has_emmval) position_dodge() else 'stack'

    p = ggplot(df, aes(x = component, y = mean_weight)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_bar(stat = 'identity', position = emm_dodge) +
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
