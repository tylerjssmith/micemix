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
    .check_mira(object)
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
