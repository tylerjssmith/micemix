#' Tidy weights from qgcomp_fit
#'
#' qgcomp_check_weights_tidy makes a tidy data frame of weights from a
#' [mice::mira] object returned by [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets. It is called by
#' [qgcomp_check_weights_dot], which compares these estimates.
#'
#' @param object a [mice::mira] object returned by [qgcomp_fit]
#'
#' @return a data frame
#'
#' @export
qgcomp_check_weights_tidy = function(object) {
    .check_mira(object)
    .has_weight(object)

    analyses = object$analyses
    df = lapply(seq_along(analyses), function(i) {
        weights = c(analyses[[i]]$pos.weights, analyses[[i]]$neg.weights * -1)
        data.frame(
            imputation = i,
            component  = names(weights),
            weight     = weights
        )
    })
    do.call(rbind, c(df, list(row.names = NULL)))
}


#' Plot weights from qgcomp_fit
#'
#' qgcomp_check_weights_dot uses [ggplot2::ggplot] to make dot plots of
#' component weight from [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object [mice::mira] object returned by [qgcomp_fit]
#'
#' @return a [ggplot2::ggplot] object
#'
#' @import ggplot2
#'
#' @export
qgcomp_check_weights_dot = function(object, alpha = 0.8) {
    qgcomp_check_weights_tidy(object) |>
        ggplot(aes(x = factor(imputation), y = weight)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_point() +
        facet_wrap(~ component) +
        labs(
            x = 'Imputation',
            y = 'Weight'
        ) +
        theme_bw() +
        theme(
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_blank()
        )
}
