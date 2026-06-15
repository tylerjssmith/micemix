#' Tidy psi estimates from qgcomp_fit
#'
#' qgcomp_check_psi_tidy makes a tidy data frame of \code{psi} estimates in a
#' [mice::mira] object returned by [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets. It is called by
#' [qgcomp_check_psi_forest], which visualizes these estimates.
#'
#' @param object an \code{mira} object returned by [qgcomp_fit]
#'
#' @return a data frame
#'
#' @importFrom broom tidy
#'
#' @export
qgcomp_check_psi_tidy = function(object) {
    .check_mira(object)

    analyses = object$analyses
    df = lapply(seq_along(analyses), function(i) {
        data.frame(imputation = i, broom::tidy(analyses[[i]]))
    })
    do.call(rbind, df)
}


#' Plot psi estimates from qgcomp_fit
#'
#' qgcomp_check_psi_forest uses [ggplot2::ggplot] to make forest plots of
#' \code{psi} estimates from [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object an [mice::mira] object returned by [qgcomp_fit]
#'
#' @return a [ggplot2::ggplot] object
#'
#' @import ggplot2
#'
#' @export
qgcomp_check_psi_forest = function(object) {
    .check_mira(object)

    qgcomp_check_psi_tidy(object) |>
        ggplot(aes(x = factor(imputation), y = estimate, ymin = Lower.CI,
            ymax = Upper.CI)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_errorbar(width = 0) +
        geom_point() +
        facet_wrap(~ term, scales = 'free_y') +
        labs(
            x = 'Imputation',
            y = 'Estimate\n(95% Confidence Interval)'
        ) +
        theme_bw() +
        theme(
            panel.grid.minor = element_blank(),
            panel.grid.major.x = element_blank()
        )
}

