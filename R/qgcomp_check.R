#' Tidy psi estimates from qgcomp_fit
#'
#' qgcomp_check_psi_tidy makes a tidy data frame of \code{psi} estimates in a
#' [mice::mira] object returned by [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets. It is called by
#' [qgcomp_check_psi_forest], which compares these estimates.
#'
#' @param object \code{mira} object returned by [qgcomp_fit]
#' @param exponentiate a logical indicating whether psi estimates should be
#'   exponentiated. Since estimates typically will be visualized as a forest
#'   plot, this typically is not desirable (default FALSE)
#'
#' @return a data frame
#'
#' @section Errors:
#' Stops if object is not a [mice::mira] object or exponentiate is not TRUE or
#' FALSE.
#'
#' @importFrom broom tidy
#'
#' @export
qgcomp_check_psi_tidy = function(object, exponentiate = FALSE) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    if (!is.logical(exponentiate) || length(exponentiate) != 1) {
        stop('exponentiate must be TRUE or FALSE')
    }

    analyses = object$analyses
    df = lapply(seq_along(analyses), function(i) {
        data.frame(imputation = i, broom::tidy(analyses[[i]],
            exponentiate = exponentiate))
    })
    do.call(rbind, df)
}


#' Plot psi estimates from qgcomp_fit
#'
#' qgcomp_check_psi_forest uses [ggplot2::ggplot] to make forest plots of
#' \code{psi} estimates from [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object [mice::mira] object returned by [qgcomp_fit]
#' @param exponentiate a logical indicating whether psi estimates should be
#'   exponentiated. Since estimates typically will be visualized as a forest
#'   plot, this typically is not desirable (default FALSE)
#'
#' @return a [ggplot2::ggplot] object
#'
#' @import ggplot2
#'
#' @export
qgcomp_check_psi_forest = function(object, exponentiate = FALSE) {
    qgcomp_check_psi_tidy(object, exponentiate = exponentiate) |>
        ggplot(aes(x = factor(imputation), y = estimate, ymin = Lower.CI,
            ymax = Upper.CI)) +
        geom_hline(yintercept = if (exponentiate) 1 else 0,
            linetype = 'dashed') +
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


#' Tidy weights from qgcomp_fit
#'
#' qgcomp_check_psi_tidy makes a tidy data frame of \code{psi} estimates in
#' [mice::mira] object returned by [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets. It is called by
#' [qgcomp_check_psi_forest], which compares these estimates.
#'
#' @param object [mice::mira] object returned by [qgcomp_fit]
#'
#' @return a data frame
#'
#' @section Errors:
#' Stops if object is not a [mice::mira] object or if any fit in object$analyses
#' does not have pos.weights and neg.weights.
#'
#' @export
qgcomp_check_weights_tidy = function(object) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    analyses = object$analyses
    if (!all(sapply(object$analyses, .has_weights))) {
        stop('all fits in object$analyses must have pos.weights and neg.weights')
    }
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


.has_weights = function(fit) {
    !is.null(fit$pos.weights) && !is.null(fit$neg.weights)
}


#' Plot weights from qgcomp_fit
#'
#' qgcomp_check_weights_dot uses [ggplot2::ggplot] to make dot plots of
#' component weight estimates from [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object [mice::mira] object returned by [qgcomp_fit]
#' @param alpha a number controlling transparency in [ggplot2::geom_point]
#'   must be between 0 and 1 (default 0.4)
#'
#' @return a [ggplot2::ggplot] object
#'
#' @section Errors:
#' Stops if object is not a [mice::mira] object or alpha is not a number between
#' 0 and 1.
#'
#' @import ggplot2
#'
#' @export
qgcomp_check_weights_dot = function(object, alpha = 0.4) {
    if (!is.numeric(alpha) || length(alpha) != 1 || alpha < 0 || alpha > 1) {
        stop('alpha must be a number between 0 and 1')
    }
    qgcomp_check_weights_tidy(object) |>
        ggplot(aes(x = factor(imputation), y = weight)) +
        geom_hline(yintercept = 0, linetype = 'dashed') +
        geom_point(alpha = alpha) +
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
