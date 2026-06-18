#' Tidy weights from qgcomp_fit
#'
#' qgcomp_check_weights_tidy makes a tidy data frame of weights from a
#' [mice::mira] object returned by [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object a [mice::mira] object returned by [qgcomp_fit]
#' @param ... currently unused
#'
#' @return a data frame with imputation, component, and weight columns. If
#'   object$analyses contained `qgcompemmfit` objects, data frame will
#'   include an emmval column too.
#'
#' @importFrom qgcompint getstratweights
#'
#' @export
qgcomp_check_weights_tidy = function(object, ...) {
    UseMethod('qgcomp_check_weights_tidy', object$analyses[[1]])
}


#' @rdname qgcomp_check_weights_tidy
#' @export
qgcomp_check_weights_tidy.qgcompfit = function(object, ...) {
    .check_mira(object)
    .check_weights(object)

    analyses = object$analyses
    df = lapply(seq_along(analyses), function(i) {
        weights = c(analyses[[i]]$pos.weights, analyses[[i]]$neg.weights * -1)
        data.frame(
            imputation = i,
            component  = names(weights),
            weight     = weights
        )
    })

    result = do.call(rbind, df)
    rownames(result) = NULL
    result
}


#' @rdname qgcomp_check_weights_tidy
#' @export
qgcomp_check_weights_tidy.qgcompemmfit = function(object, ...) {
    .check_mira(object)
    .check_weights(object)

    analyses = object$analyses
    emmvals  = analyses[[1]]$emmvals
    df = lapply(seq_along(analyses), function(i) {
        df_i = lapply(seq_along(emmvals), function(j) {
            weights = getstratweights(analyses[[i]], emmval = emmvals[[j]])
            weights = unclass(weights)
            weights = c(weights$pos.weights, weights$neg.weights * -1)
            data.frame(
                imputation = i,
                emmval     = emmvals[[j]],
                component  = names(weights),
                weight     = weights
            )
        })
        do.call(rbind, df_i)
    })

    result = do.call(rbind, df)
    rownames(result) = NULL
    result
}


#' Plot weights from qgcomp_fit
#'
#' qgcomp_check_weights_dot uses [ggplot2::ggplot] to make dot plots of
#' component weight from [qgcomp_fit]. This may be used to check the
#' stability of estimates across imputed data sets.
#'
#' @param object a [mice::mira] object returned by [qgcomp_fit]
#' @param alpha  a number controlling transparency of the dots (passed to
#'   `alpha` parameter of `geom_point`) (must be between 0 and 1)
#'
#' @return a [ggplot2::ggplot] object
#'
#' @import ggplot2
#'
#' @export
qgcomp_check_weights_dot = function(object, alpha = 0.8) {
    if (!is.numeric(alpha) || alpha < 0 || alpha > 1) {
        stop('alpha must be a number between 0 and 1')
    }
    df = qgcomp_check_weights_tidy(object)

    p = ggplot(df, aes(x = factor(imputation), y = weight)) +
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

    if('emmval' %in% colnames(df)) {
        p = p + aes(color = factor(emmval)) + labs(color = 'emmval')
    }

    p
}
