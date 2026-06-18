#' Pool pointwise estimates from qgcomp_fit
#'
#' qgcomp_pool_pointwise applies Rubin's rules to pool pointwise estimates
#' across fits in a [mice::mira] object returned by [qgcomp_fit].
#'
#' @param object a \code{mira} object
#' @param ... arguments to [qgcomp::pointwisebound.noboot] or
#'   [qgcompint::pointwisebound]
#'
#' @return a data frame with one row per quantile (and per stratum if model was
#'   `agcomp.emm.*`) with columns: `quantile`, `mean.diff`, `se.diff`,
#'   `ll.diff`, and `ul.diff` as well as `emm_level` if applicable.
#'
#' @importFrom qgcomp pointwisebound.noboot
#' @importFrom qgcompint pointwisebound
#'
#' @export
qgcomp_pool_pointwise = function(object, ...) {
    UseMethod('qgcomp_pool_pointwise', object$analyses[[1]])
}


#' @rdname qgcomp_pool_pointwise
#' @export
qgcomp_pool_pointwise.qgcompfit = function(object, ...) {
    .check_mira(object)
    analyses  = object$analyses
    bootstrap = analyses[[1]]$bootstrap

    df = lapply(seq_along(analyses), function(i) {
        bound = pointwisebound.noboot(analyses[[i]], ...)
        data.frame(bound, imputation = i)
    })
    results = do.call(rbind, df)
    rownames(results) = NULL

    .qgcomp_rubins_rules(results,
        by = c("quantile", "quantile.midpoint"))
}


#' @rdname qgcomp_pool_pointwise
#' @export
qgcomp_pool_pointwise.qgcompemmfit = function(object, ...) {
    .check_mira(object)
    analyses = object$analyses
    emmvals  = analyses[[1]]$emmvals

    df = lapply(seq_along(analyses), function(i) {
        df_i = lapply(seq_along(emmvals), function(j) {
            data.frame(
                pointwisebound(analyses[[i]], emmval = emmvals[[j]], ...),
                imputation = i
            )
        })
        do.call(rbind, df_i)
    })
    results = do.call(rbind, df)
    rownames(results) = NULL

    .qgcomp_rubins_rules(results,
        by = c("quantile", "quantile.midpoint", "emm_level"))
}


# A helper function to apply Rubin's rules in qgcomp_pool_pointwise methods.
.qgcomp_rubins_rules = function(results, by) {
    groups = split(results, interaction(results[by], drop = TRUE))

    pooled = lapply(groups, function(g) {
        m    = nrow(g)
        qbar = mean(g$mean.diff)           # Pooled point estimate
        ubar = mean(g$se.diff^2)           # Within-imputation variance
        b    = stats::var(g$mean.diff)     # Between-imputation variance
        if (is.na(b)) b = 0

        t_var     = ubar + (1 + 1 / m) * b # Total variance
        se_pooled = sqrt(t_var)            # Pooled standard error

        # Confidence intervals
        if (se_pooled > 0) {
            # TODO: Re-implement using Barnard and Rubin (1999) df
            df_old = (m - 1) * (1 + ubar / ((1 + 1 / m) * b))^2
            tcrit  = stats::qt(0.975, df_old)
            ll = qbar - tcrit * se_pooled
            ul = qbar + tcrit * se_pooled
        } else {
            ll = qbar
            ul = qbar
        }

        out = g[1, by, drop = FALSE]
        out$mean.diff = qbar
        out$se.diff   = se_pooled
        out$ll.diff   = ll
        out$ul.diff   = ul
        out
    })

    pooled = do.call(rbind, pooled)
    pooled = pooled[do.call(order, pooled[by]), ]
    rownames(pooled) = NULL
    pooled
}
