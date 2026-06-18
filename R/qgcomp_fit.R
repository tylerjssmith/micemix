#' Fit qgcomp with multiple imputation
#'
#' qgcomp_fit fits `qgcomp.*` and `qgcomp.emm.*` functions to multiply-imputed
#' data sets (a [mice::mids] object) and returns fitted models (a [mice::mira]
#' object) for checking, pooling, and plotting.
#'
#' @param f R style formula
#' @param imp `mids` object
#' @param expnms character vector of exposures of interest
#' @param q NULL or number of quantiles used to create quantile indicator
#'   variables (must be an integer between 2 and 100 inclusive, or NULL; default
#'   is 4)
#' @param fn a `qgcomp.*` or `qgcomp.emm.*` function (default is
#'   [qgcomp::qgcomp.glm.noboot])
#' @param ... additional arguments to `qgcomp.*` or `qgcomp.emm.*` function such
#'   as `emmvar`, which is required for `qgcomp.emm.*` functions
#'
#' @details
#' Only the `imp` and `fn` arguments are specific to this function. `imp` takes
#' the place of `data` in the `qgcomp.*` or `qgcomp.emm.*` function. For other
#' arguments, see `qgcomp` or `qgcompint` package documentation.
#'
#' @return a `mira` object containing the separate model fits in `$analyses`,
#'   along with `$call`, `$call1`, and `$nmis`
#'
#' @importFrom qgcomp qgcomp.glm.noboot
#'
#' @export
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' n  = 100
#' x1 = rnorm(n)
#' x2 = rnorm(n)
#' x3 = rnorm(n)
#' z  = rbinom(n, 1, 0.5)
#' y  = 1 + 2*x1 + 3*x2 - 4*x3 + z + rnorm(n, sd = 0.5)
#'
#' dat = data.frame(x1, x2, x3, z, y)
#' dat$x1[sample(n, 10)] = NA
#' dat$x2[sample(n, 10)] = NA
#' imp = mice::mice(dat, m = 5, maxiter = 2, seed = 1,
#'     printFLAG = FALSE)
#'
#' # with a qgcomp function
#' fits = qgcomp_fit(
#'     f      = y ~ x1 + x2 + x3,
#'     imp    = imp,
#'     expnms = c('x1', 'x2', 'x3'),
#'     q      = 4,
#'     fn     = qgcomp.glm.noboot
#' )
#'
#' # with a qgcompint function
#' fits_emm = qgcomp_fit(
#'     f      = y ~ x1 + x2 + x3,
#'     imp    = imp,
#'     expnms = c('x1', 'x2', 'x3'),
#'     q      = 4,
#'     fn     = qgcomp.emm.glm.noboot,
#'     emmvar = 'z'
#' )
#' }
qgcomp_fit = function(
    f,
    imp,
    expnms,
    q = 4L,
    fn = qgcomp.glm.noboot,
    ...
) {
    if (!inherits(f, 'formula')) {
        stop('f must be a formula')
    }
    if (!inherits(imp, 'mids')) {
        stop('imp must be a mids object')
    }
    if (!is.character(expnms) || length(expnms) < 1) {
        stop('expnms must be a non-empty character vector')
    }
    if (!is.null(q)) {
        if (length(q) != 1) {
            stop('q must be an integer between 2 and 100 inclusive, or NULL')
        }
        q = as.integer(q)
        if (is.na(q) || q < 2 || q > 100) {
            stop('q must be an integer between 2 and 100 inclusive, or NULL')
        }
    }
    .check_fn(fn_name = deparse(substitute(fn)))

    datasets = mice::complete(imp, action = 'all')
    analyses = lapply(datasets, function(dat) {
        args = list(
            f      = f,
            data   = dat,
            expnms = expnms,
            q      = q
        )
        do.call(fn, c(args, list(...)))
    })

    result = list(
        call     = match.call(),
        call1    = imp$call,
        nmis     = imp$nmis,
        analyses = analyses
    )
    class(result) = 'mira'
    result
}
