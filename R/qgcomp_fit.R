#' Fit qgcomp with multiple imputation
#'
#' @description
#' qgcomp_fit fits \code{qgcomp.*} functions to multiply-imputed data sets
#' (passed as a [mice::mids] object) and returns the fitted models (as a
#' [mice::mira] object).
#'
#' @param f R style formula
#' @param imp mice::mids object containing imputed data sets
#' @param expnms character vector of exposures of interest
#' @param q number of quantiles used to create quantile indicator variables
#'   must be an integer between 2 and 100 inclusive, or null (default is 4)
#' @param fn qgcomp or qgcompint function
#'   (default is [qgcomp::qgcomp.glm.noboot])
#' @param ... arguments to qgcomp or qgcompint function such as emmvar
#'
#' @details
#' The \code{imp} and \code{fn} arguments are specific to this function.
#' \code{imp} takes the place of \code{data} in the \code{qgcomp.*} function.
#' For other arguments, see \code{qgcomp} or \code{qgcompint} package
#' documentation.
#'
#' @return a [mice::mira] object containing the separate model fits in
#'   \code{$analyses}, along with \code{$call}, \code{$call1}, and
#'   \code{$nmis} from the original \code{imp} object
#'
#' @section Errors:
#' Stops if f is not a formula, imp is not a mids object, expnms is not a
#' character vector with length ≥1, q cannot be coerced to an integer between
#' 2 and 100 and is not NULL, or fn is not a qgcomp.* function from the qgcomp
#' or qgcompint packages.
#'
#' @importFrom qgcomp qgcomp.glm.noboot
#'
#' @export
#'
#' @examples
#' \dontrun{
#' set.seed(1)
#' x1 = rnorm(100)
#' x2 = rnorm(100)
#' y  = 0.5 + 2*x1 + 4*x2 + rnorm(100, sd = 0.5)
#'
#' dat = data.frame(x1, x2, y)
#' amp = mice::ampute(dat, prop = 0.3, mech = 'MAR')$amp
#' imp = mice::mice(amp, m = 5, printFLAG = FALSE)
#'
#' fits = qgcomp_fit(
#'     f      = y ~ x1 + x2,
#'     imp    = imp,
#'     expnms = c('x1', 'x2'),
#'     q      = 4,
#'     fn     = qgcomp.glm.noboot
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
    fn_name = deparse(substitute(fn))
    in_qgcomp    = isNamespaceLoaded('qgcomp') &&
                   exists(fn_name, envir = asNamespace('qgcomp'),
                       inherits = FALSE)
    in_qgcompint = isNamespaceLoaded('qgcompint') &&
                   exists(fn_name, envir = asNamespace('qgcompint'),
                       inherits = FALSE)
    if ((!in_qgcomp && !in_qgcompint) || !grepl('^qgcomp\\.', fn_name)) {
        stop('fn must be a qgcomp.* function from qgcomp or qgcompint package')
    }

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
