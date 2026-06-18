.check_fn = function(fn_name) {
    in_qgcomp = isNamespaceLoaded('qgcomp') &&
        exists(fn_name, envir = asNamespace('qgcomp'),
            inherits = FALSE)
    in_qgcompint = isNamespaceLoaded('qgcompint') &&
        exists(fn_name, envir = asNamespace('qgcompint'),
            inherits = FALSE)

    if ((!in_qgcomp && !in_qgcompint) || !grepl('^qgcomp\\.', fn_name)) {
        stop('fn must be a qgcomp.* function from qgcomp or qgcompint package')
    }
}


.check_mira = function(object) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    analyses = object$analyses
    if (is.null(analyses)) {
        stop('object must contain $analyses')
    }
    if (!is.list(analyses) || !(length(analyses) >1)) {
        stop('object$analyses must be a list with length >1')
    }
    if (!all(sapply(analyses, function(x) inherits(x, 'qgcompfit')))) {
        stop('object$analyses must be a list of qgcompfit objects')
    }
    invisible(NULL)
}


.check_weights = function(object) {
    analyses = object$analyses

    has_pos = sapply(analyses, function(x) !is.null(x$pos.weights))
    has_neg = sapply(analyses, function(x) !is.null(x$neg.weights))

    if(!all(has_pos) || !all(has_neg)) {
        stop(
            'object$analyses objects must contain pos.weights and neg.weights ',
            '(which may be empty) as returned by qgcomp.*.noboot functions'
        )
    }
    invisible(list(has_pos, has_neg))
}
