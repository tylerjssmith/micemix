.check_mira = function(object) {
    if (!inherits(object, 'mira')) {
        stop('object must be a mira object')
    }
    analyses = object$analyses
    if (is.null(analyses)) {
        stop('object must contain $analyses')
    }
    if (!is.list(analyses) || length(analyses) < 1) {
        stop('object$analyses must be a non-empty list')
    }
    if (!all(sapply(analyses, function(x) inherits(x, 'qgcompfit')))) {
        stop('object$analyses must be a list of qgcompfit objects')
    }
    invisible(NULL)
}


.has_weight = function(object) {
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
