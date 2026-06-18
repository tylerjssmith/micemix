test_that('qgcomp_fit stops correctly', {
    # invalid f
    expect_error(qgcomp_fit(f = 'not a formula'),
        'f must be a formula')

    # invalid imp
    f = as.formula(y ~ x1 + x2)
    expect_error(qgcomp_fit(f = f, imp = list()),
        'imp must be a mids object')

    # invalid expnms
    imp = structure(list(), class = 'mids')
    expect_error(qgcomp_fit(f = f, imp = imp, expnms = c()),
        'expnms must be a non-empty character vector')
    expect_error(qgcomp_fit(f = f, imp = imp, expnms = c(1,2,3)),
        'expnms must be a non-empty character vector')

    # invalid q
    expnms = c('x1','x2','x3')
    expect_error(qgcomp_fit(f = f, imp = imp, expnms = expnms, q = c(1,2,3)),
        'q must be an integer between 2 and 100 inclusive, or NULL')
    expect_error(qgcomp_fit(f = f, imp = imp, expnms = expnms, q = 1),
        'q must be an integer between 2 and 100 inclusive, or NULL')
    expect_error(qgcomp_fit(f = f, imp = imp, expnms = expnms, q = 101),
        'q must be an integer between 2 and 100 inclusive, or NULL')
})


test_that('qgcomp_fit returns valid mira', {
    f      = as.formula(y ~ x1 + x2 + x3 + z)
    imp    = readRDS(test_path('fixtures', 'mids-basic.rds'))
    expnms = c('x1','x2','x3')
    emmvar = 'z'

    # qgcomp
    fit1 = qgcomp_fit(f = f, imp = imp, expnms = expnms,
        fn = qgcomp.glm.noboot)
    expect_s3_class(fit1, 'mira')
    expect_named(fit1, c('call','call1','nmis','analyses'))
    expect_type(fit1$analyses, 'list')
    expect_true(all(vapply(fit1$analyses, inherits, logical(1),
        'qgcompfit')))

    # qgcompint
    fit2 = qgcomp_fit(f = f, imp = imp, expnms = expnms,
        fn = qgcomp.emm.glm.noboot, emmvar = emmvar)
    expect_s3_class(fit2, 'mira')
    expect_named(fit2, c('call','call1','nmis','analyses'))
    expect_type(fit2$analyses, 'list')
    expect_true(all(vapply(fit2$analyses, inherits, logical(1),
        'qgcompemmfit')))
})
