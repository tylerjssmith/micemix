library(mice)

imp = readRDS(test_path('fixtures','mids-basic.rds'))

fits1 = qgcomp_fit(
    f      = y ~ x1 + x2 + x3 + z,
    imp    = imp,
    expnms = c('x1','x2','x3'),
    fn     = qgcomp.glm.noboot
)

fits2 = qgcomp_fit(
    f      = y ~ x1 + x2 + x3 + z,
    imp    = imp,
    expnms = c('x1','x2','x3'),
    fn     = qgcomp.emm.glm.noboot,
    emmvar = 'z'
)

saveRDS(fits1, testthat::test_path('fixtures', 'mira-basic.rds'))
saveRDS(fits2, testthat::test_path('fixtures', 'mira-basic-emm.rds'))
