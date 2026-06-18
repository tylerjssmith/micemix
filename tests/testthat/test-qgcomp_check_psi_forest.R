test_that('qgcomp_check_psi_forest returns expected output', {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_s3_class(qgcomp_check_psi_forest(fits1), 'ggplot')
    expect_s3_class(qgcomp_check_psi_forest(fits2), 'ggplot')
})
