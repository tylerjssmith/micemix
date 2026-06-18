test_that('qgcomp_check_weights_tidy returns expected output', {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_true(is.data.frame(qgcomp_check_weights_tidy(fits1)))
    expect_named(qgcomp_check_weights_tidy(fits1),
        c('imputation','component','weight'))

    expect_true(is.data.frame(qgcomp_check_weights_tidy(fits2)))
    expect_named(qgcomp_check_weights_tidy(fits2),
      c('imputation','emmval','component','weight'))
})
