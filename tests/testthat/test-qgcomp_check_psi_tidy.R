test_that('qgcomp_check_psi_tidy returns expected output', {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))
    terms = c('imputation','term','estimate','Pr...z..','test','Upper.CI',
        'Lower.CI','std.error')

    fits1_tidy = qgcomp_check_psi_tidy(fits1)
    expect_true(is.data.frame(fits1_tidy))
    expect_named(fits1_tidy, terms, ignore.order = TRUE)

    fits2_tidy = qgcomp_check_psi_tidy(fits2)
    expect_true(is.data.frame(fits2_tidy))
    expect_named(fits2_tidy, terms, ignore.order = TRUE)
})
