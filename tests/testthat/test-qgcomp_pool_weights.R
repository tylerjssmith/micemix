test_that('qgcomp_pool_weights returns expected output', {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_true(is.data.frame(qgcomp_pool_weights(fits1)))
    expect_named(qgcomp_pool_weights(fits1),
        c('component','mean_weight'))

    expect_true(is.data.frame(qgcomp_pool_weights(fits2)))
    expect_named(qgcomp_pool_weights(fits2),
      c('component','emmval','mean_weight'))
})
