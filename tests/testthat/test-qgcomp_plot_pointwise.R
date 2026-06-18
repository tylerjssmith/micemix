test_that("qgcomp_check_weights_dot returns expected output", {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_s3_class(qgcomp_plot_pointwise(fits1), 'ggplot')
    expect_s3_class(qgcomp_plot_pointwise(fits2), 'ggplot')
})
