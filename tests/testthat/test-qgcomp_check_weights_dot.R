test_that("qgcomp_check_weights_dot stops correctly", {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    expect_error(qgcomp_check_weights_dot(fits1, alpha = 'a'),
        'alpha must be a number between 0 and 1')
    expect_error(qgcomp_check_weights_dot(fits1, alpha = -1),
        'alpha must be a number between 0 and 1')
    expect_error(qgcomp_check_weights_dot(fits1, alpha = 2),
        'alpha must be a number between 0 and 1')
})


test_that("qgcomp_check_weights_dot returns expected output", {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_s3_class(qgcomp_check_weights_dot(fits1), 'ggplot')
    expect_s3_class(qgcomp_check_weights_dot(fits2), 'ggplot')
})
