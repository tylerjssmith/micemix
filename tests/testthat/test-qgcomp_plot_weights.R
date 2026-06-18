test_that("qgcomp_check_weights_dot returns expected output", {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))

    expect_s3_class(qgcomp_plot_weights(fits1), 'ggplot')
    expect_s3_class(qgcomp_plot_weights(fits2), 'ggplot')
})


test_that('qgcomp_plot_weights stacks and omits fill when no emmval', {
    fits1 = readRDS(test_path('fixtures','mira-basic.rds'))
    p = qgcomp_plot_weights(fits1)

    bar_layer = p$layers[[which(vapply(p$layers, function(l) {
            inherits(l$geom, 'GeomBar')
        }, logical(1)))]]
    expect_s3_class(bar_layer$position, 'PositionStack')
    expect_null(p$mapping$fill)
})


test_that('qgcomp_plot_weights dodges and fills when emmval', {
    fits2 = readRDS(test_path('fixtures','mira-basic-emm.rds'))
    p = qgcomp_plot_weights(fits2)

    bar_layer = p$layers[[which(vapply(p$layers, function(l) {
            inherits(l$geom, 'GeomBar')
        }, logical(1)))]]
    expect_s3_class(bar_layer$position, 'PositionDodge')
    expect_identical(rlang::quo_get_expr(p$mapping$fill), quote(factor(emmval)))
})
