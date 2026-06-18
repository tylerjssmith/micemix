test_that('check_fn stops correctly', {
    expect_error(.check_fn(fn_name = 'NULL'),
        'fn must be a qgcomp.* function from qgcomp or qgcompint package')
    expect_error(.check_fn(fn_name = 'plot'),
        'fn must be a qgcomp.* function from qgcomp or qgcompint package')
    expect_error(.check_fn(fn_name = 'msm_fit'),
        'fn must be a qgcomp.* function from qgcomp or qgcompint package')
})


test_that('check_fn passes silently on valid input', {
    expect_null(.check_fn(fn_name = 'qgcomp.glm.noboot'))
    expect_null(.check_fn(fn_name = 'qgcomp.glm.boot'))
    expect_null(.check_fn(fn_name = 'qgcomp.glm.ee'))

    expect_null(.check_fn(fn_name = 'qgcomp.emm.glm.noboot'))
    expect_null(.check_fn(fn_name = 'qgcomp.emm.glm.boot'))
    expect_null(.check_fn(fn_name = 'qgcomp.emm.glm.ee'))
})
