test_that('check_mira stops correctly', {
    obj = list()
    expect_error(.check_mira(obj),
        'object must be a mira object')

    obj = structure(obj, class = 'mira')
    expect_error(.check_mira(obj),
        'object must contain \\$analyses')

    obj$analyses = list(1)
    expect_error(.check_mira(obj),
        'object\\$analyses must be a list with length >1')

    obj$analyses = list(1, 2)
    expect_error(.check_mira(obj),
        'object\\$analyses must be a list of qgcompfit objects')
})


test_that('check_mira passes silently on valid input', {
    obj = structure(
        list(analyses = list(
            structure(list(), class = 'qgcompfit'),
            structure(list(), class = 'qgcompfit')
        )),
        class = 'mira'
    )
    expect_null(.check_mira(obj))
})
